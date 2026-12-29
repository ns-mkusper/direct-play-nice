//! Minimal Sonarr/Radarr API helpers used by optional language mismatch handling.

use super::cache::{self, PendingGrab};
use super::env_helpers::get_env_ignore_case;
use super::language::{
    check_file, normalize_language_tag, parse_language_tokens, report_from_present,
    LanguageCheckReport, LanguageRequirements, UntaggedRetagOptions,
};
use super::IntegrationKind;
use crate::{ServarrLanguageAuditScope, ServarrLanguageCandidatePolicy};
use anyhow::{anyhow, bail, Context, Result};
use log::{debug, info, warn};
use serde_json::Value;
use std::cell::RefCell;
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::time::Duration;
use ureq::{Agent, AgentBuilder, Error as UreqError};

const SERVARR_HISTORY_PAGE_SIZE: u32 = 100;
const SERVARR_HISTORY_MAX_PAGES: u32 = 1_000;
// Newest blocklist entries of a series checked before grabbing a replacement.
const SERVARR_BLOCKLIST_PAGE_SIZE: u32 = 1_000;
// Candidates tried when Arr refuses to grab one (for example because the
// download client already has it); the attempt fails once all of these fail.
const SERVARR_MAX_GRAB_ATTEMPTS: usize = 3;
// A replacement grabbed by the audit is checked once Arr has imported it. A
// grab that is still not imported after this long is forgotten.
const PENDING_GRAB_MAX_AGE_SECS: u64 = 14 * 86_400;
// History up to this long before the recorded grab time still counts as the
// grab, in case the Arr host's clock runs behind DPN's.
const PENDING_GRAB_CLOCK_SLACK_SECS: u64 = 3_600;
// How long the language audit waits for a Sonarr ManualImport command to
// finish before giving up on that import (120 polls x 5 s = 10 minutes).
const SERVARR_COMMAND_MAX_POLLS: u32 = 120;
#[cfg(not(test))]
const SERVARR_COMMAND_POLL_INTERVAL: Duration = Duration::from_secs(5);
#[cfg(test)]
const SERVARR_COMMAND_POLL_INTERVAL: Duration = Duration::from_millis(1);

#[derive(Debug, Clone, Default)]
pub struct ApiSettings {
    pub url: Option<String>,
    pub api_key: Option<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RedownloadOptions {
    pub dry_run: bool,
    pub candidate_policy: ServarrLanguageCandidatePolicy,
}

impl Default for RedownloadOptions {
    fn default() -> Self {
        Self {
            dry_run: false,
            candidate_policy: ServarrLanguageCandidatePolicy::Strict,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AuditOptions {
    pub scope: ServarrLanguageAuditScope,
    pub lookback_days: u32,
    pub max_searches: usize,
    pub no_candidate_cooldown_days: u32,
    pub latest_missing_no_candidate_cooldown_days: Option<u32>,
    pub stale_queue_days: u32,
    pub stale_queue_max_removals: usize,
    pub episode_ids: Vec<i64>,
    pub untagged_retag: UntaggedRetagOptions,
}

impl Default for AuditOptions {
    fn default() -> Self {
        Self {
            scope: ServarrLanguageAuditScope::History,
            lookback_days: 30,
            max_searches: 20,
            no_candidate_cooldown_days: 0,
            latest_missing_no_candidate_cooldown_days: None,
            stale_queue_days: 0,
            stale_queue_max_removals: 0,
            episode_ids: Vec::new(),
            untagged_retag: UntaggedRetagOptions::default(),
        }
    }
}

#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct AuditSummary {
    pub checked: usize,
    pub missing: usize,
    pub searched: usize,
    pub grabbed: usize,
    pub dry_run: usize,
    pub no_candidate: usize,
    pub skipped_no_candidate_cooldown: usize,
    /// Grabbed replacements whose imported file still lacked a required
    /// language and were marked failed so Arr blocklists them.
    pub rejected_imports: usize,
    pub errors: usize,
}

#[derive(Debug, Default, Clone, PartialEq, Eq)]
struct QueueHealthSummary {
    total: usize,
    completed_import_pending: usize,
    completed_import_blocked: usize,
    completed_warning: usize,
    stale_zero_size_torrents: usize,
    queued_zero_size_torrents: usize,
    queued_nonzero_torrents: usize,
    downloading_zero_size_torrents: usize,
    downloading_nonzero_torrents: usize,
    invalid_or_mismatch_warnings: usize,
}

#[derive(Debug, Clone)]
struct SonarrInventoryItem {
    episode_id: i64,
    episode_file: Value,
    air_day: Option<i64>,
}

#[derive(Debug, Clone)]
struct RadarrInventoryItem {
    movie_id: i64,
    movie_file: Value,
    release_day: Option<i64>,
}

impl AuditSummary {
    fn merge(&mut self, other: Self) {
        self.checked += other.checked;
        self.missing += other.missing;
        self.searched += other.searched;
        self.grabbed += other.grabbed;
        self.dry_run += other.dry_run;
        self.no_candidate += other.no_candidate;
        self.skipped_no_candidate_cooldown += other.skipped_no_candidate_cooldown;
        self.rejected_imports += other.rejected_imports;
        self.errors += other.errors;
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RedownloadOutcome {
    Grabbed { title: String },
    DryRun { summary: String },
    NoVerifiedRelease { reason: String },
}

pub fn run_language_audit(
    kind: IntegrationKind,
    settings: &ApiSettings,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
) -> Result<AuditSummary> {
    match kind {
        IntegrationKind::Sonarr => {
            run_sonarr_language_audit(settings, requirements, redownload_options, audit_options)
        }
        IntegrationKind::Radarr => {
            run_radarr_language_audit(settings, requirements, redownload_options, audit_options)
        }
    }
}

pub fn run_sonarr_language_audit(
    settings: &ApiSettings,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
) -> Result<AuditSummary> {
    let client = ApiClient::from_settings(IntegrationKind::Sonarr, settings)?;
    let mut summary = AuditSummary::default();
    client.verify_pending_grabs(
        redownload_options.dry_run,
        &audit_options.untagged_retag,
        &mut summary,
    );
    let mut queue_records = client.sonarr_queue_records()?;
    log_sonarr_queue_health(
        "before cleanup",
        &queue_records,
        audit_options.stale_queue_days,
    );

    let removed_queue_items = client.sonarr_remove_bad_queue_items(
        &queue_records,
        requirements,
        redownload_options,
        audit_options.stale_queue_days,
        audit_options.stale_queue_max_removals,
        audit_options.no_candidate_cooldown_days,
        &mut summary,
    )?;

    if removed_queue_items > 0 {
        queue_records = client.sonarr_queue_records()?;
    }
    log_sonarr_queue_health(
        "after cleanup",
        &queue_records,
        audit_options.stale_queue_days,
    );

    let import_summary = client.sonarr_force_import_pending_language_upgrades(
        &queue_records,
        requirements,
        redownload_options,
        &audit_options.episode_ids,
    )?;
    let imported_queue_items = import_summary.grabbed;
    summary.merge(import_summary);

    if imported_queue_items > 0 {
        queue_records = client.sonarr_queue_records()?;
    }
    log_sonarr_queue_health(
        "after force-import",
        &queue_records,
        audit_options.stale_queue_days,
    );
    let active_queue_episode_ids = sonarr_active_queue_episode_ids(&queue_records);
    let audit_summary = match audit_options.scope {
        ServarrLanguageAuditScope::History => run_sonarr_history_language_audit(
            &client,
            requirements,
            redownload_options,
            audit_options,
            &active_queue_episode_ids,
        )?,
        ServarrLanguageAuditScope::Inventory => run_sonarr_inventory_language_audit(
            &client,
            requirements,
            redownload_options,
            audit_options,
            &active_queue_episode_ids,
        )?,
        ServarrLanguageAuditScope::LatestMissing => run_sonarr_latest_missing_language_audit(
            &client,
            requirements,
            redownload_options,
            audit_options,
            &active_queue_episode_ids,
        )?,
    };
    summary.merge(audit_summary);
    log_audit_summary("Sonarr", &summary);
    Ok(summary)
}

fn run_sonarr_history_language_audit(
    client: &ApiClient,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
    active_queue_episode_ids: &BTreeSet<i64>,
) -> Result<AuditSummary> {
    let records = client.sonarr_recent_import_history(audit_options.lookback_days)?;
    let mut summary = AuditSummary::default();
    let mut searched = 0usize;

    for record in records {
        let Some(episode_id) = history_episode_id(&record) else {
            continue;
        };
        if !audit_options.episode_ids.is_empty() && !audit_options.episode_ids.contains(&episode_id)
        {
            continue;
        }
        let Some(history_id) = record.get("id").and_then(Value::as_i64) else {
            continue;
        };
        let Some(episode_file) = client.sonarr_current_episode_file(episode_id, &mut summary)
        else {
            continue;
        };
        process_sonarr_language_audit_item(
            client,
            episode_id,
            Some(history_id),
            episode_file,
            requirements,
            redownload_options,
            audit_options.max_searches,
            audit_options.no_candidate_cooldown_days,
            &audit_options.untagged_retag,
            active_queue_episode_ids,
            &mut searched,
            &mut summary,
        );
    }

    Ok(summary)
}

/// Dubs and translated releases of a new episode or movie often appear a few
/// weeks after the original. The latest-missing audit keeps searching targets
/// released this recently ahead of the backlog, every cooldown period, without
/// letting repeated misses lengthen the cooldown.
const RECENT_RELEASE_DAYS: i64 = 84;

fn is_recent_release(release_day: Option<i64>, today: i64) -> bool {
    release_day.is_some_and(|day| day <= today && today - day <= RECENT_RELEASE_DAYS)
}

/// Moves the targets the audit never searched to the front, then those it
/// searched longest ago, keeping the given order among equals. Each run's
/// search budget then works through the whole library instead of searching
/// the front of it again every night.
fn order_by_last_search<T>(
    client: &ApiClient,
    target_noun: &str,
    items: &mut [T],
    target_id: impl Fn(&T) -> i64,
) {
    match cache::last_searches(client.kind, target_noun) {
        Ok(last_searches) => items.sort_by_key(|item| {
            last_searches
                .get(&target_id(item))
                .copied()
                .unwrap_or_default()
        }),
        Err(err) => warn!(
            "{} language audit could not read its search history; keeping the library order: {:#}",
            client.kind.label(),
            err
        ),
    }
}

fn run_sonarr_inventory_language_audit(
    client: &ApiClient,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
    active_queue_episode_ids: &BTreeSet<i64>,
) -> Result<AuditSummary> {
    let items = if audit_options.episode_ids.is_empty() {
        let mut items = client.sonarr_inventory_episode_files()?;
        order_by_last_search(client, "episode", &mut items, |(episode_id, _)| *episode_id);
        items
    } else {
        client.sonarr_inventory_episode_files_for_ids(&audit_options.episode_ids)?
    };
    let mut summary = AuditSummary::default();
    let mut searched = 0usize;

    for (episode_id, episode_file) in items {
        if searched >= audit_options.max_searches {
            break;
        }
        process_sonarr_language_audit_item(
            client,
            episode_id,
            None,
            episode_file,
            requirements,
            redownload_options,
            audit_options.max_searches,
            audit_options.no_candidate_cooldown_days,
            &audit_options.untagged_retag,
            active_queue_episode_ids,
            &mut searched,
            &mut summary,
        );
    }

    Ok(summary)
}

fn run_sonarr_latest_missing_language_audit(
    client: &ApiClient,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
    active_queue_episode_ids: &BTreeSet<i64>,
) -> Result<AuditSummary> {
    if !audit_options.episode_ids.is_empty() {
        return run_sonarr_inventory_language_audit(
            client,
            requirements,
            redownload_options,
            audit_options,
            active_queue_episode_ids,
        );
    }

    let mut items = client.sonarr_inventory_episode_file_items()?;
    let mut summary = AuditSummary::default();
    let mut missing_items = Vec::new();

    for item in items.drain(..) {
        summary.checked += 1;
        let report = assess_sonarr_language_audit_item(
            client,
            &item.episode_file,
            requirements,
            &audit_options.untagged_retag,
        );
        if report.satisfied() {
            continue;
        }
        summary.missing += 1;
        missing_items.push(item);
    }

    missing_items.sort_by(|left, right| {
        right
            .air_day
            .cmp(&left.air_day)
            .then_with(|| right.episode_id.cmp(&left.episode_id))
    });
    // Recent releases first, newest first; the backlog rotates behind them.
    let today = current_day_number();
    let backlog_start = missing_items
        .iter()
        .position(|item| !is_recent_release(item.air_day, today))
        .unwrap_or(missing_items.len());
    order_by_last_search(
        client,
        "episode",
        &mut missing_items[backlog_start..],
        |item| item.episode_id,
    );

    let no_candidate_cooldown_days = audit_options
        .latest_missing_no_candidate_cooldown_days
        .unwrap_or(audit_options.no_candidate_cooldown_days);
    let mut searched = 0usize;
    for item in missing_items {
        if searched >= audit_options.max_searches {
            break;
        }
        process_sonarr_missing_language_audit_item(
            client,
            item.episode_id,
            None,
            requirements,
            redownload_options,
            audit_options.max_searches,
            no_candidate_cooldown_days,
            is_recent_release(item.air_day, today),
            active_queue_episode_ids,
            &mut searched,
            &mut summary,
        );
    }

    Ok(summary)
}

#[allow(clippy::too_many_arguments)]
fn process_sonarr_language_audit_item(
    client: &ApiClient,
    episode_id: i64,
    history_id: Option<i64>,
    episode_file: Value,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    max_searches: usize,
    no_candidate_cooldown_days: u32,
    untagged_retag: &UntaggedRetagOptions,
    active_queue_episode_ids: &BTreeSet<i64>,
    searched: &mut usize,
    summary: &mut AuditSummary,
) {
    summary.checked += 1;
    let report =
        assess_sonarr_language_audit_item(client, &episode_file, requirements, untagged_retag);
    if report.satisfied() {
        return;
    }
    summary.missing += 1;
    process_sonarr_missing_language_audit_item(
        client,
        episode_id,
        history_id,
        requirements,
        redownload_options,
        max_searches,
        no_candidate_cooldown_days,
        false,
        active_queue_episode_ids,
        searched,
        summary,
    );
}

fn assess_sonarr_language_audit_item(
    client: &ApiClient,
    episode_file: &Value,
    requirements: &LanguageRequirements,
    untagged_retag: &UntaggedRetagOptions,
) -> LanguageCheckReport {
    let mut report = language_report_from_episode_file(episode_file, requirements);
    if !report.satisfied() && client.kind == IntegrationKind::Sonarr && untagged_retag.enabled() {
        report = maybe_retag_audit_file(
            IntegrationKind::Sonarr,
            episode_file,
            requirements,
            untagged_retag,
            report,
        );
    }
    record_language_audit_assessment(
        IntegrationKind::Sonarr,
        "sonarr:episodefile",
        episode_file,
        requirements,
        &report,
    );
    report
}

#[allow(clippy::too_many_arguments)]
fn process_sonarr_missing_language_audit_item(
    client: &ApiClient,
    episode_id: i64,
    history_id: Option<i64>,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    max_searches: usize,
    no_candidate_cooldown_days: u32,
    recent_release: bool,
    active_queue_episode_ids: &BTreeSet<i64>,
    searched: &mut usize,
    summary: &mut AuditSummary,
) {
    if active_queue_episode_ids.contains(&episode_id) {
        info!(
            "Sonarr language audit skipping redownload for episode {} because it already has an active queue item.",
            episode_id
        );
        return;
    }
    if no_candidate_cooldown_days > 0 {
        match cache::no_candidate_cooldown_remaining_days(
            client.kind,
            "episode",
            episode_id,
            requirements,
            no_candidate_cooldown_days,
            !recent_release,
        ) {
            Ok(Some(days_remaining)) => {
                summary.skipped_no_candidate_cooldown += 1;
                info!(
                    "Sonarr language audit skipping release search for episode {} because a no-candidate result is cooling down for {} more day(s).",
                    episode_id, days_remaining
                );
                return;
            }
            Ok(None) => {}
            Err(err) => warn!(
                "Sonarr language audit could not read no-candidate cooldown cache for episode {}: {}",
                episode_id, err
            ),
        }
    }
    if *searched >= max_searches {
        return;
    }
    *searched += 1;
    summary.searched += 1;
    if !redownload_options.dry_run {
        if let Err(err) = cache::record_search(client.kind, "episode", episode_id) {
            warn!(
                "Sonarr language audit could not record the search for episode {}: {:#}",
                episode_id, err
            );
        }
    }

    let history_id = match history_id {
        Some(id) => Some(id),
        None => match client.sonarr_latest_import_history_id(episode_id) {
            Ok(id) => id,
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "Sonarr inventory language audit could not fetch import history for episode {}: {}",
                    episode_id, err
                );
                return;
            }
        },
    };
    let history = match history_id {
        Some(id) => HistoryToFail::Id(id),
        None => HistoryToFail::Untracked,
    };
    client.apply_audit_redownload_outcome(
        Target::SonarrEpisode { episode_id },
        history,
        requirements,
        redownload_options,
        no_candidate_cooldown_days,
        summary,
    );
}

pub fn run_radarr_language_audit(
    settings: &ApiSettings,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
) -> Result<AuditSummary> {
    let client = ApiClient::from_settings(IntegrationKind::Radarr, settings)?;
    let mut summary = AuditSummary::default();
    client.verify_pending_grabs(
        redownload_options.dry_run,
        &audit_options.untagged_retag,
        &mut summary,
    );
    let queue_records = client.radarr_queue_records()?;
    let active_queue_movie_ids = radarr_active_queue_movie_ids(&queue_records);
    summary.merge(client.radarr_force_import_pending_language_upgrades(
        &queue_records,
        requirements,
        redownload_options,
    )?);
    let audit_summary = match audit_options.scope {
        ServarrLanguageAuditScope::History => run_radarr_history_language_audit(
            &client,
            requirements,
            redownload_options,
            audit_options,
            &active_queue_movie_ids,
        )?,
        ServarrLanguageAuditScope::Inventory => run_radarr_inventory_language_audit(
            &client,
            requirements,
            redownload_options,
            audit_options,
            &active_queue_movie_ids,
        )?,
        ServarrLanguageAuditScope::LatestMissing => run_radarr_latest_missing_language_audit(
            &client,
            requirements,
            redownload_options,
            audit_options,
            &active_queue_movie_ids,
        )?,
    };
    summary.merge(audit_summary);

    log_audit_summary("Radarr", &summary);
    Ok(summary)
}

fn run_radarr_history_language_audit(
    client: &ApiClient,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
    active_queue_movie_ids: &BTreeSet<i64>,
) -> Result<AuditSummary> {
    let records = client.radarr_recent_import_history(audit_options.lookback_days)?;
    let mut summary = AuditSummary::default();
    let mut searched = 0usize;

    for record in records {
        let Some(movie_id) = record.get("movieId").and_then(Value::as_i64) else {
            continue;
        };
        let Some(history_id) = record.get("id").and_then(Value::as_i64) else {
            continue;
        };
        let Some(movie_file) = client.radarr_current_movie_file(movie_id, &mut summary) else {
            continue;
        };
        process_radarr_language_audit_item(
            client,
            movie_id,
            Some(history_id),
            movie_file,
            requirements,
            redownload_options,
            audit_options.max_searches,
            audit_options.no_candidate_cooldown_days,
            active_queue_movie_ids,
            &mut searched,
            &mut summary,
        );
    }

    Ok(summary)
}

fn run_radarr_inventory_language_audit(
    client: &ApiClient,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
    active_queue_movie_ids: &BTreeSet<i64>,
) -> Result<AuditSummary> {
    let mut items = client.radarr_inventory_movie_file_items()?;
    order_by_last_search(client, "movie", &mut items, |item| item.movie_id);
    let mut summary = AuditSummary::default();
    let mut searched = 0usize;

    for item in items {
        if searched >= audit_options.max_searches {
            break;
        }
        process_radarr_language_audit_item(
            client,
            item.movie_id,
            None,
            item.movie_file,
            requirements,
            redownload_options,
            audit_options.max_searches,
            audit_options.no_candidate_cooldown_days,
            active_queue_movie_ids,
            &mut searched,
            &mut summary,
        );
    }

    Ok(summary)
}

fn run_radarr_latest_missing_language_audit(
    client: &ApiClient,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    audit_options: AuditOptions,
    active_queue_movie_ids: &BTreeSet<i64>,
) -> Result<AuditSummary> {
    let mut items = client.radarr_inventory_movie_file_items()?;
    let mut summary = AuditSummary::default();
    let mut missing_items = Vec::new();

    for item in items.drain(..) {
        summary.checked += 1;
        let report = assess_radarr_language_audit_item(&item.movie_file, requirements);
        if report.satisfied() {
            continue;
        }
        summary.missing += 1;
        missing_items.push(item);
    }

    missing_items.sort_by(|left, right| {
        right
            .release_day
            .cmp(&left.release_day)
            .then_with(|| right.movie_id.cmp(&left.movie_id))
    });
    // Recent releases first, newest first; the backlog rotates behind them.
    let today = current_day_number();
    let backlog_start = missing_items
        .iter()
        .position(|item| !is_recent_release(item.release_day, today))
        .unwrap_or(missing_items.len());
    order_by_last_search(
        client,
        "movie",
        &mut missing_items[backlog_start..],
        |item| item.movie_id,
    );

    let no_candidate_cooldown_days = audit_options
        .latest_missing_no_candidate_cooldown_days
        .unwrap_or(audit_options.no_candidate_cooldown_days);
    let mut searched = 0usize;
    for item in missing_items {
        if searched >= audit_options.max_searches {
            break;
        }
        process_radarr_missing_language_audit_item(
            client,
            item.movie_id,
            None,
            requirements,
            redownload_options,
            audit_options.max_searches,
            no_candidate_cooldown_days,
            is_recent_release(item.release_day, today),
            active_queue_movie_ids,
            &mut searched,
            &mut summary,
        );
    }

    Ok(summary)
}

#[allow(clippy::too_many_arguments)]
fn process_radarr_language_audit_item(
    client: &ApiClient,
    movie_id: i64,
    history_id: Option<i64>,
    movie_file: Value,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    max_searches: usize,
    no_candidate_cooldown_days: u32,
    active_queue_movie_ids: &BTreeSet<i64>,
    searched: &mut usize,
    summary: &mut AuditSummary,
) {
    summary.checked += 1;
    let report = assess_radarr_language_audit_item(&movie_file, requirements);
    if report.satisfied() {
        return;
    }
    summary.missing += 1;
    process_radarr_missing_language_audit_item(
        client,
        movie_id,
        history_id,
        requirements,
        redownload_options,
        max_searches,
        no_candidate_cooldown_days,
        false,
        active_queue_movie_ids,
        searched,
        summary,
    );
}

fn assess_radarr_language_audit_item(
    movie_file: &Value,
    requirements: &LanguageRequirements,
) -> LanguageCheckReport {
    let report = language_report_from_episode_file(movie_file, requirements);
    record_language_audit_assessment(
        IntegrationKind::Radarr,
        "radarr:moviefile",
        movie_file,
        requirements,
        &report,
    );
    report
}

#[allow(clippy::too_many_arguments)]
fn process_radarr_missing_language_audit_item(
    client: &ApiClient,
    movie_id: i64,
    history_id: Option<i64>,
    requirements: &LanguageRequirements,
    redownload_options: RedownloadOptions,
    max_searches: usize,
    no_candidate_cooldown_days: u32,
    recent_release: bool,
    active_queue_movie_ids: &BTreeSet<i64>,
    searched: &mut usize,
    summary: &mut AuditSummary,
) {
    if active_queue_movie_ids.contains(&movie_id) {
        info!(
            "Radarr language audit skipping redownload for movie {} because it already has an active queue item.",
            movie_id
        );
        return;
    }
    if no_candidate_cooldown_days > 0 {
        match cache::no_candidate_cooldown_remaining_days(
            client.kind,
            "movie",
            movie_id,
            requirements,
            no_candidate_cooldown_days,
            !recent_release,
        ) {
            Ok(Some(days_remaining)) => {
                summary.skipped_no_candidate_cooldown += 1;
                info!(
                    "Radarr language audit skipping release search for movie {} because a no-candidate result is cooling down for {} more day(s).",
                    movie_id, days_remaining
                );
                return;
            }
            Ok(None) => {}
            Err(err) => warn!(
                "Radarr language audit could not read no-candidate cooldown cache for movie {}: {}",
                movie_id, err
            ),
        }
    }
    if *searched >= max_searches {
        return;
    }
    *searched += 1;
    summary.searched += 1;
    if !redownload_options.dry_run {
        if let Err(err) = cache::record_search(client.kind, "movie", movie_id) {
            warn!(
                "Radarr language audit could not record the search for movie {}: {:#}",
                movie_id, err
            );
        }
    }

    let history_id = match history_id {
        Some(id) => Some(id),
        None => match client.radarr_latest_import_history_id(movie_id) {
            Ok(id) => id,
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "Radarr inventory language audit could not fetch import history for movie {}: {}",
                    movie_id, err
                );
                return;
            }
        },
    };
    let history = match history_id {
        Some(id) => HistoryToFail::Id(id),
        None => HistoryToFail::Untracked,
    };
    client.apply_audit_redownload_outcome(
        Target::RadarrMovie { movie_id },
        history,
        requirements,
        redownload_options,
        no_candidate_cooldown_days,
        summary,
    );
}

pub fn trigger_verified_redownload(
    kind: IntegrationKind,
    settings: &ApiSettings,
    requirements: &LanguageRequirements,
    options: RedownloadOptions,
) -> Result<RedownloadOutcome> {
    let client = ApiClient::from_settings(kind, settings)?;
    let target = Target::from_env(kind)?;
    let releases = client.search_releases(&target)?;
    client.redownload_from_releases(
        &releases,
        target,
        HistoryToFail::CurrentDownload,
        requirements,
        options,
        false,
    )
}

/// The Arr history record to mark failed once a replacement is grabbed.
#[derive(Debug, Clone, Copy)]
enum HistoryToFail {
    /// A known history record, typically the import of the current file.
    Id(i64),
    /// The record of the download that triggered this Arr custom-script
    /// event, resolved from the event environment.
    CurrentDownload,
    /// The current file has no import record in Arr history (a library scan
    /// or manual copy added it), so there is no download to blocklist.
    Untracked,
}

impl HistoryToFail {
    fn describe(self) -> String {
        match self {
            HistoryToFail::Id(id) => format!("history item {id}"),
            HistoryToFail::CurrentDownload => {
                "the current history item if identifiable".to_string()
            }
            HistoryToFail::Untracked => {
                "nothing (the current file has no import history)".to_string()
            }
        }
    }
}

#[derive(Debug, Clone)]
struct ApiClient {
    kind: IntegrationKind,
    base_url: String,
    api_key: String,
    agent: Agent,
    /// History records marked failed in this run, so one release is not
    /// failed (and blocklisted) twice.
    failed_history_ids: RefCell<BTreeSet<i64>>,
}

impl ApiClient {
    fn from_settings(kind: IntegrationKind, settings: &ApiSettings) -> Result<Self> {
        let base_url = settings
            .url
            .clone()
            .or_else(|| env_url(kind))
            .ok_or_else(|| {
                anyhow!(
                    "{} API URL is required to inspect and grab a verified redownload",
                    kind.label()
                )
            })?;
        let api_key = settings
            .api_key
            .clone()
            .or_else(|| env_api_key(kind))
            .ok_or_else(|| {
                anyhow!(
                    "{} API key is required to inspect and grab a verified redownload",
                    kind.label()
                )
            })?;

        Ok(Self {
            kind,
            base_url: base_url.trim_end_matches('/').to_string(),
            api_key,
            agent: AgentBuilder::new()
                .timeout_read(Duration::from_secs(30 * 60))
                .timeout_write(Duration::from_secs(5 * 60))
                .timeout_connect(Duration::from_secs(60))
                .build(),
            failed_history_ids: RefCell::new(BTreeSet::new()),
        })
    }

    fn search_releases(&self, target: &Target) -> Result<Vec<Value>> {
        let endpoint = match target {
            Target::SonarrEpisode { episode_id } => {
                format!("{}/api/v3/release?episodeId={}", self.base_url, episode_id)
            }
            Target::RadarrMovie { movie_id } => {
                format!("{}/api/v3/release?movieId={}", self.base_url, movie_id)
            }
        };
        let response = self
            .get(&endpoint)
            .with_context(|| format!("requesting {} manual release search", self.kind.label()))?;
        let releases = response.as_array().cloned().ok_or_else(|| {
            anyhow!(
                "{} release search did not return an array",
                self.kind.label()
            )
        })?;
        let Target::SonarrEpisode { episode_id } = *target else {
            return Ok(releases);
        };
        // Sonarr maps every result of an episode search onto the requested
        // series, even releases of a different show or film whose title only
        // shares a prefix. Drop results whose parsed series title is not the
        // series' title or one of its alternate titles.
        let titles = match self.sonarr_series_titles_for_episode(episode_id) {
            Ok(titles) => titles,
            Err(err) => {
                warn!(
                    "Sonarr language audit could not load series titles for episode {}; not filtering releases by series title: {}",
                    episode_id, err
                );
                return Ok(releases);
            }
        };
        Ok(releases
            .into_iter()
            .filter(|release| {
                let Some(parsed) = release.get("seriesTitle").and_then(Value::as_str) else {
                    return true;
                };
                let matches = parsed_series_title_matches(parsed, &titles);
                if !matches {
                    info!(
                        "Sonarr language audit ignored release '{}' for episode {}: parsed series '{}' is not this series.",
                        release_title(release).unwrap_or_default(),
                        episode_id,
                        parsed
                    );
                }
                matches
            })
            .collect())
    }

    fn sonarr_series_titles_for_episode(&self, episode_id: i64) -> Result<Vec<Vec<String>>> {
        let series_id = self
            .sonarr_episode(episode_id)?
            .get("seriesId")
            .and_then(Value::as_i64)
            .ok_or_else(|| anyhow!("episode {} has no series id", episode_id))?;
        self.sonarr_series_titles(series_id)
    }

    fn sonarr_series_titles(&self, series_id: i64) -> Result<Vec<Vec<String>>> {
        let series = self.get(&format!("{}/api/v3/series/{}", self.base_url, series_id))?;
        Ok(series_title_candidates(&series))
    }

    /// Returns whether Sonarr's parse of `release_title` names the given
    /// series. A release Sonarr cannot parse a series title from never matches.
    fn sonarr_release_title_names_series(
        &self,
        release_title: &str,
        series_id: i64,
    ) -> Result<bool> {
        let endpoint = format!(
            "{}/api/v3/parse?title={}",
            self.base_url,
            url_encode(release_title)
        );
        let parsed = self.get(&endpoint)?;
        if parsed
            .get("series")
            .and_then(|series| series.get("id"))
            .and_then(Value::as_i64)
            == Some(series_id)
        {
            return Ok(true);
        }
        let Some(parsed_title) = parsed
            .get("parsedEpisodeInfo")
            .and_then(|info| info.get("seriesTitle"))
            .and_then(Value::as_str)
        else {
            return Ok(false);
        };
        Ok(parsed_series_title_matches(
            parsed_title,
            &self.sonarr_series_titles(series_id)?,
        ))
    }

    fn redownload_for_target_with_preference(
        &self,
        target: Target,
        history: HistoryToFail,
        requirements: &LanguageRequirements,
        options: RedownloadOptions,
        prefer_non_torrent: bool,
    ) -> Result<RedownloadOutcome> {
        let releases = self.search_releases(&target)?;
        self.redownload_from_releases(
            &releases,
            target,
            history,
            requirements,
            options,
            prefer_non_torrent,
        )
    }

    /// Grabs the best verified replacement among `releases`, then marks the
    /// replaced download failed so Arr blocklists it. Candidates already on the
    /// target's blocklist are skipped; when Arr refuses a grab, the next
    /// candidate is tried.
    fn redownload_from_releases(
        &self,
        releases: &[Value],
        target: Target,
        history: HistoryToFail,
        requirements: &LanguageRequirements,
        options: RedownloadOptions,
        prefer_non_torrent: bool,
    ) -> Result<RedownloadOutcome> {
        let label = self.kind.label();
        let mut candidates = ReplacementCandidates::new(
            self,
            verified_release_candidates(
                releases,
                target,
                requirements,
                options.candidate_policy,
                prefer_non_torrent,
            ),
            target,
            history,
        );
        let Some(mut release) = candidates.next() else {
            return Ok(RedownloadOutcome::NoVerifiedRelease {
                reason: format!(
                    "{} manual search returned no approved release matching {:?} candidate policy for required audio{} languages{}",
                    label,
                    options.candidate_policy,
                    if requirements.subtitles.is_empty() { "" } else { "/subtitle" },
                    candidates.skipped_summary()
                ),
            });
        };
        if options.dry_run {
            let title = release_title(release).unwrap_or_else(|| "<unknown release>".to_string());
            let evidence = release_match_evidence(release, requirements, options.candidate_policy);
            return Ok(RedownloadOutcome::DryRun {
                summary: format!(
                    "would grab '{}' using {:?} policy ({}) and then blocklist {}{}",
                    title,
                    options.candidate_policy,
                    evidence,
                    history.describe(),
                    if release_rejections_are_only_existing_file_cutoff(release) {
                        "; accepting Arr's existing-file/cutoff rejection as a language-upgrade override"
                    } else {
                        ""
                    }
                ),
            });
        }

        let history_id = match history {
            HistoryToFail::Id(id) => Some(id),
            HistoryToFail::CurrentDownload => Some(self.find_current_history_id(self.kind)?.ok_or_else(|| {
                anyhow!(
                    "{} found a verified replacement but could not identify the current download history record to blacklist; refusing to grab replacement.",
                    label
                )
            })?),
            HistoryToFail::Untracked => None,
        };

        let mut attempts = 1;
        while let Err(err) = self.grab_release(release) {
            let failed_title = release_title(release).unwrap_or_default();
            if attempts >= SERVARR_MAX_GRAB_ATTEMPTS {
                return Err(err.context(format!(
                    "{label} refused all {attempts} replacement candidates tried for {} {}; last was '{failed_title}'",
                    target.noun(),
                    target.id()
                )));
            }
            let Some(next) = candidates.next() else {
                return Err(err.context(format!(
                    "{label} refused replacement '{failed_title}' for {} {} and no other verified candidate is left",
                    target.noun(),
                    target.id()
                )));
            };
            warn!(
                "{} language audit could not grab '{}' for {} {}; trying the next candidate: {:#}",
                label,
                failed_title,
                target.noun(),
                target.id(),
                err
            );
            release = next;
            attempts += 1;
        }

        let title = release_title(release).unwrap_or_else(|| "<unknown release>".to_string());
        if let Some(history_id) = history_id {
            let failed_id = self.history_id_to_mark_failed(target, history_id);
            self.mark_history_failed(failed_id)?;
            info!(
                "Marked existing {} download history record {} as failed/blocklisted after grabbing replacement.",
                label, failed_id
            );
        }
        if !matches!(history, HistoryToFail::CurrentDownload) {
            // Audit grabs are checked by the next audit run once Arr imports them.
            let guid = release
                .get("guid")
                .and_then(Value::as_str)
                .map(ToOwned::to_owned);
            let pending = PendingGrab::new(
                self.kind,
                target.noun(),
                target.id(),
                &title,
                guid,
                requirements,
            );
            if let Err(err) = cache::record_pending_grab(pending) {
                warn!(
                    "{} language audit could not remember grabbed release '{}' for a post-import check: {:#}",
                    label, title, err
                );
            }
        }
        Ok(RedownloadOutcome::Grabbed { title })
    }

    /// Checks the replacements earlier audit runs grabbed. Once Arr has
    /// imported one, the current file is assessed against the languages the
    /// grab was meant to provide; a file that still lacks one gets its grab
    /// marked failed, so Arr blocklists the release and this run searches the
    /// item again. Grabs not imported after 14 days are forgotten.
    fn verify_pending_grabs(
        &self,
        dry_run: bool,
        untagged_retag: &UntaggedRetagOptions,
        summary: &mut AuditSummary,
    ) {
        let grabs = match cache::pending_grabs(self.kind) {
            Ok(grabs) => grabs,
            Err(err) => {
                warn!(
                    "{} language audit could not read its pending grabs: {:#}",
                    self.kind.label(),
                    err
                );
                return;
            }
        };
        for grab in grabs {
            self.verify_pending_grab(&grab, dry_run, untagged_retag, summary);
        }
    }

    fn verify_pending_grab(
        &self,
        grab: &PendingGrab,
        dry_run: bool,
        untagged_retag: &UntaggedRetagOptions,
        summary: &mut AuditSummary,
    ) {
        let label = self.kind.label();
        let forget = || {
            if dry_run {
                return;
            }
            if let Err(err) = cache::remove_pending_grab(
                self.kind,
                &grab.target_noun,
                grab.target_id,
                grab.grabbed_at_unix,
            ) {
                warn!(
                    "{} language audit could not update its pending grabs: {:#}",
                    label, err
                );
            }
        };
        let Some(target) = Target::for_pending_grab(self.kind, grab) else {
            warn!(
                "{} language audit dropped pending grab '{}' for unknown target {} {}.",
                label, grab.release_title, grab.target_noun, grab.target_id
            );
            forget();
            return;
        };
        let grabbed_id = match self.imported_pending_grab_history_id(target, grab) {
            Ok(Some(id)) => id,
            Ok(None) => {
                let age = current_unix_secs().saturating_sub(grab.grabbed_at_unix);
                if age >= PENDING_GRAB_MAX_AGE_SECS {
                    info!(
                        "{} language audit stops waiting for '{}' ({} {}) to be imported: grabbed {} day(s) ago.",
                        label,
                        grab.release_title,
                        target.noun(),
                        target.id(),
                        age / 86_400
                    );
                    forget();
                }
                return;
            }
            Err(err) => {
                warn!(
                    "{} language audit could not check whether '{}' ({} {}) was imported: {:#}",
                    label,
                    grab.release_title,
                    target.noun(),
                    target.id(),
                    err
                );
                return;
            }
        };
        let mut lookup_summary = AuditSummary::default();
        let report = match target {
            Target::SonarrEpisode { episode_id } => self
                .sonarr_current_episode_file(episode_id, &mut lookup_summary)
                .map(|file| {
                    assess_sonarr_language_audit_item(
                        self,
                        &file,
                        &grab.requirements,
                        untagged_retag,
                    )
                }),
            Target::RadarrMovie { movie_id } => self
                .radarr_current_movie_file(movie_id, &mut lookup_summary)
                .map(|file| assess_radarr_language_audit_item(&file, &grab.requirements)),
        };
        summary.errors += lookup_summary.errors;
        let Some(report) = report else {
            warn!(
                "{} language audit could not load the imported file of '{}' ({} {}); checking again next run.",
                label,
                grab.release_title,
                target.noun(),
                target.id()
            );
            return;
        };
        if report.satisfied() {
            info!(
                "{} language audit verified imported replacement '{}' for {} {}.",
                label,
                grab.release_title,
                target.noun(),
                target.id()
            );
            if !dry_run {
                self.remove_superseded_downloads(target, grab, summary);
            }
            forget();
            return;
        }
        let actual = format!(
            "audio [{}], subtitles [{}]",
            report.present_audio.join(", "),
            report.present_subtitles.join(", ")
        );
        if dry_run {
            info!(
                "{} language audit dry-run: imported replacement '{}' for {} {} lacks {} (file has {}); would mark grabbed history record {} failed to blocklist it.",
                label,
                grab.release_title,
                target.noun(),
                target.id(),
                report.describe_missing(),
                actual,
                grabbed_id
            );
            return;
        }
        if let Err(err) = self.mark_history_failed(grabbed_id) {
            summary.errors += 1;
            warn!(
                "{} language audit could not blocklist imported replacement '{}' for {} {}: {:#}",
                label,
                grab.release_title,
                target.noun(),
                target.id(),
                err
            );
            return;
        }
        summary.rejected_imports += 1;
        info!(
            "{} language audit blocklisted imported replacement '{}' for {} {}: it lacks {} (file has {}); marked grabbed history record {} failed.",
            label,
            grab.release_title,
            target.noun(),
            target.id(),
            report.describe_missing(),
            actual,
            grabbed_id
        );
        if let Err(err) = cache::clear_no_candidate(self.kind, target.noun(), target.id()) {
            warn!(
                "{} language audit could not clear the no-candidate cooldown of {} {}: {:#}",
                label,
                target.noun(),
                target.id(),
                err
            );
        }
        forget();
    }

    /// Marking the old grab failed makes Arr search the item again (its
    /// history API can't skip that), so Arr may queue a second download
    /// alongside the replacement and import it later over the verified file.
    /// Once the replacement is verified, downloads for only this item that
    /// were queued since the grab are removed without blocklisting.
    fn remove_superseded_downloads(
        &self,
        target: Target,
        grab: &PendingGrab,
        summary: &mut AuditSummary,
    ) {
        let label = self.kind.label();
        let endpoint = match target {
            Target::SonarrEpisode { episode_id } => format!(
                "{}/api/v3/queue/details?episodeIds={}",
                self.base_url, episode_id
            ),
            Target::RadarrMovie { movie_id } => format!(
                "{}/api/v3/queue/details?movieId={}",
                self.base_url, movie_id
            ),
        };
        let records = match self.get(&endpoint) {
            Ok(value) => value.as_array().cloned().unwrap_or_default(),
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "{} language audit could not check the queue of {} {} for downloads that would replace '{}': {:#}",
                    label,
                    target.noun(),
                    target.id(),
                    grab.release_title,
                    err
                );
                return;
            }
        };
        for (queue_id, title) in superseded_queue_items(&records, target, grab) {
            let endpoint = format!(
                "{}/api/v3/queue/{}?removeFromClient=true&blocklist=false&skipRedownload=true",
                self.base_url, queue_id
            );
            match self.delete(&endpoint) {
                Ok(_) => info!(
                    "{} language audit removed queued download '{}' for {} {}: it would replace verified replacement '{}'.",
                    label,
                    title,
                    target.noun(),
                    target.id(),
                    grab.release_title
                ),
                Err(err) => {
                    summary.errors += 1;
                    warn!(
                        "{} language audit could not remove queued download '{}' for {} {}: {:#}",
                        label,
                        title,
                        target.noun(),
                        target.id(),
                        err
                    );
                }
            }
        }
    }

    /// The grabbed history record of `grab` when Arr has imported that
    /// download, found by guid or core title among the target's history
    /// since the grab.
    fn imported_pending_grab_history_id(
        &self,
        target: Target,
        grab: &PendingGrab,
    ) -> Result<Option<i64>> {
        let records = self.target_history_records(target)?;
        let since = grab
            .grabbed_at_unix
            .saturating_sub(PENDING_GRAB_CLOCK_SLACK_SECS);
        let recent = |record: &&Value| {
            record
                .get("date")
                .and_then(Value::as_str)
                .and_then(iso_unix_secs)
                .is_none_or(|date| date >= since)
        };
        let core = core_release_title(&grab.release_title);
        let Some(grabbed) = records
            .iter()
            .filter(recent)
            .filter(|record| history_event_type(record) == Some("grabbed"))
            .find(|record| {
                let guid = record
                    .get("data")
                    .and_then(|data| data.get("guid"))
                    .and_then(Value::as_str);
                (guid.is_some() && guid == grab.guid.as_deref())
                    || record
                        .get("sourceTitle")
                        .and_then(Value::as_str)
                        .is_some_and(|title| core_release_title(title) == core)
            })
        else {
            return Ok(None);
        };
        let Some(grabbed_id) = grabbed.get("id").and_then(Value::as_i64) else {
            return Ok(None);
        };
        let Some(download_id) = grabbed
            .get("downloadId")
            .and_then(Value::as_str)
            .or(grab.download_id.as_deref())
            .filter(|id| !id.is_empty())
        else {
            return Ok(None);
        };
        let imported = records.iter().filter(recent).any(|record| {
            history_event_type(record) == Some("downloadFolderImported")
                && record
                    .get("downloadId")
                    .and_then(Value::as_str)
                    .is_some_and(|id| id.eq_ignore_ascii_case(download_id))
        });
        Ok(imported.then_some(grabbed_id))
    }

    /// Arr blocklists a release only when the history record marked failed
    /// carries the grab's details (indexer, publish date, size). Import records
    /// lack them; Sonarr then fails to parse the publish date and blocklists
    /// nothing. Returns the "grabbed" record of the download that
    /// `history_id` belongs to, or `history_id` itself when none is found.
    fn history_id_to_mark_failed(&self, target: Target, history_id: i64) -> i64 {
        let label = self.kind.label();
        match self.grabbed_history_id_for(target, history_id) {
            Ok(Some(grabbed_id)) => {
                if grabbed_id != history_id {
                    info!(
                        "{} history record {} belongs to the download grabbed in record {}; marking the grab failed so the release is blocklisted.",
                        label, history_id, grabbed_id
                    );
                }
                grabbed_id
            }
            Ok(None) => {
                warn!(
                    "{} has no grabbed history record for the download of record {}; marking record {} failed, which may not blocklist the release.",
                    label, history_id, history_id
                );
                history_id
            }
            Err(err) => {
                warn!(
                    "{} grabbed-history lookup for record {} failed; marking record {} failed, which may not blocklist the release: {:#}",
                    label, history_id, history_id, err
                );
                history_id
            }
        }
    }

    fn grabbed_history_id_for(&self, target: Target, history_id: i64) -> Result<Option<i64>> {
        let records = self.target_history_records(target)?;
        let Some(record) = records
            .iter()
            .find(|record| record.get("id").and_then(Value::as_i64) == Some(history_id))
        else {
            return Ok(None);
        };
        if history_event_type(record) == Some("grabbed") {
            return Ok(Some(history_id));
        }
        let Some(download_id) = record
            .get("downloadId")
            .and_then(Value::as_str)
            .filter(|id| !id.is_empty())
        else {
            return Ok(None);
        };
        if let Some(id) = grabbed_history_id_for_download(&records, download_id) {
            return Ok(Some(id));
        }
        // eventType=1 is "grabbed" in both Sonarr and Radarr.
        let endpoint = format!(
            "{}/api/v3/history?page=1&pageSize=20&sortKey=date&sortDirection=descending&eventType=1&downloadId={}",
            self.base_url,
            url_encode(download_id)
        );
        Ok(grabbed_history_id_for_download(
            &paged_records(&self.get(&endpoint)?),
            download_id,
        ))
    }

    fn target_history_records(&self, target: Target) -> Result<Vec<Value>> {
        match target {
            Target::SonarrEpisode { episode_id } => {
                let endpoint = format!(
                    "{}/api/v3/history?page=1&pageSize=50&sortKey=date&sortDirection=descending&episodeId={}",
                    self.base_url, episode_id
                );
                Ok(paged_records(&self.get(&endpoint)?))
            }
            Target::RadarrMovie { movie_id } => {
                let endpoint = format!(
                    "{}/api/v3/history/movie?movieId={}",
                    self.base_url, movie_id
                );
                Ok(self.get(&endpoint)?.as_array().cloned().unwrap_or_default())
            }
        }
    }

    /// Core titles of the release behind the target's current file: the
    /// history records of the download that imported it (its import and grab
    /// records) and the file's scene name.
    fn current_release_titles(&self, target: Target, history: HistoryToFail) -> BTreeSet<String> {
        let label = self.kind.label();
        let mut titles = Vec::new();
        match self.target_history_records(target) {
            Ok(records) => {
                let current_download_id = match history {
                    HistoryToFail::Id(id) => records
                        .iter()
                        .find(|record| record.get("id").and_then(Value::as_i64) == Some(id))
                        .and_then(|record| {
                            titles.extend(
                                record
                                    .get("sourceTitle")
                                    .and_then(Value::as_str)
                                    .map(ToOwned::to_owned),
                            );
                            record.get("downloadId").and_then(Value::as_str)
                        })
                        .map(ToOwned::to_owned),
                    HistoryToFail::CurrentDownload => download_id(self.kind),
                    HistoryToFail::Untracked => None,
                };
                if let Some(download_id) = current_download_id.filter(|id| !id.is_empty()) {
                    titles.extend(
                        records
                            .iter()
                            .filter(|record| {
                                record
                                    .get("downloadId")
                                    .and_then(Value::as_str)
                                    .is_some_and(|id| id.eq_ignore_ascii_case(&download_id))
                            })
                            .filter_map(|record| record.get("sourceTitle").and_then(Value::as_str))
                            .map(ToOwned::to_owned),
                    );
                }
            }
            Err(err) => warn!(
                "{} language audit could not load history of {} {} to identify its current release: {:#}",
                label,
                target.noun(),
                target.id(),
                err
            ),
        }
        if let HistoryToFail::CurrentDownload = history {
            titles.extend(match self.kind {
                IntegrationKind::Sonarr => first_env(&["sonarr_episodefile_scenename"]),
                IntegrationKind::Radarr => first_env(&["radarr_moviefile_scenename"]),
            });
        }
        match self.current_file_scene_name(target) {
            Ok(scene_name) => titles.extend(scene_name),
            Err(err) => warn!(
                "{} language audit could not load the current file of {} {} to identify its release: {:#}",
                label,
                target.noun(),
                target.id(),
                err
            ),
        }
        titles
            .iter()
            .map(|title| core_release_title(title))
            .filter(|core| !core.is_empty())
            .collect()
    }

    fn current_file_scene_name(&self, target: Target) -> Result<Option<String>> {
        let file = match target {
            Target::SonarrEpisode { episode_id } => {
                match self
                    .sonarr_episode(episode_id)?
                    .get("episodeFileId")
                    .and_then(Value::as_i64)
                    .filter(|id| *id > 0)
                {
                    Some(file_id) => self.sonarr_episode_file(file_id)?,
                    None => return Ok(None),
                }
            }
            Target::RadarrMovie { movie_id } => {
                match self
                    .radarr_movie(movie_id)?
                    .get("movieFileId")
                    .and_then(Value::as_i64)
                    .filter(|id| *id > 0)
                {
                    Some(file_id) => self.radarr_movie_file(file_id)?,
                    None => return Ok(None),
                }
            }
        };
        Ok(file
            .get("sceneName")
            .and_then(Value::as_str)
            .filter(|name| !name.trim().is_empty())
            .map(ToOwned::to_owned))
    }

    /// Core titles (see `core_release_title`) Arr has blocklisted for `target`. Arr matches
    /// its blocklist per indexer, so a release blocklisted from one indexer is
    /// still offered (and grabbed) from another unless it is skipped here.
    fn blocklisted_release_titles(
        &self,
        target: Target,
        sample_release: &Value,
    ) -> BTreeSet<String> {
        match self.blocklist_records(target, sample_release) {
            Ok(records) => records
                .iter()
                .filter_map(|record| record.get("sourceTitle").and_then(Value::as_str))
                .map(core_release_title)
                .collect(),
            Err(err) => {
                warn!(
                    "{} language audit could not load the blocklist for {} {}; not skipping blocklisted candidates: {:#}",
                    self.kind.label(),
                    target.noun(),
                    target.id(),
                    err
                );
                BTreeSet::new()
            }
        }
    }

    fn blocklist_records(&self, target: Target, sample_release: &Value) -> Result<Vec<Value>> {
        match target {
            Target::SonarrEpisode { episode_id } => {
                let series_id = match ["mappedSeriesId", "seriesId"]
                    .iter()
                    .find_map(|key| sample_release.get(*key).and_then(Value::as_i64))
                {
                    Some(id) => id,
                    None => self
                        .sonarr_episode(episode_id)?
                        .get("seriesId")
                        .and_then(Value::as_i64)
                        .ok_or_else(|| anyhow!("episode {} has no series id", episode_id))?,
                };
                let endpoint = format!(
                    "{}/api/v3/blocklist?page=1&pageSize={}&sortKey=date&sortDirection=descending&seriesIds={}",
                    self.base_url, SERVARR_BLOCKLIST_PAGE_SIZE, series_id
                );
                Ok(paged_records(&self.get(&endpoint)?)
                    .into_iter()
                    .filter(|record| {
                        sonarr_blocklist_record_covers_episode(record, series_id, episode_id)
                    })
                    .collect())
            }
            Target::RadarrMovie { movie_id } => {
                let endpoint = format!(
                    "{}/api/v3/blocklist/movie?movieId={}",
                    self.base_url, movie_id
                );
                Ok(self
                    .get(&endpoint)?
                    .as_array()
                    .cloned()
                    .unwrap_or_default()
                    .into_iter()
                    .filter(|record| {
                        record
                            .get("movieId")
                            .and_then(Value::as_i64)
                            .is_none_or(|id| id == movie_id)
                    })
                    .collect())
            }
        }
    }

    fn sonarr_recent_import_history(&self, lookback_days: u32) -> Result<Vec<Value>> {
        let mut out = Vec::new();
        let min_day = current_day_number().saturating_sub(lookback_days as i64);
        for page in 1..=SERVARR_HISTORY_MAX_PAGES {
            let endpoint = format!(
                "{}/api/v3/history?page={page}&pageSize={SERVARR_HISTORY_PAGE_SIZE}&sortKey=date&sortDirection=descending&includeSeries=true&includeEpisode=true",
                self.base_url
            );
            let response = self.get(&endpoint)?;
            let records = response
                .get("records")
                .and_then(Value::as_array)
                .cloned()
                .unwrap_or_default();
            if records.is_empty() {
                break;
            }
            let mut saw_old = false;
            for record in records {
                if let Some(day) = record
                    .get("date")
                    .and_then(Value::as_str)
                    .and_then(iso_day_number)
                {
                    if day < min_day {
                        saw_old = true;
                        continue;
                    }
                }
                if record.get("eventType").and_then(Value::as_str) == Some("downloadFolderImported")
                {
                    out.push(record);
                }
            }
            if saw_old {
                break;
            }
        }
        Ok(out)
    }

    fn sonarr_inventory_episode_files_for_ids(
        &self,
        episode_ids: &[i64],
    ) -> Result<Vec<(i64, Value)>> {
        let mut out = Vec::new();
        for &episode_id in episode_ids {
            let episode = self.sonarr_episode(episode_id)?;
            let Some(file_id) = episode.get("episodeFileId").and_then(Value::as_i64) else {
                continue;
            };
            if file_id <= 0 {
                continue;
            }
            let file = self.sonarr_episode_file(file_id)?;
            out.push((episode_id, file));
        }
        Ok(out)
    }

    fn sonarr_inventory_episode_files(&self) -> Result<Vec<(i64, Value)>> {
        Ok(self
            .sonarr_inventory_episode_file_items()?
            .into_iter()
            .map(|item| (item.episode_id, item.episode_file))
            .collect())
    }

    fn sonarr_inventory_episode_file_items(&self) -> Result<Vec<SonarrInventoryItem>> {
        let series = self
            .get(&format!("{}/api/v3/series", self.base_url))?
            .as_array()
            .cloned()
            .ok_or_else(|| anyhow!("Sonarr series endpoint did not return an array"))?;
        let mut out = Vec::new();
        for item in series {
            let Some(series_id) = item.get("id").and_then(Value::as_i64) else {
                continue;
            };
            let endpoint = format!(
                "{}/api/v3/episode?seriesId={}&includeEpisodeFile=true",
                self.base_url, series_id
            );
            let episodes = self
                .get(&endpoint)?
                .as_array()
                .cloned()
                .ok_or_else(|| anyhow!("Sonarr episode endpoint did not return an array"))?;
            for episode in episodes {
                if episode.get("hasFile").and_then(Value::as_bool) == Some(false) {
                    continue;
                }
                let Some(episode_id) = episode.get("id").and_then(Value::as_i64) else {
                    continue;
                };
                let Some(file_id) = episode.get("episodeFileId").and_then(Value::as_i64) else {
                    continue;
                };
                let air_day = episode
                    .get("airDateUtc")
                    .or_else(|| episode.get("airDate"))
                    .and_then(Value::as_str)
                    .and_then(iso_day_number);
                if let Some(file) = episode.get("episodeFile").filter(|file| file.is_object()) {
                    out.push(SonarrInventoryItem {
                        episode_id,
                        episode_file: file.clone(),
                        air_day,
                    });
                    continue;
                }
                match self.sonarr_episode_file(file_id) {
                    Ok(file) => out.push(SonarrInventoryItem {
                        episode_id,
                        episode_file: file,
                        air_day,
                    }),
                    Err(err) => warn!(
                        "Sonarr inventory language audit could not fetch episode file {} for episode {}: {}",
                        file_id, episode_id, err
                    ),
                }
            }
        }
        Ok(out)
    }

    fn sonarr_latest_import_history_id(&self, episode_id: i64) -> Result<Option<i64>> {
        let endpoint = format!(
            "{}/api/v3/history?page=1&pageSize=20&sortKey=date&sortDirection=descending&episodeId={}",
            self.base_url, episode_id
        );
        let response = self.get(&endpoint)?;
        let records = response
            .get("records")
            .and_then(Value::as_array)
            .cloned()
            .unwrap_or_default();
        Ok(records
            .iter()
            .find(|record| {
                record.get("eventType").and_then(Value::as_str) == Some("downloadFolderImported")
            })
            .and_then(|record| record.get("id").and_then(Value::as_i64)))
    }

    fn sonarr_current_episode_file(
        &self,
        episode_id: i64,
        summary: &mut AuditSummary,
    ) -> Option<Value> {
        let episode = match self.sonarr_episode(episode_id) {
            Ok(episode) => episode,
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "Sonarr language audit could not fetch episode {}: {}",
                    episode_id, err
                );
                return None;
            }
        };
        let file_id = episode.get("episodeFileId").and_then(Value::as_i64)?;
        if file_id <= 0 {
            return None;
        }
        match self.sonarr_episode_file(file_id) {
            Ok(file) => Some(file),
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "Sonarr language audit could not fetch episode file {}: {}",
                    file_id, err
                );
                None
            }
        }
    }

    fn radarr_current_movie_file(
        &self,
        movie_id: i64,
        summary: &mut AuditSummary,
    ) -> Option<Value> {
        let movie = match self.radarr_movie(movie_id) {
            Ok(movie) => movie,
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "Radarr language audit could not fetch movie {}: {}",
                    movie_id, err
                );
                return None;
            }
        };
        let file_id = movie.get("movieFileId").and_then(Value::as_i64)?;
        match self.radarr_movie_file(file_id) {
            Ok(file) => Some(file),
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "Radarr language audit could not fetch movie file {}: {}",
                    file_id, err
                );
                None
            }
        }
    }

    fn sonarr_episode(&self, episode_id: i64) -> Result<Value> {
        self.get(&format!("{}/api/v3/episode/{}", self.base_url, episode_id))
    }

    fn sonarr_episode_file(&self, file_id: i64) -> Result<Value> {
        self.get(&format!("{}/api/v3/episodefile/{}", self.base_url, file_id))
    }

    fn radarr_recent_import_history(&self, lookback_days: u32) -> Result<Vec<Value>> {
        let mut out = Vec::new();
        let min_day = current_day_number().saturating_sub(lookback_days as i64);
        for page in 1..=SERVARR_HISTORY_MAX_PAGES {
            let endpoint = format!(
                "{}/api/v3/history?page={page}&pageSize={SERVARR_HISTORY_PAGE_SIZE}&sortKey=date&sortDirection=descending&includeMovie=true",
                self.base_url
            );
            let response = self.get(&endpoint)?;
            let records = response
                .get("records")
                .and_then(Value::as_array)
                .cloned()
                .unwrap_or_default();
            if records.is_empty() {
                break;
            }
            let mut saw_old = false;
            for record in records {
                if let Some(day) = record
                    .get("date")
                    .and_then(Value::as_str)
                    .and_then(iso_day_number)
                {
                    if day < min_day {
                        saw_old = true;
                        continue;
                    }
                }
                if record.get("eventType").and_then(Value::as_str) == Some("downloadFolderImported")
                {
                    out.push(record);
                }
            }
            if saw_old {
                break;
            }
        }
        Ok(out)
    }

    fn radarr_inventory_movie_file_items(&self) -> Result<Vec<RadarrInventoryItem>> {
        let movies = self
            .get(&format!("{}/api/v3/movie", self.base_url))?
            .as_array()
            .cloned()
            .ok_or_else(|| anyhow!("Radarr movie endpoint did not return an array"))?;
        let mut out = Vec::new();
        for movie in movies {
            if movie.get("hasFile").and_then(Value::as_bool) == Some(false) {
                continue;
            }
            let Some(movie_id) = movie.get("id").and_then(Value::as_i64) else {
                continue;
            };
            let release_day = movie
                .get("digitalRelease")
                .or_else(|| movie.get("physicalRelease"))
                .or_else(|| movie.get("inCinemas"))
                .and_then(Value::as_str)
                .and_then(iso_day_number)
                .or_else(|| {
                    movie
                        .get("year")
                        .and_then(Value::as_i64)
                        .map(|year| days_from_civil(year, 1, 1))
                });
            if let Some(file) = movie.get("movieFile").filter(|file| file.is_object()) {
                out.push(RadarrInventoryItem {
                    movie_id,
                    movie_file: file.clone(),
                    release_day,
                });
                continue;
            }
            let Some(file_id) = movie.get("movieFileId").and_then(Value::as_i64) else {
                continue;
            };
            match self.radarr_movie_file(file_id) {
                Ok(file) => out.push(RadarrInventoryItem {
                    movie_id,
                    movie_file: file,
                    release_day,
                }),
                Err(err) => warn!(
                    "Radarr inventory language audit could not fetch movie file {} for movie {}: {}",
                    file_id, movie_id, err
                ),
            }
        }
        Ok(out)
    }

    fn radarr_latest_import_history_id(&self, movie_id: i64) -> Result<Option<i64>> {
        let endpoint = format!(
            "{}/api/v3/history?page=1&pageSize=20&sortKey=date&sortDirection=descending&movieId={}",
            self.base_url, movie_id
        );
        let response = self.get(&endpoint)?;
        let records = response
            .get("records")
            .and_then(Value::as_array)
            .cloned()
            .unwrap_or_default();
        Ok(records
            .iter()
            .find(|record| {
                record.get("eventType").and_then(Value::as_str) == Some("downloadFolderImported")
            })
            .and_then(|record| record.get("id").and_then(Value::as_i64)))
    }

    fn sonarr_queue_records(&self) -> Result<Vec<Value>> {
        let response = self.get(&format!(
            "{}/api/v3/queue?page=1&pageSize=100&includeSeries=true&includeEpisode=true",
            self.base_url
        ))?;
        Ok(response
            .get("records")
            .and_then(Value::as_array)
            .cloned()
            .unwrap_or_default())
    }

    fn radarr_queue_records(&self) -> Result<Vec<Value>> {
        let response = self.get(&format!(
            "{}/api/v3/queue?page=1&pageSize=100&includeMovie=true",
            self.base_url
        ))?;
        Ok(response
            .get("records")
            .and_then(Value::as_array)
            .cloned()
            .unwrap_or_default())
    }

    fn sonarr_force_import_pending_language_upgrades(
        &self,
        records: &[Value],
        requirements: &LanguageRequirements,
        options: RedownloadOptions,
        episode_ids_filter: &[i64],
    ) -> Result<AuditSummary> {
        let mut summary = AuditSummary::default();
        for queue_item in records {
            let state = queue_item
                .get("trackedDownloadState")
                .and_then(Value::as_str)
                .unwrap_or_default();
            let status = queue_item
                .get("status")
                .and_then(Value::as_str)
                .unwrap_or_default();
            if status != "completed" || !matches!(state, "importPending" | "importBlocked") {
                continue;
            }
            let Some(episode_id) =
                queue_item
                    .get("episodeId")
                    .and_then(Value::as_i64)
                    .or_else(|| {
                        queue_item
                            .get("episode")
                            .and_then(|episode| episode.get("id"))
                            .and_then(Value::as_i64)
                    })
            else {
                continue;
            };
            if !episode_ids_filter.is_empty() && !episode_ids_filter.contains(&episode_id) {
                continue;
            }
            let Some(download_id) = queue_item
                .get("downloadId")
                .and_then(Value::as_str)
                .map(str::to_string)
            else {
                continue;
            };
            let current_file_id = match self
                .sonarr_episode_file_id_for_queue_item(queue_item, episode_id)
            {
                Ok(Some(file_id)) => file_id,
                Ok(None) => continue,
                Err(err) => {
                    summary.errors += 1;
                    warn!(
                        "Sonarr language audit could not resolve current episode file for pending episode {}: {}",
                        episode_id, err
                    );
                    continue;
                }
            };
            let current_file = match self.sonarr_episode_file(current_file_id) {
                Ok(file) => file,
                Err(err) => {
                    summary.errors += 1;
                    warn!(
                        "Sonarr language audit could not fetch current episode file {} for pending episode {}: {}",
                        current_file_id, episode_id, err
                    );
                    continue;
                }
            };
            let current_report = language_report_from_media_file(&current_file, requirements);
            if current_report.satisfied() {
                continue;
            }
            let title = queue_item
                .get("title")
                .and_then(Value::as_str)
                .unwrap_or("<pending import>");
            let series_id = queue_item
                .get("seriesId")
                .and_then(Value::as_i64)
                .or_else(|| {
                    queue_item
                        .get("series")
                        .and_then(|series| series.get("id"))
                        .and_then(Value::as_i64)
                });
            // Sonarr links a grabbed release to the episode it was searched
            // for, even when the release is a different show or film, and
            // then blocks the import. Only force imports whose release title
            // names this series.
            let names_series = match series_id {
                Some(series_id) => self.sonarr_release_title_names_series(title, series_id),
                None => Ok(false),
            };
            match names_series {
                Ok(true) => {}
                Ok(false) => {
                    info!(
                        "Sonarr language audit will not force-import '{}' for episode {}: the release title does not name this series.",
                        title, episode_id
                    );
                    continue;
                }
                Err(err) => {
                    summary.errors += 1;
                    warn!(
                        "Sonarr language audit could not check the series of '{}' for episode {}: {}",
                        title, episode_id, err
                    );
                    continue;
                }
            }
            let manual_items = match self.sonarr_manual_import_items(&download_id) {
                Ok(items) => items,
                Err(err) => {
                    summary.errors += 1;
                    warn!(
                        "Sonarr language audit could not list manual import items for {} episode {}: {}",
                        state, episode_id, err
                    );
                    continue;
                }
            };
            let Some(item) = manual_items.into_iter().find(|item| {
                sonarr_manual_import_item_matches_episode(item, episode_id)
                    && pending_import_satisfies(
                        IntegrationKind::Sonarr,
                        item,
                        queue_item,
                        requirements,
                        options.candidate_policy,
                    )
            }) else {
                continue;
            };
            summary.missing += 1;
            summary.searched += 1;
            if options.dry_run {
                summary.dry_run += 1;
                info!(
                    "Sonarr language audit dry-run: would force-import {} episode {} from '{}'.",
                    state, episode_id, title
                );
                continue;
            }
            // Sonarr's ManualImport command replaces the existing episode file
            // itself, so the current file is only removed once the replacement
            // has actually been imported.
            if let Err(err) = self.sonarr_command_manual_import(item, queue_item, episode_id) {
                summary.errors += 1;
                warn!(
                    "Sonarr language audit could not import '{}' for episode {}; kept the current file: {}",
                    title, episode_id, err
                );
                continue;
            }
            match self
                .sonarr_episode(episode_id)
                .map(|episode| episode.get("episodeFileId").and_then(Value::as_i64))
            {
                Ok(Some(new_file_id)) if new_file_id > 0 && new_file_id != current_file_id => {}
                Ok(_) => {
                    summary.errors += 1;
                    warn!(
                        "Sonarr language audit import of '{}' did not replace episode {} file {}; leaving the queue item in place.",
                        title, episode_id, current_file_id
                    );
                    continue;
                }
                Err(err) => {
                    summary.errors += 1;
                    warn!(
                        "Sonarr language audit could not confirm the import of '{}' for episode {}: {}",
                        title, episode_id, err
                    );
                    continue;
                }
            }
            if let Some(queue_id) = queue_item.get("id").and_then(Value::as_i64) {
                if let Err(err) = self.sonarr_delete_queue_item(queue_id) {
                    warn!(
                        "Sonarr language audit force-imported episode {} but could not remove completed queue item {}: {}",
                        episode_id, queue_id, err
                    );
                }
            }
            summary.grabbed += 1;
            info!(
                "Sonarr language audit force-imported {} language upgrade for episode {} from '{}'.",
                state, episode_id, title
            );
        }
        Ok(summary)
    }

    fn sonarr_episode_file_id_for_queue_item(
        &self,
        queue_item: &Value,
        episode_id: i64,
    ) -> Result<Option<i64>> {
        if let Some(file_id) = queue_item
            .get("episodeFileId")
            .and_then(Value::as_i64)
            .or_else(|| {
                queue_item
                    .get("episode")
                    .and_then(|episode| episode.get("episodeFileId"))
                    .and_then(Value::as_i64)
            })
        {
            return Ok(Some(file_id));
        }
        Ok(self
            .sonarr_episode(episode_id)?
            .get("episodeFileId")
            .and_then(Value::as_i64))
    }

    fn sonarr_manual_import_items(&self, download_id: &str) -> Result<Vec<Value>> {
        let endpoint = format!(
            "{}/api/v3/manualimport?downloadId={}&filterExistingFiles=false",
            self.base_url,
            url_encode(download_id)
        );
        self.get(&endpoint)?
            .as_array()
            .cloned()
            .ok_or_else(|| anyhow!("Sonarr manual import did not return an array"))
    }

    /// Imports one manual-import item through Sonarr's ManualImport command and
    /// waits for the command to finish. `POST /api/v3/manualimport` only
    /// re-evaluates items and never imports them, so it must not be used here.
    fn sonarr_command_manual_import(
        &self,
        item: Value,
        queue_item: &Value,
        episode_id: i64,
    ) -> Result<()> {
        let series_id = item
            .get("seriesId")
            .and_then(Value::as_i64)
            .or_else(|| {
                item.get("series")
                    .and_then(|series| series.get("id"))
                    .and_then(Value::as_i64)
            })
            .or_else(|| queue_item.get("seriesId").and_then(Value::as_i64))
            .ok_or_else(|| anyhow!("manual import item has no series id"))?;
        let mut file = serde_json::Map::new();
        file.insert(
            "path".to_string(),
            item.get("path").cloned().unwrap_or(Value::Null),
        );
        file.insert("seriesId".to_string(), Value::from(series_id));
        file.insert("episodeIds".to_string(), serde_json::json!([episode_id]));
        for key in ["quality", "languages", "releaseGroup", "downloadId"] {
            if let Some(value) = item.get(key) {
                file.insert(key.to_string(), value.clone());
            }
        }
        if !file.contains_key("downloadId") {
            if let Some(download_id) = queue_item.get("downloadId") {
                file.insert("downloadId".to_string(), download_id.clone());
            }
        }
        file.insert(
            "indexerFlags".to_string(),
            item.get("indexerFlags")
                .cloned()
                .unwrap_or_else(|| Value::from(0)),
        );
        file.insert(
            "releaseType".to_string(),
            item.get("releaseType")
                .cloned()
                .unwrap_or_else(|| Value::from("singleEpisode")),
        );
        let body = serde_json::json!({
            "name": "ManualImport",
            "files": [Value::Object(file)],
            "importMode": "auto",
        });
        let endpoint = format!("{}/api/v3/command", self.base_url);
        let command = self.post_json(&endpoint, &body)?;
        let command_id = command
            .get("id")
            .and_then(Value::as_i64)
            .ok_or_else(|| anyhow!("Sonarr ManualImport command returned no id"))?;
        self.wait_for_command(command_id)
    }

    fn wait_for_command(&self, command_id: i64) -> Result<()> {
        let endpoint = format!("{}/api/v3/command/{}", self.base_url, command_id);
        for attempt in 0..SERVARR_COMMAND_MAX_POLLS {
            if attempt > 0 {
                std::thread::sleep(SERVARR_COMMAND_POLL_INTERVAL);
            }
            let command = self.get(&endpoint)?;
            match command.get("status").and_then(Value::as_str) {
                Some("completed") => return Ok(()),
                Some(status @ ("failed" | "aborted" | "cancelled" | "orphaned")) => {
                    let message = command
                        .get("message")
                        .and_then(Value::as_str)
                        .unwrap_or_default();
                    bail!("command {} {}: {}", command_id, status, message);
                }
                _ => {}
            }
        }
        bail!("command {} did not finish in time", command_id)
    }

    fn sonarr_delete_queue_item(&self, queue_id: i64) -> Result<()> {
        self.sonarr_delete_queue_item_with_options(queue_id, false, false)
    }

    fn sonarr_delete_queue_item_with_options(
        &self,
        queue_id: i64,
        remove_from_client: bool,
        blocklist: bool,
    ) -> Result<()> {
        let endpoint = format!(
            "{}/api/v3/queue/{}?removeFromClient={}&blocklist={}",
            self.base_url, queue_id, remove_from_client, blocklist
        );
        self.delete(&endpoint)?;
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn sonarr_remove_bad_queue_items(
        &self,
        records: &[Value],
        requirements: &LanguageRequirements,
        options: RedownloadOptions,
        stale_queue_days: u32,
        stale_queue_max_removals: usize,
        no_candidate_cooldown_days: u32,
        summary: &mut AuditSummary,
    ) -> Result<usize> {
        let mut removed_items = 0usize;
        let mut stale_removals = 0usize;
        let mut candidates: Vec<(&Value, &'static str)> = records
            .iter()
            .filter_map(|queue_item| {
                sonarr_bad_queue_reason(queue_item, stale_queue_days)
                    .map(|reason| (queue_item, reason))
            })
            .collect();
        candidates.sort_by(|(left_item, left_reason), (right_item, right_reason)| {
            sonarr_bad_queue_sort_key(left_item, left_reason)
                .cmp(&sonarr_bad_queue_sort_key(right_item, right_reason))
        });

        for (queue_item, reason) in candidates {
            if reason == "stale zero-size torrent queue item"
                && stale_queue_max_removals > 0
                && stale_removals >= stale_queue_max_removals
            {
                info!(
                    "Sonarr language audit skipping stale zero-size queue cleanup because max removals ({}) was reached.",
                    stale_queue_max_removals
                );
                continue;
            }
            let Some(queue_id) = queue_item.get("id").and_then(Value::as_i64) else {
                continue;
            };
            let title = queue_item
                .get("title")
                .and_then(Value::as_str)
                .unwrap_or("<queue item>");
            if options.dry_run {
                info!(
                    "Sonarr language audit dry-run: would remove and blocklist bad queue item {} ('{}'): {}.",
                    queue_id, title, reason
                );
            } else {
                self.sonarr_delete_queue_item_with_options(queue_id, true, true)?;
                removed_items += 1;
                info!(
                    "Sonarr language audit removed and blocklisted bad queue item {} ('{}'): {}.",
                    queue_id, title, reason
                );
            }

            if reason == "stale zero-size torrent queue item" {
                stale_removals += 1;
                for episode_id in sonarr_queue_item_episode_ids(queue_item) {
                    self.sonarr_search_replacement_after_bad_queue_item(
                        episode_id,
                        requirements,
                        options,
                        no_candidate_cooldown_days,
                        summary,
                    );
                }
            }
        }
        Ok(removed_items)
    }

    fn sonarr_search_replacement_after_bad_queue_item(
        &self,
        episode_id: i64,
        requirements: &LanguageRequirements,
        options: RedownloadOptions,
        no_candidate_cooldown_days: u32,
        summary: &mut AuditSummary,
    ) {
        summary.missing += 1;
        summary.searched += 1;
        let history_id = match self.sonarr_latest_import_history_id(episode_id) {
            Ok(Some(id)) => id,
            Ok(None) if options.dry_run => 0,
            Ok(None) => {
                summary.errors += 1;
                warn!(
                    "Sonarr language audit removed stale queue item for episode {} but could not identify import history; refusing replacement search.",
                    episode_id
                );
                return;
            }
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "Sonarr language audit removed stale queue item for episode {} but could not fetch import history: {}",
                    episode_id, err
                );
                return;
            }
        };
        self.apply_audit_redownload_outcome_with_preference(
            Target::SonarrEpisode { episode_id },
            HistoryToFail::Id(history_id),
            requirements,
            options,
            no_candidate_cooldown_days,
            true,
            summary,
        );
    }

    fn radarr_movie(&self, movie_id: i64) -> Result<Value> {
        self.get(&format!("{}/api/v3/movie/{}", self.base_url, movie_id))
    }

    fn radarr_movie_file(&self, file_id: i64) -> Result<Value> {
        self.get(&format!("{}/api/v3/moviefile/{}", self.base_url, file_id))
    }

    fn radarr_force_import_pending_language_upgrades(
        &self,
        records: &[Value],
        requirements: &LanguageRequirements,
        options: RedownloadOptions,
    ) -> Result<AuditSummary> {
        let mut summary = AuditSummary::default();
        for queue_item_ref in records {
            let mut queue_item = queue_item_ref.clone();
            let state = queue_item
                .get("trackedDownloadState")
                .and_then(Value::as_str)
                .unwrap_or_default();
            let status = queue_item
                .get("status")
                .and_then(Value::as_str)
                .unwrap_or_default();
            if state != "importPending" || status != "completed" {
                continue;
            }
            let Some(download_id) = queue_item
                .get("downloadId")
                .and_then(Value::as_str)
                .map(str::to_string)
            else {
                continue;
            };
            let Some(movie_id) = queue_item
                .get("movieId")
                .and_then(Value::as_i64)
                .or_else(|| {
                    queue_item
                        .get("movie")
                        .and_then(|m| m.get("id"))
                        .and_then(Value::as_i64)
                })
                .or_else(|| {
                    self.radarr_movie_id_for_download(&download_id)
                        .ok()
                        .flatten()
                })
            else {
                continue;
            };
            if queue_item.get("movie").and_then(|m| m.get("id")).is_none() {
                match self.get(&format!("{}/api/v3/movie/{}", self.base_url, movie_id)) {
                    Ok(movie) => {
                        if let Value::Object(ref mut map) = queue_item {
                            map.insert("movie".to_string(), movie);
                        }
                    }
                    Err(err) => warn!(
                        "Radarr language audit could not hydrate movie {} for pending import '{}': {}",
                        movie_id, download_id, err
                    ),
                }
            }
            let current_file_id = queue_item
                .get("movie")
                .and_then(|m| m.get("movieFileId"))
                .and_then(Value::as_i64)
                .unwrap_or(0);
            let current_report = queue_item
                .get("movie")
                .and_then(|m| m.get("movieFile"))
                .map(|current_file| language_report_from_episode_file(current_file, requirements))
                .unwrap_or_else(|| report_from_present(Vec::new(), Vec::new(), requirements));
            if current_report.satisfied() {
                continue;
            }
            let manual_items = self.radarr_manual_import_items(&download_id, movie_id)?;
            let Some(item) = manual_items.into_iter().find(|item| {
                pending_import_satisfies(
                    IntegrationKind::Radarr,
                    item,
                    &queue_item,
                    requirements,
                    options.candidate_policy,
                )
            }) else {
                continue;
            };
            summary.missing += 1;
            summary.searched += 1;
            let title = queue_item
                .get("title")
                .and_then(Value::as_str)
                .unwrap_or("<pending import>");
            if options.dry_run {
                summary.dry_run += 1;
                info!(
                    "Radarr language audit dry-run: would force-import pending movie {} from '{}'.",
                    movie_id, title
                );
                continue;
            }
            self.radarr_command_manual_import(item, movie_id, current_file_id, &queue_item)?;
            summary.grabbed += 1;
            info!(
                "Radarr language audit force-imported pending language upgrade for movie {} from '{}'.",
                movie_id, title
            );
        }
        Ok(summary)
    }

    fn radarr_movie_id_for_download(&self, download_id: &str) -> Result<Option<i64>> {
        let endpoint = format!(
            "{}/api/v3/history?page=1&pageSize=10&sortKey=date&sortDirection=descending&downloadId={}",
            self.base_url,
            url_encode(download_id)
        );
        let response = self.get(&endpoint)?;
        let records = response
            .get("records")
            .and_then(Value::as_array)
            .cloned()
            .unwrap_or_default();
        Ok(records
            .iter()
            .filter_map(|record| record.get("movieId").and_then(Value::as_i64))
            .next())
    }

    fn radarr_manual_import_items(&self, download_id: &str, movie_id: i64) -> Result<Vec<Value>> {
        let endpoint = format!(
            "{}/api/v3/manualimport?downloadId={}&movieId={}&filterExistingFiles=false",
            self.base_url,
            url_encode(download_id),
            movie_id
        );
        self.get(&endpoint)?
            .as_array()
            .cloned()
            .ok_or_else(|| anyhow!("Radarr manual import did not return an array"))
    }

    fn radarr_command_manual_import(
        &self,
        mut item: Value,
        movie_id: i64,
        current_file_id: i64,
        queue_item: &Value,
    ) -> Result<()> {
        if radarr_manual_import_item_has_unknown_movie_rejection(&item) {
            if let Some(parseable_path) = radarr_create_parseable_import_copy(&item, queue_item)? {
                warn!(
                    "Radarr manual import item for movie {} had Unknown Movie rejection; retrying with parse-friendly path '{}'.",
                    movie_id,
                    parseable_path.display()
                );
                if let Value::Object(ref mut map) = item {
                    map.insert(
                        "path".to_string(),
                        Value::from(parseable_path.to_string_lossy().to_string()),
                    );
                    if let Some(name) = parseable_path.file_name().and_then(|x| x.to_str()) {
                        map.insert("relativePath".to_string(), Value::from(name.to_string()));
                        map.insert(
                            "name".to_string(),
                            Value::from(
                                parseable_path
                                    .file_stem()
                                    .and_then(|x| x.to_str())
                                    .unwrap_or(name)
                                    .to_string(),
                            ),
                        );
                    }
                    map.insert("rejections".to_string(), Value::Array(Vec::new()));
                }
            }
        }

        let mut file = serde_json::Map::new();
        file.insert(
            "path".to_string(),
            item.get("path").cloned().unwrap_or(Value::Null),
        );
        file.insert("movieId".to_string(), Value::from(movie_id));
        file.insert(
            "quality".to_string(),
            item.get("quality").cloned().unwrap_or(Value::Null),
        );
        file.insert(
            "languages".to_string(),
            item.get("languages")
                .cloned()
                .unwrap_or_else(|| Value::Array(Vec::new())),
        );
        file.insert(
            "releaseGroup".to_string(),
            item.get("releaseGroup").cloned().unwrap_or(Value::Null),
        );
        file.insert(
            "indexerFlags".to_string(),
            item.get("indexerFlags")
                .cloned()
                .unwrap_or_else(|| Value::from(0)),
        );
        if let Some(download_id) = item.get("downloadId").cloned() {
            file.insert("downloadId".to_string(), download_id);
        }
        if current_file_id > 0 {
            file.insert("movieFileId".to_string(), Value::from(current_file_id));
        }

        let body = serde_json::json!({
            "name": "ManualImport",
            "files": [Value::Object(file)],
            "importMode": "move",
        });
        let endpoint = format!("{}/api/v3/command", self.base_url);
        self.post_json(&endpoint, &body)?;
        Ok(())
    }

    fn grab_release(&self, release: &Value) -> Result<()> {
        let endpoint = format!("{}/api/v3/release", self.base_url);
        self.post_json(&endpoint, release)
            .with_context(|| format!("grabbing selected {} release", self.kind.label()))?;
        Ok(())
    }

    fn mark_history_failed(&self, history_id: i64) -> Result<()> {
        if self.failed_history_ids.borrow().contains(&history_id) {
            info!(
                "{} history record {} was already marked failed in this run.",
                self.kind.label(),
                history_id
            );
            return Ok(());
        }
        let endpoint = format!("{}/api/v3/history/failed/{}", self.base_url, history_id);
        self.post_json(&endpoint, &Value::Null)
            .with_context(|| format!("marking {} history item failed", self.kind.label()))?;
        self.failed_history_ids.borrow_mut().insert(history_id);
        Ok(())
    }

    fn apply_audit_redownload_outcome(
        &self,
        target: Target,
        history: HistoryToFail,
        requirements: &LanguageRequirements,
        options: RedownloadOptions,
        no_candidate_cooldown_days: u32,
        summary: &mut AuditSummary,
    ) {
        self.apply_audit_redownload_outcome_with_preference(
            target,
            history,
            requirements,
            options,
            no_candidate_cooldown_days,
            false,
            summary,
        );
    }

    #[allow(clippy::too_many_arguments)]
    fn apply_audit_redownload_outcome_with_preference(
        &self,
        target: Target,
        history: HistoryToFail,
        requirements: &LanguageRequirements,
        options: RedownloadOptions,
        no_candidate_cooldown_days: u32,
        prefer_non_torrent: bool,
        summary: &mut AuditSummary,
    ) {
        let label = self.kind.label();
        let target_id = target.id();
        match self.redownload_for_target_with_preference(
            target,
            history,
            requirements,
            options,
            prefer_non_torrent,
        ) {
            Ok(RedownloadOutcome::Grabbed { title }) => {
                summary.grabbed += 1;
                info!(
                    "{} language audit grabbed replacement for {} {}: {}",
                    label,
                    target.noun(),
                    target_id,
                    title
                );
            }
            Ok(RedownloadOutcome::DryRun { summary: details }) => {
                summary.dry_run += 1;
                info!(
                    "{} language audit dry-run for {} {}: {}",
                    label,
                    target.noun(),
                    target_id,
                    details
                );
            }
            Ok(RedownloadOutcome::NoVerifiedRelease { reason }) => {
                summary.no_candidate += 1;
                if no_candidate_cooldown_days > 0 {
                    if let Err(err) = cache::record_no_candidate(
                        self.kind,
                        target.noun(),
                        target_id,
                        requirements,
                        &reason,
                    ) {
                        warn!(
                            "{} language audit failed to update no-candidate cooldown cache for {} {}: {}",
                            label,
                            target.noun(),
                            target_id,
                            err
                        );
                    }
                }
                info!(
                    "{} language audit found no replacement for {} {}: {}",
                    label,
                    target.noun(),
                    target_id,
                    reason
                );
            }
            Err(err) => {
                summary.errors += 1;
                warn!(
                    "{} language audit replacement check failed for {} {}: {}",
                    label,
                    target.noun(),
                    target_id,
                    err
                );
            }
        }
    }

    fn find_current_history_id(&self, kind: IntegrationKind) -> Result<Option<i64>> {
        if let Some(id) = explicit_history_id(kind) {
            return Ok(Some(id));
        }
        let Some(download_id) = download_id(kind) else {
            warn!(
                "{} download id env var not available; cannot resolve history record for blocklisting.",
                kind.label()
            );
            return Ok(None);
        };
        let endpoint = format!(
            "{}/api/v3/history?page=1&pageSize=10&sortKey=date&sortDirection=descending&downloadId={}",
            self.base_url,
            url_encode(&download_id)
        );
        let response = self
            .get(&endpoint)
            .with_context(|| format!("looking up {} history by download id", self.kind.label()))?;
        let records = response
            .get("records")
            .and_then(Value::as_array)
            .cloned()
            .unwrap_or_default();
        // Prefer the grab: only it carries what Arr needs to blocklist.
        Ok(
            grabbed_history_id_for_download(&records, &download_id).or_else(|| {
                records
                    .iter()
                    .filter_map(|record| record.get("id").and_then(Value::as_i64))
                    .next()
            }),
        )
    }

    fn get(&self, endpoint: &str) -> Result<Value> {
        let response = self
            .agent
            .get(endpoint)
            .set("X-Api-Key", &self.api_key)
            .call()
            .with_context(|| format!("GET {}", endpoint))?;
        read_json_response(response)
    }

    fn post_json(&self, endpoint: &str, body: &Value) -> Result<Value> {
        let request = self
            .agent
            .post(endpoint)
            .set("X-Api-Key", &self.api_key)
            .set("Content-Type", "application/json");
        let response = if body.is_null() {
            request.call()
        } else {
            request.send_string(&body.to_string())
        }
        .with_context(|| format!("POST {}", endpoint))?;
        read_json_response(response)
    }

    fn delete(&self, endpoint: &str) -> Result<Value> {
        let response = match self
            .agent
            .delete(endpoint)
            .set("X-Api-Key", &self.api_key)
            .call()
        {
            Ok(response) => response,
            Err(UreqError::Status(404, _)) => {
                // Queue cleanup is idempotent: another worker, Sonarr, or the
                // download client may remove the item after it was listed.
                warn!(
                    "Servarr queue item was already gone while deleting {}",
                    endpoint
                );
                return Ok(Value::Null);
            }
            Err(error) => return Err(error).with_context(|| format!("DELETE {}", endpoint)),
        };
        read_json_response(response)
    }
}

fn read_json_response(response: ureq::Response) -> Result<Value> {
    if !(200..300).contains(&response.status()) {
        bail!("HTTP request failed with status {}", response.status());
    }
    let text = response.into_string()?;
    if text.trim().is_empty() {
        return Ok(Value::Null);
    }
    serde_json::from_str(&text).context("parsing JSON response")
}

fn radarr_manual_import_item_has_unknown_movie_rejection(item: &Value) -> bool {
    item.get("rejections")
        .and_then(Value::as_array)
        .map(|rejections| {
            rejections.iter().any(|rejection| {
                rejection
                    .get("reason")
                    .and_then(Value::as_str)
                    .map(|reason| reason.eq_ignore_ascii_case("Unknown Movie"))
                    .unwrap_or(false)
            })
        })
        .unwrap_or(false)
}

fn radarr_create_parseable_import_copy(
    item: &Value,
    queue_item: &Value,
) -> Result<Option<PathBuf>> {
    let Some(source) = item.get("path").and_then(Value::as_str).map(PathBuf::from) else {
        return Ok(None);
    };
    if !source.exists() || !source.is_file() {
        return Ok(None);
    }
    let movie = queue_item.get("movie").unwrap_or(&Value::Null);
    let title = movie
        .get("title")
        .and_then(Value::as_str)
        .unwrap_or("Movie");
    let year = movie
        .get("year")
        .and_then(Value::as_i64)
        .map(|x| x.to_string())
        .unwrap_or_else(|| "0000".to_string());
    let ext = source.extension().and_then(|x| x.to_str()).unwrap_or("mkv");
    let filename = format!(
        "{} ({}) [DPN manual import].{}",
        sanitize_filename_component(title),
        year,
        sanitize_filename_component(ext)
    );
    let target_dir = source
        .parent()
        .and_then(Path::parent)
        .map(|root| root.join("downloaded"))
        .filter(|path| path.is_dir())
        .or_else(|| source.parent().map(Path::to_path_buf));
    let Some(target_dir) = target_dir else {
        return Ok(None);
    };
    let target = target_dir.join(filename);
    if target == source {
        return Ok(None);
    }
    if target.exists() {
        return Ok(Some(target));
    }
    if let Err(err) = std::fs::hard_link(&source, &target) {
        warn!(
            "Could not hardlink Radarr manual import fallback '{}' -> '{}': {}; copying instead.",
            source.display(),
            target.display(),
            err
        );
        std::fs::copy(&source, &target).with_context(|| {
            format!(
                "copying Radarr manual import fallback '{}' to '{}'",
                source.display(),
                target.display()
            )
        })?;
    }
    Ok(Some(target))
}

fn sanitize_filename_component(input: &str) -> String {
    let mut out = String::with_capacity(input.len());
    for ch in input.chars() {
        if matches!(ch, '/' | '\\' | ':' | '*' | '?' | '"' | '<' | '>' | '|') || ch.is_control() {
            out.push('-');
        } else {
            out.push(ch);
        }
    }
    let trimmed = out.trim().trim_matches('.').trim();
    if trimmed.is_empty() {
        "unknown".to_string()
    } else {
        trimmed.to_string()
    }
}

fn history_episode_id(record: &Value) -> Option<i64> {
    record
        .get("episode")
        .and_then(|episode| episode.get("id"))
        .and_then(Value::as_i64)
        .or_else(|| record.get("episodeId").and_then(Value::as_i64))
}

fn sonarr_queue_item_episode_ids(queue_item: &Value) -> BTreeSet<i64> {
    let mut ids = BTreeSet::new();
    if let Some(id) = queue_item.get("episodeId").and_then(Value::as_i64) {
        ids.insert(id);
    }
    if let Some(id) = queue_item
        .get("episode")
        .and_then(|episode| episode.get("id"))
        .and_then(Value::as_i64)
    {
        ids.insert(id);
    }
    if let Some(episodes) = queue_item.get("episodes").and_then(Value::as_array) {
        for episode in episodes {
            if let Some(id) = episode.get("id").and_then(Value::as_i64) {
                ids.insert(id);
            }
        }
    }
    if let Some(episode_ids) = queue_item.get("episodeIds").and_then(Value::as_array) {
        for id in episode_ids {
            if let Some(id) = id.as_i64() {
                ids.insert(id);
            }
        }
    }
    ids
}

/// Queue items that cover only `target`, were added at or after `grab`, and
/// aren't the grab's own download, as (queue id, title).
fn superseded_queue_items(
    records: &[Value],
    target: Target,
    grab: &PendingGrab,
) -> Vec<(i64, String)> {
    records
        .iter()
        .filter(|item| match target {
            Target::SonarrEpisode { episode_id } => {
                sonarr_queue_item_episode_ids(item) == BTreeSet::from([episode_id])
            }
            Target::RadarrMovie { movie_id } => radarr_queue_item_movie_id(item) == Some(movie_id),
        })
        .filter(|item| {
            item.get("added")
                .and_then(Value::as_str)
                .and_then(iso_unix_secs)
                .is_some_and(|added| added >= grab.grabbed_at_unix)
        })
        .filter(|item| {
            match (
                item.get("downloadId").and_then(Value::as_str),
                grab.download_id.as_deref(),
            ) {
                (Some(queued), Some(grabbed)) => !queued.eq_ignore_ascii_case(grabbed),
                _ => true,
            }
        })
        .filter_map(|item| {
            let id = item.get("id").and_then(Value::as_i64)?;
            let title = item.get("title").and_then(Value::as_str).unwrap_or("");
            Some((id, title.to_string()))
        })
        .collect()
}

fn sonarr_active_queue_episode_ids(records: &[Value]) -> BTreeSet<i64> {
    records
        .iter()
        .flat_map(sonarr_queue_item_episode_ids)
        .collect()
}

fn sonarr_bad_queue_reason(queue_item: &Value, stale_queue_days: u32) -> Option<&'static str> {
    let status = queue_item
        .get("status")
        .and_then(Value::as_str)
        .unwrap_or_default();
    let tracked_status = queue_item
        .get("trackedDownloadStatus")
        .and_then(Value::as_str)
        .unwrap_or_default();
    if status == "queued"
        && queue_item
            .get("trackedDownloadState")
            .and_then(Value::as_str)
            == Some("downloading")
        && tracked_status == "ok"
        && queue_item.get("protocol").and_then(Value::as_str) == Some("torrent")
        && queue_item.get("size").and_then(Value::as_i64).unwrap_or(0) == 0
        && queue_item
            .get("sizeleft")
            .and_then(Value::as_i64)
            .unwrap_or(0)
            == 0
        && queue_item_is_stale(queue_item, stale_queue_days)
    {
        return Some("stale zero-size torrent queue item");
    }
    if status != "completed" || tracked_status != "warning" {
        return None;
    }
    let haystack = queue_status_message_text(queue_item);
    if haystack.contains("invalid season or episode") {
        return Some("invalid season or episode");
    }
    if haystack.contains("one or more episodes expected")
        || haystack.contains("was not found in the grabbed release")
        || haystack.contains("episode wasn't requested")
        || haystack.contains("wrong episode")
        || haystack.contains("wrong season")
        || haystack.contains("full season pack")
    {
        return Some("episode mismatch or multi-episode pack");
    }
    None
}

fn sonarr_bad_queue_sort_key(queue_item: &Value, reason: &str) -> (u8, i64, i64) {
    let reason_priority = match reason {
        "invalid season or episode" | "episode mismatch or multi-episode pack" => 0,
        "stale zero-size torrent queue item" => 10,
        _ => 20,
    };
    let added_day = queue_item
        .get("added")
        .and_then(Value::as_str)
        .and_then(iso_day_number)
        .unwrap_or(i64::MAX);
    let queue_id = queue_item.get("id").and_then(Value::as_i64).unwrap_or(0);
    (reason_priority, added_day, queue_id)
}

fn log_sonarr_queue_health(label: &str, records: &[Value], stale_queue_days: u32) {
    let health = sonarr_queue_health_summary(records, stale_queue_days);
    info!(
        "Sonarr queue health ({}): total={}, completed_import_pending={}, completed_import_blocked={}, completed_warning={}, stale_zero_size_torrents={}, queued_zero_size_torrents={}, queued_nonzero_torrents={}, downloading_zero_size_torrents={}, downloading_nonzero_torrents={}, invalid_or_mismatch_warnings={}",
        label,
        health.total,
        health.completed_import_pending,
        health.completed_import_blocked,
        health.completed_warning,
        health.stale_zero_size_torrents,
        health.queued_zero_size_torrents,
        health.queued_nonzero_torrents,
        health.downloading_zero_size_torrents,
        health.downloading_nonzero_torrents,
        health.invalid_or_mismatch_warnings
    );
}

fn sonarr_queue_health_summary(records: &[Value], stale_queue_days: u32) -> QueueHealthSummary {
    let mut summary = QueueHealthSummary {
        total: records.len(),
        ..QueueHealthSummary::default()
    };
    for queue_item in records {
        let status = queue_item
            .get("status")
            .and_then(Value::as_str)
            .unwrap_or_default();
        let state = queue_item
            .get("trackedDownloadState")
            .and_then(Value::as_str)
            .unwrap_or_default();
        let tracked_status = queue_item
            .get("trackedDownloadStatus")
            .and_then(Value::as_str)
            .unwrap_or_default();
        if status == "completed" && state == "importPending" {
            summary.completed_import_pending += 1;
        }
        if status == "completed" && state == "importBlocked" {
            summary.completed_import_blocked += 1;
        }
        if status == "completed" && tracked_status == "warning" {
            summary.completed_warning += 1;
        }
        if matches!(
            sonarr_bad_queue_reason(queue_item, stale_queue_days),
            Some("invalid season or episode" | "episode mismatch or multi-episode pack")
        ) {
            summary.invalid_or_mismatch_warnings += 1;
        }
        if queue_item.get("protocol").and_then(Value::as_str) == Some("torrent") {
            let zero_size = queue_item_zero_size(queue_item);
            match (status, state, zero_size) {
                ("queued", "downloading", true) => summary.queued_zero_size_torrents += 1,
                ("queued", "downloading", false) => summary.queued_nonzero_torrents += 1,
                ("downloading", "downloading", true) => summary.downloading_zero_size_torrents += 1,
                ("downloading", "downloading", false) => summary.downloading_nonzero_torrents += 1,
                _ => {}
            }
            if zero_size && queue_item_is_stale(queue_item, stale_queue_days) {
                summary.stale_zero_size_torrents += 1;
            }
        }
    }
    summary
}

fn queue_item_zero_size(queue_item: &Value) -> bool {
    queue_item.get("size").and_then(Value::as_i64).unwrap_or(0) == 0
        && queue_item
            .get("sizeleft")
            .and_then(Value::as_i64)
            .unwrap_or(0)
            == 0
}

fn queue_item_is_stale(queue_item: &Value, stale_queue_days: u32) -> bool {
    if stale_queue_days == 0 {
        return false;
    }
    let Some(added_day) = queue_item
        .get("added")
        .and_then(Value::as_str)
        .and_then(iso_day_number)
    else {
        return false;
    };
    current_day_number().saturating_sub(added_day) >= stale_queue_days as i64
}

fn queue_status_message_text(queue_item: &Value) -> String {
    let mut parts = Vec::new();
    if let Some(message) = queue_item.get("errorMessage").and_then(Value::as_str) {
        parts.push(message.to_ascii_lowercase());
    }
    if let Some(messages) = queue_item.get("statusMessages").and_then(Value::as_array) {
        for item in messages {
            if let Some(title) = item.get("title").and_then(Value::as_str) {
                parts.push(title.to_ascii_lowercase());
            }
            if let Some(nested) = item.get("messages").and_then(Value::as_array) {
                for message in nested {
                    if let Some(message) = message.as_str() {
                        parts.push(message.to_ascii_lowercase());
                    }
                }
            }
        }
    }
    parts.join("\n")
}

fn radarr_queue_item_movie_id(queue_item: &Value) -> Option<i64> {
    queue_item
        .get("movieId")
        .and_then(Value::as_i64)
        .or_else(|| {
            queue_item
                .get("movie")
                .and_then(|movie| movie.get("id"))
                .and_then(Value::as_i64)
        })
}

fn radarr_active_queue_movie_ids(records: &[Value]) -> BTreeSet<i64> {
    records
        .iter()
        .filter_map(radarr_queue_item_movie_id)
        .collect()
}

/// Whether a pending download fixes the missing languages. The downloaded
/// file's own audio and subtitle tracks decide when DPN can read it (the
/// manual-import item's path, else the queue item's output path); release
/// titles and Arr's parsed languages often understate what a release carries.
/// When the file cannot be read, the title and custom-format evidence decide.
fn pending_import_satisfies(
    kind: IntegrationKind,
    item: &Value,
    queue_item: &Value,
    requirements: &LanguageRequirements,
    policy: ServarrLanguageCandidatePolicy,
) -> bool {
    let title = queue_item
        .get("title")
        .and_then(Value::as_str)
        .unwrap_or("<pending import>");
    let paths = [item.get("path"), queue_item.get("outputPath")]
        .into_iter()
        .flatten()
        .filter_map(Value::as_str)
        .filter(|path| !path.is_empty());
    for path in paths {
        let report = match probe_download_languages(Path::new(path), requirements) {
            Ok(report) => report,
            Err(err) => {
                debug!(
                    "{} language audit could not read pending download '{}': {:#}",
                    kind.label(),
                    path,
                    err
                );
                continue;
            }
        };
        let found = format!(
            "audio [{}], subtitles [{}]",
            report.present_audio.join(", "),
            report.present_subtitles.join(", ")
        );
        if report.satisfied() {
            info!(
                "{} language audit: pending download '{}' has the required languages ({}) in '{}'.",
                kind.label(),
                title,
                found,
                path
            );
        } else {
            info!(
                "{} language audit will not force-import '{}': its file '{}' lacks {} ({}).",
                kind.label(),
                title,
                path,
                report.describe_missing(),
                found
            );
        }
        return report.satisfied();
    }
    manual_import_item_satisfies(item, queue_item, requirements, policy)
}

/// Reads the stream languages of a downloaded file with the same probe the
/// per-import language check uses.
fn probe_download_languages(
    path: &Path,
    requirements: &LanguageRequirements,
) -> Result<LanguageCheckReport> {
    #[cfg(test)]
    if let Some(report) = tests::stubbed_probe(path, requirements) {
        return Ok(report);
    }
    check_file(path, requirements)
}

fn manual_import_item_satisfies(
    item: &Value,
    queue_item: &Value,
    requirements: &LanguageRequirements,
    policy: ServarrLanguageCandidatePolicy,
) -> bool {
    let title = queue_item
        .get("title")
        .and_then(Value::as_str)
        .unwrap_or_default();
    let mut candidate = item.clone();
    if let Value::Object(ref mut map) = candidate {
        map.insert("title".to_string(), Value::from(title));
    }
    release_satisfies_languages(&candidate, requirements, policy)
}

fn title_words(title: &str) -> Vec<String> {
    title
        .split(|c: char| !c.is_alphanumeric())
        .filter(|word| !word.is_empty())
        .map(str::to_lowercase)
        .collect()
}

fn series_title_candidates(series: &Value) -> Vec<Vec<String>> {
    let mut titles = Vec::new();
    for key in ["title", "originalTitle"] {
        if let Some(title) = series.get(key).and_then(Value::as_str) {
            titles.push(title_words(title));
        }
    }
    if let Some(alternates) = series.get("alternateTitles").and_then(Value::as_array) {
        for alternate in alternates {
            if let Some(title) = alternate.get("title").and_then(Value::as_str) {
                titles.push(title_words(title));
            }
        }
    }
    titles.retain(|words| !words.is_empty());
    titles
}

/// A parsed series title matches when it starts with one of the series'
/// titles (release names often carry trailing words such as "EP" or "Dual
/// Audio"), or when it is a shortened form of one of them of at least two words.
fn parsed_series_title_matches(parsed: &str, titles: &[Vec<String>]) -> bool {
    let parsed = title_words(parsed);
    if parsed.is_empty() {
        return false;
    }
    titles
        .iter()
        .any(|title| parsed.starts_with(title) || (parsed.len() >= 2 && title.starts_with(&parsed)))
}

fn sonarr_manual_import_item_matches_episode(item: &Value, episode_id: i64) -> bool {
    if let Some(episodes) = item.get("episodes").and_then(Value::as_array) {
        return episodes.len() == 1
            && episodes[0].get("id").and_then(Value::as_i64) == Some(episode_id);
    }
    if let Some(episode_ids) = item.get("episodeIds").and_then(Value::as_array) {
        return episode_ids.len() == 1 && episode_ids[0].as_i64() == Some(episode_id);
    }
    item.get("episodeId").and_then(Value::as_i64) == Some(episode_id)
}

fn language_report_from_episode_file(
    episode_file: &Value,
    requirements: &LanguageRequirements,
) -> LanguageCheckReport {
    let media = episode_file.get("mediaInfo").unwrap_or(&Value::Null);
    let audio = media
        .get("audioLanguages")
        .and_then(Value::as_str)
        .map(parse_language_tokens)
        .unwrap_or_else(|| {
            let mut out = BTreeSet::new();
            collect_language_values(episode_file.get("languages"), &mut out);
            out.into_iter().collect()
        });
    let subtitles = media
        .get("subtitles")
        .and_then(Value::as_str)
        .map(parse_language_tokens)
        .unwrap_or_default();
    report_from_present(audio, subtitles, requirements)
}

fn language_report_from_media_file(
    media_file: &Value,
    requirements: &LanguageRequirements,
) -> LanguageCheckReport {
    let sonarr_report = language_report_from_episode_file(media_file, requirements);
    let Some(path) = media_file.get("path").and_then(Value::as_str) else {
        return sonarr_report;
    };
    let path = Path::new(path);
    if !path.exists() {
        return sonarr_report;
    }
    match super::language::check_file(path, requirements) {
        Ok(report) => report,
        Err(err) => {
            warn!(
                "Could not inspect media file '{}' for actual stream languages; falling back to Arr metadata: {}",
                path.display(),
                err
            );
            sonarr_report
        }
    }
}

fn maybe_retag_audit_file(
    kind: IntegrationKind,
    media_file: &Value,
    requirements: &LanguageRequirements,
    untagged_retag: &UntaggedRetagOptions,
    current_report: LanguageCheckReport,
) -> LanguageCheckReport {
    let Some(path) = media_file
        .get("path")
        .and_then(Value::as_str)
        .map(PathBuf::from)
    else {
        return current_report;
    };
    if !path.exists() {
        return current_report;
    }
    match super::language::retag_unknown_streams(&path, requirements, untagged_retag) {
        Ok(retag) if retag.changed() => {
            info!(
                "{} {}retagged unknown stream language metadata for '{}': audio={}, subtitles={}",
                kind.label(),
                if retag.dry_run { "would have " } else { "" },
                path.display(),
                retag.audio_streams,
                retag.subtitle_streams
            );
            if retag.dry_run {
                current_report
            } else {
                super::language::check_file(&path, requirements).unwrap_or(current_report)
            }
        }
        Ok(_) => current_report,
        Err(err) => {
            warn!(
                "{} inventory language audit failed to retag unknown stream metadata for '{}': {}",
                kind.label(),
                path.display(),
                err
            );
            current_report
        }
    }
}

fn record_language_audit_assessment(
    kind: IntegrationKind,
    fallback_prefix: &str,
    media_file: &Value,
    requirements: &LanguageRequirements,
    report: &LanguageCheckReport,
) {
    let path = media_file
        .get("path")
        .and_then(Value::as_str)
        .map(PathBuf::from)
        .unwrap_or_else(|| {
            let id = media_file
                .get("id")
                .and_then(Value::as_i64)
                .map(|id| id.to_string())
                .unwrap_or_else(|| "unknown".to_string());
            PathBuf::from(format!("{fallback_prefix}:{id}"))
        });
    if let Err(err) = cache::record_assessment(kind, &path, requirements, report) {
        warn!(
            "{} language audit failed to update DPN cache for '{}': {}",
            kind.label(),
            path.display(),
            err
        );
    }
}

fn log_audit_summary(label: &str, summary: &AuditSummary) {
    info!(
        "{} language audit complete: checked={}, missing={}, searched={}, dry_run={}, grabbed={}, no_candidate={}, skipped_no_candidate_cooldown={}, rejected_imports={}, errors={}",
        label,
        summary.checked,
        summary.missing,
        summary.searched,
        summary.dry_run,
        summary.grabbed,
        summary.no_candidate,
        summary.skipped_no_candidate_cooldown,
        summary.rejected_imports,
        summary.errors
    );
}

fn current_day_number() -> i64 {
    let unix_days = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs() as i64
        / 86_400;
    unix_days + days_from_civil(1970, 1, 1)
}

fn current_unix_secs() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs()
}

/// Seconds since the Unix epoch of an Arr UTC timestamp such as
/// `2026-11-07T06:12:34Z` or `2026-11-07T06:12:34.1234567Z`.
fn iso_unix_secs(value: &str) -> Option<u64> {
    let day = iso_day_number(value)? - days_from_civil(1970, 1, 1);
    let time = value.get(11..19)?;
    let mut parts = time.split(':').map(|part| part.parse::<i64>().ok());
    let (hours, minutes, seconds) = (parts.next()??, parts.next()??, parts.next()??);
    u64::try_from(day * 86_400 + hours * 3_600 + minutes * 60 + seconds).ok()
}

fn iso_day_number(value: &str) -> Option<i64> {
    let date = value.get(0..10)?;
    let mut parts = date.split('-');
    let year = parts.next()?.parse().ok()?;
    let month = parts.next()?.parse().ok()?;
    let day = parts.next()?.parse().ok()?;
    Some(days_from_civil(year, month, day))
}

fn days_from_civil(year: i64, month: i64, day: i64) -> i64 {
    let y = year - if month <= 2 { 1 } else { 0 };
    let era = if y >= 0 { y } else { y - 399 } / 400;
    let yoe = y - era * 400;
    let mp = month + if month > 2 { -3 } else { 9 };
    let doy = (153 * mp + 2) / 5 + day - 1;
    let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    era * 146_097 + doe
}

#[derive(Debug, Clone, Copy)]
enum Target {
    SonarrEpisode { episode_id: i64 },
    RadarrMovie { movie_id: i64 },
}

impl Target {
    fn id(self) -> i64 {
        match self {
            Target::SonarrEpisode { episode_id } => episode_id,
            Target::RadarrMovie { movie_id } => movie_id,
        }
    }

    fn noun(self) -> &'static str {
        match self {
            Target::SonarrEpisode { .. } => "episode",
            Target::RadarrMovie { .. } => "movie",
        }
    }

    fn for_pending_grab(kind: IntegrationKind, grab: &PendingGrab) -> Option<Self> {
        match (kind, grab.target_noun.as_str()) {
            (IntegrationKind::Sonarr, "episode") => Some(Target::SonarrEpisode {
                episode_id: grab.target_id,
            }),
            (IntegrationKind::Radarr, "movie") => Some(Target::RadarrMovie {
                movie_id: grab.target_id,
            }),
            _ => None,
        }
    }

    fn from_env(kind: IntegrationKind) -> Result<Self> {
        match kind {
            IntegrationKind::Sonarr => env_int_list(&[
                "sonarr_episodefile_episodeids",
                "sonarr_episodefile_episode_ids",
                "sonarr_episode_ids",
                "sonarr_episode_id",
            ])
            .into_iter()
            .next()
            .map(|episode_id| Target::SonarrEpisode { episode_id })
            .ok_or_else(|| {
                anyhow!(
                    "Sonarr language mismatch detected, but no episode id env var was available for manual release search"
                )
            }),
            IntegrationKind::Radarr => env_int_list(&["radarr_movie_id", "radarr_moviefile_movie_id"])
                .into_iter()
                .next()
                .map(|movie_id| Target::RadarrMovie { movie_id })
                .ok_or_else(|| {
                    anyhow!(
                        "Radarr language mismatch detected, but no movie id env var was available for manual release search"
                    )
                }),
        }
    }
}

/// Releases that may replace the current file for `target`, best first:
/// non-torrent releases first when `prefer_non_torrent` is set, then by
/// custom-format score plus quality weight. Among equal keys the release Arr
/// listed last comes first.
fn verified_release_candidates<'a>(
    releases: &'a [Value],
    target: Target,
    requirements: &LanguageRequirements,
    policy: ServarrLanguageCandidatePolicy,
    prefer_non_torrent: bool,
) -> Vec<&'a Value> {
    let mut candidates = releases
        .iter()
        .filter(|release| release_matches_target(release, target))
        .filter(|release| release_can_be_language_upgrade_candidate(release))
        .filter(|release| release_satisfies_languages(release, requirements, policy))
        .collect::<Vec<_>>();
    // Reverse before the stable sort so ties keep the release listed last
    // first, as `Iterator::max_by_key` picked it before candidates were ranked.
    candidates.reverse();
    candidates.sort_by_key(|release| {
        std::cmp::Reverse((
            prefer_non_torrent && !release_is_torrent(release),
            release_score(release),
        ))
    });
    candidates
}

#[cfg(test)]
fn select_verified_release_for_target<'a>(
    releases: &'a [Value],
    target: Target,
    requirements: &LanguageRequirements,
    policy: ServarrLanguageCandidatePolicy,
    prefer_non_torrent: bool,
) -> Option<&'a Value> {
    verified_release_candidates(releases, target, requirements, policy, prefer_non_torrent)
        .into_iter()
        .next()
}

/// Ranked replacement candidates that are not on the target's Arr blocklist.
/// The blocklist is loaded lazily, when the first candidate is considered.
struct ReplacementCandidates<'a> {
    client: &'a ApiClient,
    ranked: std::vec::IntoIter<&'a Value>,
    target: Target,
    history: HistoryToFail,
    blocklisted_titles: Option<BTreeSet<String>>,
    /// Core titles of the release behind the current file. The old release
    /// is only blocklisted after the replacement is grabbed, so the blocklist
    /// cannot keep the same release on another indexer from being chosen.
    current_titles: Option<BTreeSet<String>>,
    skipped_blocklisted: usize,
    skipped_current: usize,
}

impl<'a> ReplacementCandidates<'a> {
    fn new(
        client: &'a ApiClient,
        ranked: Vec<&'a Value>,
        target: Target,
        history: HistoryToFail,
    ) -> Self {
        Self {
            client,
            ranked: ranked.into_iter(),
            target,
            history,
            blocklisted_titles: None,
            current_titles: None,
            skipped_blocklisted: 0,
            skipped_current: 0,
        }
    }

    fn skipped_summary(&self) -> String {
        let mut parts = Vec::new();
        if self.skipped_current > 0 {
            parts.push(format!(
                "{} same release as the current file",
                self.skipped_current
            ));
        }
        if self.skipped_blocklisted > 0 {
            parts.push(format!("{} already blocklisted", self.skipped_blocklisted));
        }
        if parts.is_empty() {
            String::new()
        } else {
            format!(" (skipped {})", parts.join(", "))
        }
    }
}

impl<'a> Iterator for ReplacementCandidates<'a> {
    type Item = &'a Value;

    fn next(&mut self) -> Option<&'a Value> {
        let label = self.client.kind.label();
        for release in self.ranked.by_ref() {
            let title = release_title(release).unwrap_or_default();
            let core = core_release_title(&title);
            let (client, target, history) = (self.client, self.target, self.history);
            let current = self
                .current_titles
                .get_or_insert_with(|| client.current_release_titles(target, history));
            if current.contains(&core) {
                info!(
                    "{} language audit skipped candidate '{}' for {} {}: same release as the current file.",
                    label,
                    title,
                    target.noun(),
                    target.id()
                );
                self.skipped_current += 1;
                continue;
            }
            let blocklisted = self
                .blocklisted_titles
                .get_or_insert_with(|| client.blocklisted_release_titles(target, release));
            if blocklisted.contains(&core) {
                info!(
                    "{} language audit skipped candidate '{}' for {} {}: it is already blocklisted.",
                    label,
                    title,
                    target.noun(),
                    target.id()
                );
                self.skipped_blocklisted += 1;
                continue;
            }
            return Some(release);
        }
        None
    }
}

/// Lower-cased alphanumeric words of a release title, so `Show.S01E01-GRP`
/// and `Show S01E01 GRP` compare equal.
fn normalize_release_title(title: &str) -> String {
    title
        .to_lowercase()
        .split(|c: char| !c.is_alphanumeric())
        .filter(|word| !word.is_empty())
        .collect::<Vec<_>>()
        .join(" ")
}

/// Normalised release title without trailing `(...)` and `[...]` groups.
/// Indexers decorate the same release differently, e.g.
/// `Show S01E01-GRP (Alt Title, Multi-Audio, Multi-Subs) [h264]` on one and
/// `Show.S01E01-GRP` on another; both have the core title `show s01e01 grp`.
fn core_release_title(title: &str) -> String {
    let mut core = title.trim_end();
    loop {
        let open = match core.chars().last() {
            Some(')') => '(',
            Some(']') => '[',
            _ => break,
        };
        match core[..core.len() - 1].rfind(open) {
            Some(start) if !core[..start].trim().is_empty() => core = core[..start].trim_end(),
            _ => break,
        }
    }
    normalize_release_title(core)
}

fn paged_records(response: &Value) -> Vec<Value> {
    response
        .get("records")
        .and_then(Value::as_array)
        .cloned()
        .unwrap_or_default()
}

fn history_event_type(record: &Value) -> Option<&str> {
    record.get("eventType").and_then(Value::as_str)
}

fn grabbed_history_id_for_download(records: &[Value], download_id: &str) -> Option<i64> {
    records
        .iter()
        .filter(|record| history_event_type(record) == Some("grabbed"))
        .filter(|record| {
            record
                .get("downloadId")
                .and_then(Value::as_str)
                .is_some_and(|id| id.eq_ignore_ascii_case(download_id))
        })
        .find_map(|record| record.get("id").and_then(Value::as_i64))
}

/// Sonarr blocklist entries list the series and the episodes of the release.
/// Older Sonarr versions ignore the `seriesIds` filter, so check both here.
fn sonarr_blocklist_record_covers_episode(record: &Value, series_id: i64, episode_id: i64) -> bool {
    let series_matches = record
        .get("seriesId")
        .and_then(Value::as_i64)
        .is_none_or(|id| id == series_id);
    let episode_matches = record
        .get("episodeIds")
        .and_then(Value::as_array)
        .is_none_or(|ids| ids.iter().any(|id| id.as_i64() == Some(episode_id)));
    series_matches && episode_matches
}

fn release_is_torrent(release: &Value) -> bool {
    release
        .get("protocol")
        .and_then(Value::as_str)
        .map(|protocol| protocol.eq_ignore_ascii_case("torrent"))
        .or_else(|| {
            release
                .get("protocol")
                .and_then(Value::as_i64)
                .map(|id| id == 2)
        })
        .unwrap_or(false)
}

fn release_matches_target(release: &Value, target: Target) -> bool {
    match target {
        Target::RadarrMovie { .. } => true,
        Target::SonarrEpisode { episode_id } => sonarr_release_matches_episode(release, episode_id),
    }
}

fn sonarr_release_matches_episode(release: &Value, episode_id: i64) -> bool {
    if release_type_is_multi_episode_or_pack(release) {
        return false;
    }
    if let Some(mapped) = release.get("mappedEpisodeInfo").and_then(Value::as_array) {
        if !mapped.is_empty() {
            return mapped.len() == 1
                && mapped[0].get("id").and_then(Value::as_i64) == Some(episode_id);
        }
    }
    if let Some(ids) = release.get("episodeIds").and_then(Value::as_array) {
        return ids.len() == 1 && ids[0].as_i64() == Some(episode_id);
    }
    if let Some(id) = release.get("episodeId").and_then(Value::as_i64) {
        return id == episode_id;
    }
    if release
        .get("episodeNumbers")
        .and_then(Value::as_array)
        .is_some_and(|numbers| numbers.len() > 1)
    {
        return false;
    }
    if release
        .get("absoluteEpisodeNumbers")
        .and_then(Value::as_array)
        .is_some_and(|numbers| numbers.len() > 1)
    {
        return false;
    }
    !release_title_looks_like_episode_range(release)
}

fn release_type_is_multi_episode_or_pack(release: &Value) -> bool {
    release
        .get("releaseType")
        .and_then(Value::as_str)
        .map(|value| {
            let value = value.to_ascii_lowercase();
            value.contains("pack") || value.contains("multi") || value.contains("season")
        })
        .unwrap_or(false)
}

fn release_title_looks_like_episode_range(release: &Value) -> bool {
    let Some(title) = release_title(release) else {
        return false;
    };
    title_has_numeric_episode_range(&title)
}

fn title_has_numeric_episode_range(title: &str) -> bool {
    let bytes = title.as_bytes();
    for idx in 0..bytes.len() {
        if bytes[idx] != b'-' {
            continue;
        }
        let left = count_ascii_digits_before(bytes, idx);
        let right = count_ascii_digits_after(bytes, idx + 1);
        if (1..=3).contains(&left) && (1..=3).contains(&right) {
            return true;
        }
    }
    false
}

fn count_ascii_digits_before(bytes: &[u8], mut idx: usize) -> usize {
    let mut count = 0;
    while idx > 0 {
        idx -= 1;
        if !bytes[idx].is_ascii_digit() {
            break;
        }
        count += 1;
    }
    count
}

fn count_ascii_digits_after(bytes: &[u8], mut idx: usize) -> usize {
    let mut count = 0;
    while idx < bytes.len() && bytes[idx].is_ascii_digit() {
        count += 1;
        idx += 1;
    }
    count
}

fn release_can_be_language_upgrade_candidate(release: &Value) -> bool {
    if release.get("downloadAllowed").and_then(Value::as_bool) == Some(false) {
        return false;
    }
    if release.get("rejected").and_then(Value::as_bool) != Some(true) {
        return true;
    }
    release_rejections_are_only_existing_file_cutoff(release)
}

fn release_rejections_are_only_existing_file_cutoff(release: &Value) -> bool {
    let Some(rejections) = release.get("rejections").and_then(Value::as_array) else {
        return false;
    };
    !rejections.is_empty()
        && rejections.iter().all(|reason| {
            let reason = reason.as_str().unwrap_or_default().to_ascii_lowercase();
            reason.contains("existing file")
                || reason.contains("meets cutoff")
                || reason.contains("quality profile does not allow upgrades")
                || reason.contains("equal or higher custom format score")
                || reason.contains("equal or higher preference")
        })
}

fn release_satisfies_languages(
    release: &Value,
    requirements: &LanguageRequirements,
    policy: ServarrLanguageCandidatePolicy,
) -> bool {
    let audio_ok = release_audio_satisfies(release, requirements, policy);
    let subtitles_ok = release_subtitles_satisfy(release, requirements, policy);
    audio_ok && subtitles_ok
}

fn release_audio_satisfies(
    release: &Value,
    requirements: &LanguageRequirements,
    policy: ServarrLanguageCandidatePolicy,
) -> bool {
    if requirements.audio.is_empty() {
        return true;
    }
    let langs = release_languages(release);
    if requirements.audio.iter().all(|lang| langs.contains(lang)) {
        let needs_audio_hint = policy != ServarrLanguageCandidatePolicy::Strict
            && requirements.audio.len() == 1
            && requirements.audio.iter().any(|lang| lang == "eng");
        return !needs_audio_hint
            || release_has_audio_hint_for_policy(release, &requirements.audio, policy);
    }
    match policy {
        ServarrLanguageCandidatePolicy::Strict => false,
        _ => release_has_audio_hint_for_policy(release, &requirements.audio, policy),
    }
}

fn release_has_audio_hint_for_policy(
    release: &Value,
    required_audio: &[String],
    policy: ServarrLanguageCandidatePolicy,
) -> bool {
    match policy {
        ServarrLanguageCandidatePolicy::Strict => true,
        ServarrLanguageCandidatePolicy::CustomFormat => {
            custom_formats_indicate_audio(release, required_audio)
        }
        ServarrLanguageCandidatePolicy::CustomFormatOrTitle => {
            custom_formats_indicate_audio(release, required_audio)
                || title_indicates_audio(release, required_audio, false)
        }
        ServarrLanguageCandidatePolicy::TitleGuess => {
            custom_formats_indicate_audio(release, required_audio)
                || title_indicates_audio(release, required_audio, true)
        }
    }
}

fn release_subtitles_satisfy(
    release: &Value,
    requirements: &LanguageRequirements,
    policy: ServarrLanguageCandidatePolicy,
) -> bool {
    if requirements.subtitles.is_empty() {
        return true;
    }
    let subtitle_langs = release_subtitle_languages(release);
    if !subtitle_langs.is_empty()
        && requirements
            .subtitles
            .iter()
            .all(|lang| subtitle_langs.contains(lang))
    {
        return true;
    }
    match policy {
        ServarrLanguageCandidatePolicy::Strict => false,
        ServarrLanguageCandidatePolicy::CustomFormat => custom_formats_indicate_subtitles(release),
        ServarrLanguageCandidatePolicy::CustomFormatOrTitle => {
            custom_formats_indicate_subtitles(release) || title_indicates_subtitles(release, false)
        }
        ServarrLanguageCandidatePolicy::TitleGuess => {
            custom_formats_indicate_subtitles(release) || title_indicates_subtitles(release, true)
        }
    }
}

fn release_languages(release: &Value) -> BTreeSet<String> {
    let mut out = BTreeSet::new();
    collect_language_values(release.get("languages"), &mut out);
    collect_language_values(release.get("language"), &mut out);
    out
}

fn release_subtitle_languages(release: &Value) -> BTreeSet<String> {
    let mut out = BTreeSet::new();
    for key in ["subtitleLanguages", "subtitles", "subtitleLanguage"] {
        collect_language_values(release.get(key), &mut out);
    }
    out
}

fn custom_formats(release: &Value) -> Vec<String> {
    let mut out = Vec::new();
    if let Some(items) = release.get("customFormats").and_then(Value::as_array) {
        for item in items {
            if let Some(name) = item.get("name").and_then(Value::as_str) {
                out.push(name.to_ascii_lowercase());
            } else if let Some(name) = item.as_str() {
                out.push(name.to_ascii_lowercase());
            }
        }
    }
    out
}

fn release_title_lower(release: &Value) -> String {
    release_title(release)
        .unwrap_or_default()
        .to_ascii_lowercase()
        .replace(['.', '_', '-'], " ")
}

fn custom_formats_indicate_audio(release: &Value, required_audio: &[String]) -> bool {
    let formats = custom_formats(release);
    if formats
        .iter()
        .any(|f| f.contains("multi") && (f.contains("audio") || f.contains("dub")))
    {
        return true;
    }
    // A dub or English format only speaks for English, so it settles the
    // requirement only when English is the only required audio language.
    if english_only(required_audio)
        && formats
            .iter()
            .any(|f| f.contains("dub") || f.contains("eng"))
    {
        return true;
    }
    false
}

/// Whether every required audio language is English. Hints that promise only
/// an English dub can't satisfy a requirement that also names the original
/// language: an English-only release would replace a file that has it.
fn english_only(required_audio: &[String]) -> bool {
    !required_audio.is_empty() && required_audio.iter().all(|l| l == "eng")
}

fn custom_formats_indicate_subtitles(release: &Value) -> bool {
    custom_formats(release)
        .iter()
        .any(|f| f.contains("sub") || f.contains("msub"))
}

fn title_indicates_audio(release: &Value, required_audio: &[String], loose: bool) -> bool {
    let title = release_title_lower(release);
    if title.contains("dual audio") || title.contains("multi audio") || title.contains("multi dub")
    {
        return true;
    }
    // Scene releases mark two audio tracks (original plus English) with a
    // bare DUAL tag, e.g. "S01E21.1080p.NF.WEB-DL.DUAL.AAC2.0".
    if title
        .split(|c: char| !c.is_ascii_alphanumeric())
        .any(|token| token == "dual")
    {
        return true;
    }
    if english_only(required_audio) && (title.contains("english dub") || title.contains("eng dub"))
    {
        return true;
    }
    if loose {
        return required_audio.iter().all(|lang| match lang.as_str() {
            "eng" => title.contains("eng") || title.contains("dub"),
            "jpn" => title.contains("jpn") || title.contains("jap") || title.contains("japanese"),
            "spa" => title.contains("spa") || title.contains("spanish"),
            "fra" => title.contains("fre") || title.contains("fra") || title.contains("french"),
            _ => title.contains(lang),
        });
    }
    false
}

fn title_indicates_subtitles(release: &Value, loose: bool) -> bool {
    let title = release_title_lower(release);
    title.contains("multi subs")
        || title.contains("multi sub")
        || title.contains("msubs")
        || title.contains("multi subtitles")
        || (loose && (title.contains("sub") || title.contains("subs")))
}

fn release_match_evidence(
    release: &Value,
    requirements: &LanguageRequirements,
    policy: ServarrLanguageCandidatePolicy,
) -> String {
    let mut parts = Vec::new();
    let langs = release_languages(release);
    if !langs.is_empty() {
        parts.push(format!(
            "release languages [{}]",
            langs.into_iter().collect::<Vec<_>>().join(", ")
        ));
    }
    let subtitle_langs = release_subtitle_languages(release);
    if !subtitle_langs.is_empty() {
        parts.push(format!(
            "subtitle languages [{}]",
            subtitle_langs.into_iter().collect::<Vec<_>>().join(", ")
        ));
    }
    let formats = custom_formats(release);
    if !formats.is_empty() {
        parts.push(format!("custom formats [{}]", formats.join(", ")));
    }
    if policy != ServarrLanguageCandidatePolicy::Strict {
        if custom_formats_indicate_audio(release, &requirements.audio) {
            parts.push("custom-format audio hint".to_string());
        }
        if custom_formats_indicate_subtitles(release) {
            parts.push("custom-format subtitle hint".to_string());
        }
        if title_indicates_audio(
            release,
            &requirements.audio,
            policy == ServarrLanguageCandidatePolicy::TitleGuess,
        ) {
            parts.push("title audio hint".to_string());
        }
        if title_indicates_subtitles(
            release,
            policy == ServarrLanguageCandidatePolicy::TitleGuess,
        ) {
            parts.push("title subtitle hint".to_string());
        }
    }
    if parts.is_empty() {
        "no language evidence".to_string()
    } else {
        parts.join("; ")
    }
}

fn collect_language_values(value: Option<&Value>, out: &mut BTreeSet<String>) {
    match value {
        Some(Value::Array(items)) => {
            for item in items {
                collect_language_values(Some(item), out);
            }
        }
        Some(Value::Object(map)) => {
            for key in [
                "name",
                "nameLower",
                "language",
                "isoCode",
                "iso6392",
                "code",
            ] {
                if let Some(lang) = map
                    .get(key)
                    .and_then(Value::as_str)
                    .and_then(normalize_language_tag)
                {
                    out.insert(lang);
                }
            }
        }
        Some(Value::String(raw)) => {
            if let Some(lang) = normalize_language_tag(raw) {
                out.insert(lang);
            }
        }
        _ => {}
    }
}

fn release_score(release: &Value) -> i64 {
    release
        .get("customFormatScore")
        .and_then(Value::as_i64)
        .unwrap_or(0)
        + release
            .get("qualityWeight")
            .and_then(Value::as_i64)
            .unwrap_or(0)
}

fn release_title(release: &Value) -> Option<String> {
    release
        .get("title")
        .or_else(|| release.get("releaseTitle"))
        .and_then(Value::as_str)
        .map(ToOwned::to_owned)
}

fn env_url(kind: IntegrationKind) -> Option<String> {
    match kind {
        IntegrationKind::Sonarr => {
            first_env(&["DIRECT_PLAY_NICE_SONARR_URL", "SONARR_URL", "sonarr_url"])
        }
        IntegrationKind::Radarr => {
            first_env(&["DIRECT_PLAY_NICE_RADARR_URL", "RADARR_URL", "radarr_url"])
        }
    }
}

fn env_api_key(kind: IntegrationKind) -> Option<String> {
    match kind {
        IntegrationKind::Sonarr => first_env(&[
            "DIRECT_PLAY_NICE_SONARR_API_KEY",
            "SONARR_API_KEY",
            "sonarr_api_key",
            "sonarr_apikey",
        ]),
        IntegrationKind::Radarr => first_env(&[
            "DIRECT_PLAY_NICE_RADARR_API_KEY",
            "RADARR_API_KEY",
            "radarr_api_key",
            "radarr_apikey",
        ]),
    }
}

fn explicit_history_id(kind: IntegrationKind) -> Option<i64> {
    match kind {
        IntegrationKind::Sonarr => first_env(&[
            "DIRECT_PLAY_NICE_SONARR_HISTORY_ID",
            "sonarr_history_id",
            "sonarr_download_history_id",
        ]),
        IntegrationKind::Radarr => first_env(&[
            "DIRECT_PLAY_NICE_RADARR_HISTORY_ID",
            "radarr_history_id",
            "radarr_download_history_id",
        ]),
    }
    .and_then(|raw| raw.parse().ok())
}

fn download_id(kind: IntegrationKind) -> Option<String> {
    match kind {
        IntegrationKind::Sonarr => first_env(&["sonarr_download_id", "sonarr_downloadid"]),
        IntegrationKind::Radarr => first_env(&["radarr_download_id", "radarr_downloadid"]),
    }
}

fn first_env(keys: &[&str]) -> Option<String> {
    keys.iter()
        .filter_map(|key| get_env_ignore_case(key))
        .map(|value| value.trim().to_string())
        .find(|value| !value.is_empty())
}

fn env_int_list(keys: &[&str]) -> Vec<i64> {
    for key in keys {
        if let Some(raw) = get_env_ignore_case(key) {
            let ids = raw
                .split(['|', ',', ';', ' '])
                .filter_map(|part| part.trim().parse::<i64>().ok())
                .collect::<Vec<_>>();
            if !ids.is_empty() {
                return ids;
            }
        }
    }
    Vec::new()
}

pub(super) fn url_encode(input: &str) -> String {
    input
        .bytes()
        .flat_map(|byte| match byte {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'_' | b'.' | b'~' => {
                vec![byte as char]
            }
            _ => format!("%{byte:02X}").chars().collect(),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use mockito::Matcher;
    use serde_json::json;
    use std::env;
    use std::sync::{Mutex, MutexGuard, OnceLock};

    fn env_lock() -> MutexGuard<'static, ()> {
        static LOCK: OnceLock<Mutex<()>> = OnceLock::new();
        LOCK.get_or_init(|| Mutex::new(())).lock().unwrap()
    }

    fn mock_empty_queue(server: &mut mockito::Server) -> mockito::Mock {
        server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create()
    }

    fn test_client(kind: IntegrationKind, url: String) -> ApiClient {
        ApiClient::from_settings(
            kind,
            &ApiSettings {
                url: Some(url),
                api_key: Some("test-key".to_string()),
            },
        )
        .unwrap()
    }

    #[test]
    fn deleting_missing_queue_item_is_idempotent() {
        let mut server = mockito::Server::new();
        let delete = server
            .mock("DELETE", "/api/v3/queue/648187895")
            .match_query(Matcher::Any)
            .with_status(404)
            .create();
        let client = test_client(IntegrationKind::Sonarr, server.url());

        client
            .sonarr_delete_queue_item_with_options(648187895, true, true)
            .unwrap();

        delete.assert();
    }

    #[test]
    fn sonarr_bad_queue_reason_detects_invalid_episode_and_mismatch() {
        let invalid = json!({
            "status": "completed",
            "trackedDownloadStatus": "warning",
            "statusMessages": [{
                "title": "bad file.mp4",
                "messages": ["Invalid season or episode"]
            }]
        });
        assert_eq!(
            sonarr_bad_queue_reason(&invalid, 0),
            Some("invalid season or episode")
        );

        let mismatch = json!({
            "status": "completed",
            "trackedDownloadStatus": "warning",
            "statusMessages": [{
                "title": "One or more episodes expected in this release were not imported or missing from the release",
                "messages": ["Episode 2x05 was not found in the grabbed release"]
            }]
        });
        assert_eq!(
            sonarr_bad_queue_reason(&mismatch, 0),
            Some("episode mismatch or multi-episode pack")
        );

        let quality = json!({
            "status": "completed",
            "trackedDownloadStatus": "warning",
            "statusMessages": [{
                "title": "candidate.mkv",
                "messages": ["Not an upgrade for existing episode file(s). Existing quality: Bluray-1080p. New Quality Bluray-720p."]
            }]
        });
        assert_eq!(sonarr_bad_queue_reason(&quality, 0), None);

        let stale = json!({
            "status": "queued",
            "trackedDownloadStatus": "ok",
            "trackedDownloadState": "downloading",
            "protocol": "torrent",
            "size": 0,
            "sizeleft": 0,
            "added": "2000-01-01T00:00:00Z"
        });
        assert_eq!(
            sonarr_bad_queue_reason(&stale, 2),
            Some("stale zero-size torrent queue item")
        );
        assert_eq!(sonarr_bad_queue_reason(&stale, 0), None);
    }

    #[test]
    fn sonarr_queue_health_summary_counts_remediation_states() {
        let records = vec![
            json!({
                "status": "completed",
                "trackedDownloadState": "importPending",
                "trackedDownloadStatus": "ok"
            }),
            json!({
                "status": "completed",
                "trackedDownloadState": "importBlocked",
                "trackedDownloadStatus": "warning",
                "statusMessages": [{"messages": ["Found matching series via grab history"]}]
            }),
            json!({
                "status": "completed",
                "trackedDownloadStatus": "warning",
                "statusMessages": [{"messages": ["Wrong episode"]}]
            }),
            json!({
                "id": 1,
                "status": "queued",
                "trackedDownloadState": "downloading",
                "trackedDownloadStatus": "ok",
                "protocol": "torrent",
                "size": 0,
                "sizeleft": 0,
                "added": "2000-01-01T00:00:00Z"
            }),
            json!({
                "id": 2,
                "status": "queued",
                "trackedDownloadState": "downloading",
                "trackedDownloadStatus": "ok",
                "protocol": "torrent",
                "size": 1024,
                "sizeleft": 512
            }),
            json!({
                "id": 3,
                "status": "downloading",
                "trackedDownloadState": "downloading",
                "trackedDownloadStatus": "ok",
                "protocol": "torrent",
                "size": 0,
                "sizeleft": 0
            }),
            json!({
                "id": 4,
                "status": "downloading",
                "trackedDownloadState": "downloading",
                "trackedDownloadStatus": "ok",
                "protocol": "torrent",
                "size": 2048,
                "sizeleft": 1024
            }),
        ];

        let summary = sonarr_queue_health_summary(&records, 2);
        assert_eq!(
            summary,
            QueueHealthSummary {
                total: 7,
                completed_import_pending: 1,
                completed_import_blocked: 1,
                completed_warning: 2,
                stale_zero_size_torrents: 1,
                queued_zero_size_torrents: 1,
                queued_nonzero_torrents: 1,
                downloading_zero_size_torrents: 1,
                downloading_nonzero_torrents: 1,
                invalid_or_mismatch_warnings: 1,
            }
        );
    }

    #[test]
    fn sonarr_recent_import_history_scans_beyond_ten_pages_within_lookback() {
        let mut server = mockito::Server::new();
        let mut mocks = Vec::new();
        for page in 1..=10 {
            mocks.push(
                server
                    .mock("GET", "/api/v3/history")
                    .match_query(Matcher::UrlEncoded("page".into(), page.to_string()))
                    .with_status(200)
                    .with_body(
                        json!({
                            "records": [{
                                "id": page,
                                "eventType": "grabbed",
                                "date": "9999-01-01T00:00:00Z"
                            }]
                        })
                        .to_string(),
                    )
                    .create(),
            );
        }
        mocks.push(
            server
                .mock("GET", "/api/v3/history")
                .match_query(Matcher::UrlEncoded("page".into(), "11".into()))
                .with_status(200)
                .with_body(
                    json!({
                        "records": [{
                            "id": 1234,
                            "eventType": "downloadFolderImported",
                            "episodeId": 77,
                            "date": "9999-01-01T00:00:00Z"
                        }]
                    })
                    .to_string(),
                )
                .create(),
        );
        mocks.push(
            server
                .mock("GET", "/api/v3/history")
                .match_query(Matcher::UrlEncoded("page".into(), "12".into()))
                .with_status(200)
                .with_body(json!({ "records": [] }).to_string())
                .create(),
        );

        let client = test_client(IntegrationKind::Sonarr, server.url());
        let records = client.sonarr_recent_import_history(30).unwrap();

        assert_eq!(records.len(), 1);
        assert_eq!(records[0].get("id").and_then(Value::as_i64), Some(1234));
        for mock in mocks {
            mock.assert();
        }
    }

    #[test]
    fn radarr_recent_import_history_scans_beyond_ten_pages_within_lookback() {
        let mut server = mockito::Server::new();
        let mut mocks = Vec::new();
        for page in 1..=10 {
            mocks.push(
                server
                    .mock("GET", "/api/v3/history")
                    .match_query(Matcher::UrlEncoded("page".into(), page.to_string()))
                    .with_status(200)
                    .with_body(
                        json!({
                            "records": [{
                                "id": page,
                                "eventType": "grabbed",
                                "date": "9999-01-01T00:00:00Z"
                            }]
                        })
                        .to_string(),
                    )
                    .create(),
            );
        }
        mocks.push(
            server
                .mock("GET", "/api/v3/history")
                .match_query(Matcher::UrlEncoded("page".into(), "11".into()))
                .with_status(200)
                .with_body(
                    json!({
                        "records": [{
                            "id": 4321,
                            "eventType": "downloadFolderImported",
                            "movieId": 88,
                            "date": "9999-01-01T00:00:00Z"
                        }]
                    })
                    .to_string(),
                )
                .create(),
        );
        mocks.push(
            server
                .mock("GET", "/api/v3/history")
                .match_query(Matcher::UrlEncoded("page".into(), "12".into()))
                .with_status(200)
                .with_body(json!({ "records": [] }).to_string())
                .create(),
        );

        let client = test_client(IntegrationKind::Radarr, server.url());
        let records = client.radarr_recent_import_history(30).unwrap();

        assert_eq!(records.len(), 1);
        assert_eq!(records[0].get("id").and_then(Value::as_i64), Some(4321));
        for mock in mocks {
            mock.assert();
        }
    }

    #[test]
    fn env_int_list_accepts_common_delimiters() {
        let _guard = env_lock();
        env::set_var("sonarr_episodefile_episodeids", "10|11,12;13 14");
        assert_eq!(
            env_int_list(&["sonarr_episodefile_episodeids"]),
            vec![10, 11, 12, 13, 14]
        );
        env::remove_var("sonarr_episodefile_episodeids");
    }

    #[test]
    fn sonarr_inventory_audit_dry_run_searches_current_episode_files() {
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let series = server
            .mock("GET", "/api/v3/series")
            .with_status(200)
            .with_body(json!([{ "id": 1, "title": "Example" }]).to_string())
            .create();
        let episodes = server
            .mock("GET", "/api/v3/episode")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "id": 77,
                    "seriesId": 1,
                    "hasFile": true,
                    "episodeFileId": 555,
                    "episodeFile": {
                        "id": 555,
                        "path": "/media/example.mkv",
                        "mediaInfo": {
                            "audioLanguages": "jpn",
                            "subtitles": "eng"
                        }
                    }
                }])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            // Read for the import record and the current release's titles.
            .expect(2)
            .create();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(
                json!([{
                    "title":"example S01E01 1080p Dual-Audio Multi-Subs",
                    "rejected": true,
                    "downloadAllowed": true,
                    "rejections":["Existing file meets cutoff: Unknown"],
                    "customFormatScore": 875
                }])
                .to_string(),
            )
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.dry_run, 1);
        assert_eq!(summary.errors, 0);
        queue.assert();
        series.assert();
        episodes.assert();
        history.assert();
        search.assert();
    }

    #[test]
    fn sonarr_inventory_audit_grabs_replacement_and_blocklists_latest_history() {
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let series = server
            .mock("GET", "/api/v3/series")
            .with_status(200)
            .with_body(json!([{ "id": 1, "title": "Example" }]).to_string())
            .create();
        let episodes = server
            .mock("GET", "/api/v3/episode")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "id": 77,
                    "seriesId": 1,
                    "hasFile": true,
                    "episodeFileId": 555,
                    "episodeFile": {
                        "id": 555,
                        "path": "/media/example.mkv",
                        "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                    }
                }])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!({
                    "records": [{
                        "id": 1234,
                        "eventType": "downloadFolderImported",
                        "episodeId": 77
                    }]
                })
                .to_string(),
            )
            // For the import record, the current release's titles and the
            // import's grab record.
            .expect(3)
            .create();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(
                json!([{
                    "title": "target replacement",
                    "rejected": false,
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let grab = server
            .mock("POST", "/api/v3/release")
            .match_header("x-api-key", "test-key")
            .with_status(200)
            .with_body("{}")
            .create();
        let blocklist = server
            .mock("POST", "/api/v3/history/failed/1234")
            .match_header("x-api-key", "test-key")
            .with_status(200)
            .with_body("{}")
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.grabbed, 1);
        assert_eq!(summary.errors, 0);
        queue.assert();
        series.assert();
        episodes.assert();
        history.assert();
        search.assert();
        grab.assert();
        blocklist.assert();
    }

    #[test]
    fn sonarr_inventory_audit_stops_after_max_searches() {
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let series = server
            .mock("GET", "/api/v3/series")
            .with_status(200)
            .with_body(json!([{ "id": 1, "title": "Example" }]).to_string())
            .create();
        let episodes = server
            .mock("GET", "/api/v3/episode")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([
                    {
                        "id": 77,
                        "seriesId": 1,
                        "hasFile": true,
                        "episodeFileId": 555,
                        "episodeFile": {
                            "id": 555,
                            "path": "/media/one.mkv",
                            "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                        }
                    },
                    {
                        "id": 78,
                        "seriesId": 1,
                        "hasFile": true,
                        "episodeFileId": 556,
                        "episodeFile": {
                            "id": 556,
                            "path": "/media/two.mkv",
                            "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                        }
                    }
                ])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(json!([]).to_string())
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                lookback_days: 30,
                max_searches: 1,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.no_candidate, 1);
        queue.assert();
        series.assert();
        episodes.assert();
        history.assert();
        search.assert();
    }

    #[test]
    fn sonarr_inventory_audit_grabs_replacement_for_file_without_import_history() {
        let _caches = use_temp_caches();
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let series = server
            .mock("GET", "/api/v3/series")
            .with_status(200)
            .with_body(json!([{ "id": 1, "title": "Example" }]).to_string())
            .create();
        let episodes = server
            .mock("GET", "/api/v3/episode")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "id": 77,
                    "seriesId": 1,
                    "hasFile": true,
                    "episodeFileId": 555,
                    "episodeFile": {
                        "id": 555,
                        "path": "/media/example.mkv",
                        "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                    }
                }])
                .to_string(),
            )
            .create();
        // A library scan added the file, so Arr has no import record for it.
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .expect_at_least(1)
            .create();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(
                json!([{
                    "title": "target replacement",
                    "rejected": false,
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let grab = server
            .mock("POST", "/api/v3/release")
            .match_header("x-api-key", "test-key")
            .with_status(200)
            .with_body("{}")
            .create();
        let blocklist = server
            .mock("POST", "/api/v3/history/failed/1234")
            .match_header("x-api-key", "test-key")
            .with_status(200)
            .with_body("{}")
            .expect(0)
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.grabbed, 1);
        assert_eq!(summary.errors, 0);
        queue.assert();
        series.assert();
        episodes.assert();
        history.assert();
        search.assert();
        grab.assert();
        blocklist.assert();
    }

    #[test]
    fn sonarr_inventory_audit_searches_least_recently_searched_episode_first() {
        let _caches = use_temp_caches();
        cache::record_search(IntegrationKind::Sonarr, "episode", 77).unwrap();
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let series = server
            .mock("GET", "/api/v3/series")
            .with_status(200)
            .with_body(json!([{ "id": 1, "title": "Example" }]).to_string())
            .create();
        let episodes = server
            .mock("GET", "/api/v3/episode")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([
                    {
                        "id": 77,
                        "seriesId": 1,
                        "hasFile": true,
                        "episodeFileId": 555,
                        "episodeFile": {
                            "id": 555,
                            "path": "/media/one.mkv",
                            "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                        }
                    },
                    {
                        "id": 78,
                        "seriesId": 1,
                        "hasFile": true,
                        "episodeFileId": 556,
                        "episodeFile": {
                            "id": 556,
                            "path": "/media/two.mkv",
                            "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                        }
                    }
                ])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "78".into()))
            .with_status(200)
            .with_body(json!([]).to_string())
            .create();
        let searched_last_run = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .expect(0)
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                lookback_days: 30,
                max_searches: 1,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.no_candidate, 1);
        queue.assert();
        series.assert();
        episodes.assert();
        history.assert();
        search.assert();
        searched_last_run.assert();
    }

    #[test]
    fn sonarr_latest_missing_audit_searches_newest_missing_episode_first() {
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let series = server
            .mock("GET", "/api/v3/series")
            .with_status(200)
            .with_body(json!([{ "id": 1, "title": "Example" }]).to_string())
            .create();
        let episodes = server
            .mock("GET", "/api/v3/episode")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([
                    {
                        "id": 77,
                        "seriesId": 1,
                        "hasFile": true,
                        "airDateUtc": "2026-01-01T00:00:00Z",
                        "episodeFileId": 555,
                        "episodeFile": {
                            "id": 555,
                            "path": "/media/old.mkv",
                            "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                        }
                    },
                    {
                        "id": 78,
                        "seriesId": 1,
                        "hasFile": true,
                        "airDateUtc": "2026-02-01T00:00:00Z",
                        "episodeFileId": 556,
                        "episodeFile": {
                            "id": 556,
                            "path": "/media/new.mkv",
                            "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                        }
                    }
                ])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "78".into()))
            .with_status(200)
            .with_body(json!([]).to_string())
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::LatestMissing,
                lookback_days: 30,
                max_searches: 1,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 2);
        assert_eq!(summary.missing, 2);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.no_candidate, 1);
        queue.assert();
        series.assert();
        episodes.assert();
        history.assert();
        search.assert();
    }

    #[test]
    fn sonarr_latest_missing_audit_searches_recent_release_before_backlog() {
        // The recent episode was searched last run, the old one never; the
        // recent one still goes first.
        let _caches = use_temp_caches();
        cache::record_search(IntegrationKind::Sonarr, "episode", 78).unwrap();
        let aired_last_week = iso_date_days_ago(7);
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let series = server
            .mock("GET", "/api/v3/series")
            .with_status(200)
            .with_body(json!([{ "id": 1, "title": "Example" }]).to_string())
            .create();
        let episodes = server
            .mock("GET", "/api/v3/episode")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([
                    {
                        "id": 77,
                        "seriesId": 1,
                        "hasFile": true,
                        "airDateUtc": "2026-01-01T00:00:00Z",
                        "episodeFileId": 555,
                        "episodeFile": {
                            "id": 555,
                            "path": "/media/old.mkv",
                            "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                        }
                    },
                    {
                        "id": 78,
                        "seriesId": 1,
                        "hasFile": true,
                        "airDateUtc": aired_last_week,
                        "episodeFileId": 556,
                        "episodeFile": {
                            "id": 556,
                            "path": "/media/new.mkv",
                            "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                        }
                    }
                ])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "78".into()))
            .with_status(200)
            .with_body(json!([]).to_string())
            .create();
        let backlog_search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .expect(0)
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::LatestMissing,
                lookback_days: 30,
                max_searches: 1,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 2);
        assert_eq!(summary.missing, 2);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.no_candidate, 1);
        queue.assert();
        series.assert();
        episodes.assert();
        history.assert();
        search.assert();
        backlog_search.assert();
    }

    /// `days` days before today as an ISO-8601 UTC timestamp.
    fn iso_date_days_ago(days: i64) -> String {
        // Inverse of days_from_civil.
        let z = current_day_number() - days + 719_468 - days_from_civil(1970, 1, 1);
        let era = z.div_euclid(146_097);
        let doe = z.rem_euclid(146_097);
        let yoe = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
        let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
        let mp = (5 * doy + 2) / 153;
        let day = doy - (153 * mp + 2) / 5 + 1;
        let month = if mp < 10 { mp + 3 } else { mp - 9 };
        let year = yoe + era * 400 + i64::from(month <= 2);
        let date = format!("{year:04}-{month:02}-{day:02}T00:00:00Z");
        assert_eq!(iso_day_number(&date), Some(current_day_number() - days));
        date
    }

    #[test]
    fn sonarr_inventory_audit_skips_redownload_for_active_queue_episode() {
        let mut server = mockito::Server::new();
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!({
                    "records": [{
                        "id": 999,
                        "episodeId": 77,
                        "status": "downloading",
                        "trackedDownloadState": "downloading"
                    }]
                })
                .to_string(),
            )
            .create();
        let episode = server
            .mock("GET", "/api/v3/episode/77")
            .with_status(200)
            .with_body(json!({ "id": 77, "episodeFileId": 555 }).to_string())
            .create();
        let episode_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/media/example.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: vec![77],
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 0);
        assert_eq!(summary.dry_run, 0);
        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.no_candidate, 0);
        assert_eq!(summary.errors, 0);
        queue.assert();
        episode.assert();
        episode_file.assert();
    }

    #[test]
    fn sonarr_history_audit_skips_redownload_for_active_queue_episode() {
        let mut server = mockito::Server::new();
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!({
                    "records": [{
                        "id": 999,
                        "episode": { "id": 77 },
                        "status": "downloading",
                        "trackedDownloadState": "downloading"
                    }]
                })
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::UrlEncoded("page".into(), "1".into()))
            .with_status(200)
            .with_body(
                json!({
                    "records": [{
                        "id": 1234,
                        "eventType": "downloadFolderImported",
                        "episodeId": 77,
                        "date": "9999-01-01T00:00:00Z"
                    }]
                })
                .to_string(),
            )
            .create();
        let history_empty = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::UrlEncoded("page".into(), "2".into()))
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();
        let episode = server
            .mock("GET", "/api/v3/episode/77")
            .with_status(200)
            .with_body(json!({ "id": 77, "episodeFileId": 555 }).to_string())
            .create();
        let episode_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/media/example.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: vec![77],
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 0);
        assert_eq!(summary.dry_run, 0);
        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.no_candidate, 0);
        assert_eq!(summary.errors, 0);
        queue.assert();
        history.assert();
        history_empty.assert();
        episode.assert();
        episode_file.assert();
    }

    #[test]
    fn sonarr_inventory_audit_targeted_episode_ids_skip_series_scan() {
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let episode = server
            .mock("GET", "/api/v3/episode/77")
            .with_status(200)
            .with_body(json!({ "id": 77, "episodeFileId": 555 }).to_string())
            // For the audit, the release search's series-title check, the
            // current file's scene name and the series id of the blocklist.
            .expect(4)
            .create();
        let episode_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/media/example.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            // For the audit and the current file's scene name.
            .expect(2)
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            // For the import record and the current release's titles.
            .expect(2)
            .create();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(
                json!([{ "title": "target Dual-Audio Multi-Subs", "rejected": false }]).to_string(),
            )
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: vec![77],
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.dry_run, 1);
        queue.assert();
        episode.assert();
        episode_file.assert();
        history.assert();
        search.assert();
    }

    #[test]
    fn sonarr_inventory_apply_refuses_without_import_history() {
        let mut server = mockito::Server::new();
        let queue = mock_empty_queue(&mut server);
        let episode = server
            .mock("GET", "/api/v3/episode/77")
            .with_status(200)
            .with_body(json!({ "id": 77, "episodeFileId": 555 }).to_string())
            .create();
        let episode_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/media/example.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string(), "jpn".to_string()],
                subtitles: vec!["eng".to_string()],
            },
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: vec![77],
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.checked, 1);
        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.errors, 1);
        assert_eq!(summary.grabbed, 0);
        queue.assert();
        episode.assert();
        episode_file.assert();
        history.assert();
    }

    fn sonarr_pending_queue_item() -> Value {
        json!({
            "id": 321,
            "episodeId": 77,
            "seriesId": 1,
            "downloadId": "download 1",
            "title": "episode dual audio",
            "status": "completed",
            "trackedDownloadState": "importPending",
            "episode": {
                "id": 77,
                "episodeFileId": 555
            }
        })
    }

    fn mock_sonarr_series_lookup(
        server: &mut mockito::Server,
        parsed_series_title: &str,
    ) -> Vec<mockito::Mock> {
        vec![
            server
                .mock("GET", "/api/v3/series/1")
                .with_status(200)
                .with_body(
                    json!({
                        "id": 1,
                        "title": "Example Show",
                        "alternateTitles": [{"title": "Reidai Show"}]
                    })
                    .to_string(),
                )
                .create(),
            server
                .mock("GET", "/api/v3/parse")
                .match_query(Matcher::Any)
                .with_status(200)
                .with_body(
                    json!({
                        "series": null,
                        "parsedEpisodeInfo": {"seriesTitle": parsed_series_title}
                    })
                    .to_string(),
                )
                .create(),
        ]
    }

    fn language_requirements() -> LanguageRequirements {
        LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string(), "jpn".to_string()],
            subtitles: vec!["eng".to_string()],
        }
    }

    #[test]
    fn sonarr_force_import_pending_language_upgrade_dry_run_is_safe() {
        let mut server = mockito::Server::new();
        let _series = mock_sonarr_series_lookup(&mut server, "Example Show Dual Audio");
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [sonarr_pending_queue_item()] }).to_string())
            .create();
        let episode_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/shows/current.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            .create();
        let manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/episode.mkv",
                    "episodes": [{"id": 77}],
                    "series": {"id": 1},
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &language_requirements(),
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.dry_run, 1);
        assert_eq!(summary.grabbed, 0);
        queue.assert();
        episode_file.assert();
        manual.assert();
        history.assert();
    }

    #[test]
    fn sonarr_force_import_pending_language_upgrade_applies_manual_import() {
        let mut server = mockito::Server::new();
        let _series = mock_sonarr_series_lookup(&mut server, "Example Show Dual Audio");
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [sonarr_pending_queue_item()] }).to_string())
            .expect(2)
            .create();
        let episode_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/shows/current.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            .create();
        let manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/episode.mkv",
                    "episodes": [{"id": 77}],
                    "series": {"id": 1},
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let delete_file = server
            .mock("DELETE", "/api/v3/episodefile/555")
            .expect(0)
            .create();
        let import_command = server
            .mock("POST", "/api/v3/command")
            .match_body(Matcher::AllOf(vec![
                Matcher::PartialJson(json!({"name": "ManualImport"})),
                Matcher::Regex(r#""episodeIds":\[77\]"#.to_string()),
                Matcher::Regex(r#""path":"/downloads/episode.mkv""#.to_string()),
            ]))
            .with_status(201)
            .with_body(json!({"id": 9, "status": "queued"}).to_string())
            .create();
        let command_status = server
            .mock("GET", "/api/v3/command/9")
            .with_status(200)
            .with_body(json!({"id": 9, "status": "completed"}).to_string())
            .create();
        let episode = server
            .mock("GET", "/api/v3/episode/77")
            .with_status(200)
            .with_body(json!({"id": 77, "seriesId": 1, "episodeFileId": 556}).to_string())
            .create();
        let delete_queue = server
            .mock("DELETE", "/api/v3/queue/321")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body("{}")
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &language_requirements(),
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.grabbed, 1);
        assert_eq!(summary.errors, 0);
        queue.assert();
        episode_file.assert();
        manual.assert();
        delete_file.assert();
        import_command.assert();
        command_status.assert();
        episode.assert();
        delete_queue.assert();
        history.assert();
    }

    #[test]
    fn sonarr_force_import_skips_multi_episode_manual_import_item() {
        let mut server = mockito::Server::new();
        let _series = mock_sonarr_series_lookup(&mut server, "Example Show Dual Audio");
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [sonarr_pending_queue_item()] }).to_string())
            .create();
        let episode_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/shows/current.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            .create();
        let manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/pack.mkv",
                    "episodes": [{"id": 77}, {"id": 78}],
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &language_requirements(),
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.missing, 0);
        assert_eq!(summary.searched, 0);
        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.errors, 0);
        queue.assert();
        episode_file.assert();
        manual.assert();
        history.assert();
    }

    #[test]
    fn sonarr_force_import_skips_when_manual_import_item_is_for_different_episode() {
        let mut server = mockito::Server::new();
        let _series = mock_sonarr_series_lookup(&mut server, "Example Show Dual Audio");
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [sonarr_pending_queue_item()] }).to_string())
            .create();
        let episode_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/shows/current.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            .create();
        let manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/wrong.mkv",
                    "episodes": [{"id": 78}],
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &language_requirements(),
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.missing, 0);
        assert_eq!(summary.searched, 0);
        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.errors, 0);
        queue.assert();
        episode_file.assert();
        manual.assert();
        history.assert();
    }

    fn run_sonarr_force_import_audit(server: &mockito::Server) -> AuditSummary {
        run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &language_requirements(),
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap()
    }

    fn mock_sonarr_force_import_inputs(server: &mut mockito::Server) -> Vec<mockito::Mock> {
        vec![
            server
                .mock("GET", "/api/v3/queue")
                .match_query(Matcher::Any)
                .with_status(200)
                .with_body(json!({ "records": [sonarr_pending_queue_item()] }).to_string())
                .create(),
            server
                .mock("GET", "/api/v3/episodefile/555")
                .with_status(200)
                .with_body(
                    json!({
                        "id": 555,
                        "path": "/shows/current.mkv",
                        "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                    })
                    .to_string(),
                )
                .create(),
            server
                .mock("GET", "/api/v3/history")
                .match_query(Matcher::Any)
                .with_status(200)
                .with_body(json!({ "records": [] }).to_string())
                .create(),
        ]
    }

    fn mock_sonarr_manual_import_item(
        server: &mut mockito::Server,
        expect: usize,
    ) -> mockito::Mock {
        server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/episode.mkv",
                    "episodes": [{"id": 77}],
                    "series": {"id": 1},
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .expect(expect)
            .create()
    }

    #[test]
    fn sonarr_force_import_skips_release_of_a_different_series() {
        let mut server = mockito::Server::new();
        let _inputs = mock_sonarr_force_import_inputs(&mut server);
        let _series = mock_sonarr_series_lookup(&mut server, "Example Film Dual Audio BDRip");
        let manual = mock_sonarr_manual_import_item(&mut server, 0);
        let import_command = server.mock("POST", "/api/v3/command").expect(0).create();

        let summary = run_sonarr_force_import_audit(&server);

        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.errors, 0);
        manual.assert();
        import_command.assert();
    }

    #[test]
    fn sonarr_force_import_keeps_current_file_when_import_fails() {
        let mut server = mockito::Server::new();
        let _inputs = mock_sonarr_force_import_inputs(&mut server);
        let _series = mock_sonarr_series_lookup(&mut server, "Example Show");
        let _manual = mock_sonarr_manual_import_item(&mut server, 1);
        let _import_command = server
            .mock("POST", "/api/v3/command")
            .with_status(201)
            .with_body(json!({"id": 9, "status": "queued"}).to_string())
            .create();
        let _command_status = server
            .mock("GET", "/api/v3/command/9")
            .with_status(200)
            .with_body(json!({"id": 9, "status": "failed", "message": "import failed"}).to_string())
            .create();
        let delete_file = server
            .mock("DELETE", "/api/v3/episodefile/555")
            .expect(0)
            .create();
        let delete_queue = server
            .mock("DELETE", "/api/v3/queue/321")
            .match_query(Matcher::Any)
            .expect(0)
            .create();

        let summary = run_sonarr_force_import_audit(&server);

        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.errors, 1);
        delete_file.assert();
        delete_queue.assert();
    }

    #[test]
    fn sonarr_force_import_keeps_queue_item_when_episode_file_is_unchanged() {
        let mut server = mockito::Server::new();
        let _inputs = mock_sonarr_force_import_inputs(&mut server);
        let _series = mock_sonarr_series_lookup(&mut server, "Example Show");
        let _manual = mock_sonarr_manual_import_item(&mut server, 1);
        let _import_command = server
            .mock("POST", "/api/v3/command")
            .with_status(201)
            .with_body(json!({"id": 9, "status": "queued"}).to_string())
            .create();
        let _command_status = server
            .mock("GET", "/api/v3/command/9")
            .with_status(200)
            .with_body(json!({"id": 9, "status": "completed"}).to_string())
            .create();
        let _episode = server
            .mock("GET", "/api/v3/episode/77")
            .with_status(200)
            .with_body(json!({"id": 77, "seriesId": 1, "episodeFileId": 555}).to_string())
            .create();
        let delete_queue = server
            .mock("DELETE", "/api/v3/queue/321")
            .match_query(Matcher::Any)
            .expect(0)
            .create();

        let summary = run_sonarr_force_import_audit(&server);

        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.errors, 1);
        delete_queue.assert();
    }

    #[test]
    fn parsed_series_title_must_name_the_series() {
        let series = json!({
            "title": "Example Show Season Story",
            "alternateTitles": [
                {"title": "Reidai Show Kisetsu no Monogatari"},
                {"title": "Example Show Winter Story"}
            ]
        });
        let titles = series_title_candidates(&series);
        assert!(!parsed_series_title_matches(
            "Example Show Summer Film  Dual Audio BDRip",
            &titles
        ));
        assert!(parsed_series_title_matches(
            "Reidai Show Kisetsu no Monogatari",
            &titles
        ));
        assert!(parsed_series_title_matches(
            "Example Show Season Story Dual Audio",
            &titles
        ));
        assert!(!parsed_series_title_matches("Example", &titles));
        assert!(!parsed_series_title_matches("", &titles));
    }

    #[test]
    fn sonarr_release_search_drops_releases_of_a_different_series() {
        let mut server = mockito::Server::new();
        let _release = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([
                    {"title": "Example.Show.10.1080p", "seriesTitle": "Example Show"},
                    {"title": "Example.Film.1080p.10.bits", "seriesTitle": "Example Film"},
                    {"title": "untitled"}
                ])
                .to_string(),
            )
            .create();
        let _episode = server
            .mock("GET", "/api/v3/episode/77")
            .with_status(200)
            .with_body(json!({"id": 77, "seriesId": 1}).to_string())
            .create();
        let _series = mock_sonarr_series_lookup(&mut server, "unused");
        let client = ApiClient::from_settings(
            IntegrationKind::Sonarr,
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
        )
        .unwrap();

        let releases = client
            .search_releases(&Target::SonarrEpisode { episode_id: 77 })
            .unwrap();

        let titles: Vec<_> = releases
            .iter()
            .filter_map(|release| release.get("title").and_then(Value::as_str))
            .collect();
        assert_eq!(titles, vec!["Example.Show.10.1080p", "untitled"]);
    }

    fn radarr_pending_queue_item() -> Value {
        json!({
            "id": 123,
            "movieId": 88,
            "downloadId": "download 1",
            "title": "movie dual audio",
            "status": "completed",
            "trackedDownloadState": "importPending",
            "movie": {
                "id": 88,
                "movieFileId": 999,
                "movieFile": {
                    "id": 999,
                    "path": "/movies/current.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "" }
                }
            }
        })
    }

    fn radarr_requirements() -> LanguageRequirements {
        LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string(), "jpn".to_string()],
            subtitles: vec!["eng".to_string()],
        }
    }

    #[test]
    fn radarr_force_import_pending_language_upgrade_dry_run_is_safe() {
        let mut server = mockito::Server::new();
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [radarr_pending_queue_item()] }).to_string())
            .create();
        let manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/movie.mkv",
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_radarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &radarr_requirements(),
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.dry_run, 1);
        assert_eq!(summary.grabbed, 0);
        queue.assert();
        manual.assert();
        history.assert();
    }

    #[test]
    fn radarr_force_import_pending_language_upgrade_applies_manual_import() {
        let mut server = mockito::Server::new();
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [radarr_pending_queue_item()] }).to_string())
            .create();
        let manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/movie.mkv",
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let post_import = server
            .mock("POST", "/api/v3/command")
            .match_header("content-type", "application/json")
            .with_status(200)
            .with_body("{}")
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_radarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &radarr_requirements(),
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.missing, 1);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.grabbed, 1);
        assert_eq!(summary.errors, 0);
        queue.assert();
        manual.assert();
        post_import.assert();
        history.assert();
    }

    #[test]
    fn radarr_force_import_skips_when_current_movie_file_already_satisfies_requirements() {
        let mut server = mockito::Server::new();
        let mut queue_item = radarr_pending_queue_item();
        queue_item["movie"]["movieFile"]["mediaInfo"] = json!({
            "audioLanguages": "eng/jpn",
            "subtitles": "eng"
        });
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [queue_item] }).to_string())
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_radarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &radarr_requirements(),
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.missing, 0);
        assert_eq!(summary.searched, 0);
        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.errors, 0);
        queue.assert();
        history.assert();
    }

    #[test]
    fn radarr_force_import_skips_when_manual_import_item_lacks_languages() {
        let mut server = mockito::Server::new();
        let queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [radarr_pending_queue_item()] }).to_string())
            .create();
        let manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!([{ "path": "/downloads/movie.mkv" }]).to_string())
            .create();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_radarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &radarr_requirements(),
            RedownloadOptions {
                dry_run: false,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                lookback_days: 30,
                max_searches: 10,
                no_candidate_cooldown_days: 0,
                latest_missing_no_candidate_cooldown_days: None,
                stale_queue_days: 0,
                stale_queue_max_removals: 0,
                episode_ids: Vec::new(),
                untagged_retag: UntaggedRetagOptions::default(),
            },
        )
        .unwrap();

        assert_eq!(summary.missing, 0);
        assert_eq!(summary.searched, 0);
        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.errors, 0);
        queue.assert();
        manual.assert();
        history.assert();
    }

    #[test]
    fn sonarr_verified_redownload_grabs_specific_release_then_blocklists_old_history() {
        let _guard = env_lock();
        env::set_var("sonarr_episode_id", "77");
        env::set_var("DIRECT_PLAY_NICE_SONARR_HISTORY_ID", "1234");

        let mut server = mockito::Server::new();
        let release = json!({
            "title": "verified replacement",
            "guid": "abc",
            "indexerId": 1,
            "rejected": false,
            "languages": [{"name": "English"}]
        });
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(json!([release]).to_string())
            .create();
        let grab = server
            .mock("POST", "/api/v3/release")
            .match_header("x-api-key", "test-key")
            .with_status(200)
            .with_body("{}")
            .create();
        let blocklist = server
            .mock("POST", "/api/v3/history/failed/1234")
            .match_header("x-api-key", "test-key")
            .with_status(200)
            .with_body("{}")
            .create();

        let outcome = trigger_verified_redownload(
            IntegrationKind::Sonarr,
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string()],
                subtitles: Vec::new(),
            },
            RedownloadOptions::default(),
        )
        .unwrap();

        assert_eq!(
            outcome,
            RedownloadOutcome::Grabbed {
                title: "verified replacement".to_string()
            }
        );
        search.assert();
        grab.assert();
        blocklist.assert();

        env::remove_var("sonarr_episode_id");
        env::remove_var("DIRECT_PLAY_NICE_SONARR_HISTORY_ID");
    }

    #[test]
    fn does_not_grab_or_blocklist_when_no_verified_release_exists() {
        let _guard = env_lock();
        env::set_var("radarr_movie_id", "88");
        env::set_var("DIRECT_PLAY_NICE_RADARR_HISTORY_ID", "4321");

        let mut server = mockito::Server::new();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("movieId".into(), "88".into()))
            .with_status(200)
            .with_body(
                json!([{
                    "title": "wrong language",
                    "rejected": false,
                    "languages": [{"name": "French"}]
                }])
                .to_string(),
            )
            .create();

        let outcome = trigger_verified_redownload(
            IntegrationKind::Radarr,
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string()],
                subtitles: Vec::new(),
            },
            RedownloadOptions::default(),
        )
        .unwrap();

        assert!(matches!(
            outcome,
            RedownloadOutcome::NoVerifiedRelease { .. }
        ));
        search.assert();

        env::remove_var("radarr_movie_id");
        env::remove_var("DIRECT_PLAY_NICE_RADARR_HISTORY_ID");
    }

    #[test]
    fn refuses_to_grab_when_old_history_cannot_be_identified() {
        let _guard = env_lock();
        env::set_var("sonarr_episode_id", "77");
        env::remove_var("DIRECT_PLAY_NICE_SONARR_HISTORY_ID");
        env::remove_var("sonarr_download_id");

        let mut server = mockito::Server::new();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(
                json!([{
                    "title": "verified replacement",
                    "rejected": false,
                    "languages": [{"name": "English"}]
                }])
                .to_string(),
            )
            .create();

        let err = trigger_verified_redownload(
            IntegrationKind::Sonarr,
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string()],
                subtitles: Vec::new(),
            },
            RedownloadOptions::default(),
        )
        .unwrap_err();

        assert!(err
            .to_string()
            .contains("could not identify the current download history record"));
        search.assert();

        env::remove_var("sonarr_episode_id");
    }

    #[test]
    fn sonarr_target_selection_rejects_multi_episode_pack_even_when_language_matches() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let releases = vec![
            json!({
                "title":"Show - 01-12 1080p Dual Audio",
                "rejected": true,
                "downloadAllowed": true,
                "rejections":["Existing file meets cutoff: Unknown"],
                "mappedEpisodeInfo":[
                    {"id": 77, "seasonNumber": 1, "episodeNumber": 1},
                    {"id": 78, "seasonNumber": 1, "episodeNumber": 2}
                ],
                "languages":[{"name":"English"}],
                "customFormatScore": 900
            }),
            json!({
                "title":"Show S01E01 1080p English Dub",
                "rejected": true,
                "downloadAllowed": true,
                "rejections":["Existing file meets cutoff: Unknown"],
                "mappedEpisodeInfo":[{"id": 77, "seasonNumber": 1, "episodeNumber": 1}],
                "languages":[{"name":"English"}],
                "customFormatScore": 100
            }),
        ];

        let selected = select_verified_release_for_target(
            &releases,
            Target::SonarrEpisode { episode_id: 77 },
            &req,
            ServarrLanguageCandidatePolicy::Strict,
            false,
        )
        .unwrap();
        assert_eq!(
            release_title(selected).as_deref(),
            Some("Show S01E01 1080p English Dub")
        );
    }

    #[test]
    fn sonarr_target_selection_rejects_pack_without_mapping_by_title_range() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let releases = vec![json!({
            "title":"Show - 01-12 1080p Dual Audio",
            "rejected": false,
            "languages":[{"name":"English"}],
            "customFormatScore": 900
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::SonarrEpisode { episode_id: 77 },
            &req,
            ServarrLanguageCandidatePolicy::Strict,
            false,
        )
        .is_none());
    }

    #[test]
    fn sonarr_target_selection_rejects_episode_requested_rejection() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let releases = vec![json!({
            "title":"Wrong Show - 12 Dual Audio",
            "rejected": true,
            "downloadAllowed": true,
            "rejections":[
                "Existing file meets cutoff: Unknown",
                "Episode wasn't requested: 1x12"
            ],
            "mappedEpisodeInfo":[{"id": 88, "seasonNumber": 1, "episodeNumber": 12}],
            "languages":[{"name":"English"}],
            "customFormatScore": 900
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::SonarrEpisode { episode_id: 77 },
            &req,
            ServarrLanguageCandidatePolicy::Strict,
            false,
        )
        .is_none());
    }

    #[test]
    fn accepts_existing_file_cutoff_rejection_for_language_upgrade_candidate() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string(), "jpn".to_string()],
            subtitles: vec!["eng".to_string()],
        };
        let releases = vec![json!({
            "title":"language upgrade candidate 1080p Dual-Audio Multi-Subs",
            "rejected": true,
            "downloadAllowed": true,
            "rejections":[
                "Existing file and the Quality profile does not allow upgrades",
                "Existing file meets cutoff: Unknown",
                "Existing file on disk has a equal or higher Custom Format score: 0",
                "Existing file on disk is of equal or higher preference: Remux-1080p"
            ],
            "customFormatScore": 875
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::RadarrMovie { movie_id: 1 },
            &req,
            ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            false,
        )
        .is_some());
    }

    #[test]
    fn still_rejects_unrelated_arr_rejections() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string(), "jpn".to_string()],
            subtitles: vec!["eng".to_string()],
        };
        let releases = vec![json!({
            "title":"language upgrade candidate 1080p Dual-Audio Multi-Subs",
            "rejected": true,
            "downloadAllowed": true,
            "rejections":["Not enough seeders: 0. Minimum seeders: 1"],
            "customFormatScore": 875
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::RadarrMovie { movie_id: 1 },
            &req,
            ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            false,
        )
        .is_none());
    }

    #[test]
    fn dry_run_does_not_grab_or_blocklist() {
        let _guard = env_lock();
        env::set_var("sonarr_episode_id", "77");
        env::set_var("DIRECT_PLAY_NICE_SONARR_HISTORY_ID", "1234");

        let mut server = mockito::Server::new();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(
                json!([{
                    "title":"dry run candidate",
                    "rejected": false,
                    "languages":[{"name":"English"}]
                }])
                .to_string(),
            )
            .create();

        let outcome = trigger_verified_redownload(
            IntegrationKind::Sonarr,
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &LanguageRequirements {
                enabled: true,
                audio: vec!["eng".to_string()],
                subtitles: Vec::new(),
            },
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
        )
        .unwrap();

        assert!(matches!(outcome, RedownloadOutcome::DryRun { .. }));
        search.assert();

        env::remove_var("sonarr_episode_id");
        env::remove_var("DIRECT_PLAY_NICE_SONARR_HISTORY_ID");
    }

    #[test]
    fn custom_format_policy_accepts_multi_audio_and_multi_sub_hints() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string(), "jpn".to_string()],
            subtitles: vec!["eng".to_string()],
        };
        let releases = vec![json!({
            "title":"candidate",
            "rejected": false,
            "customFormats":[{"name":"Anime-multi-audio"}, {"name":"anime-multi-sub"}],
            "customFormatScore": 600
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::RadarrMovie { movie_id: 1 },
            &req,
            ServarrLanguageCandidatePolicy::CustomFormat,
            false,
        )
        .is_some());
    }

    #[test]
    fn custom_format_or_title_policy_rejects_english_language_without_audio_hint() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let releases = vec![json!({
            "title": "Anime S01E01 1080p WEB-DL",
            "rejected": false,
            "languages": [{"name": "English"}]
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::SonarrEpisode { episode_id: 77 },
            &req,
            ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            false,
        )
        .is_none());
    }

    #[test]
    fn custom_format_or_title_policy_accepts_english_language_with_title_dub_hint() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let releases = vec![json!({
            "title": "Anime S01E01 1080p English Dub",
            "rejected": false,
            "languages": [{"name": "English"}]
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::SonarrEpisode { episode_id: 77 },
            &req,
            ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            false,
        )
        .is_some());
    }

    #[test]
    fn custom_format_or_title_policy_accepts_english_language_with_custom_format_dub_hint() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let releases = vec![json!({
            "title": "Anime S01E01 1080p WEB-DL",
            "rejected": false,
            "languages": [{"name": "English"}],
            "customFormats": [{"name": "English Dub"}]
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::SonarrEpisode { episode_id: 77 },
            &req,
            ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            false,
        )
        .is_some());
    }

    #[test]
    fn title_policy_accepts_dual_audio_multi_sub_tokens() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string(), "jpn".to_string()],
            subtitles: vec!["eng".to_string()],
        };
        let releases = vec![json!({
            "title":"Show S01E01 1080p Dual-Audio Multi-Subs",
            "rejected": false
        })];

        assert!(select_verified_release_for_target(
            &releases,
            Target::RadarrMovie { movie_id: 1 },
            &req,
            ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            false,
        )
        .is_some());
    }

    #[test]
    fn english_dub_hint_satisfies_only_an_english_only_requirement() {
        let select = |audio: &[&str], release: Value, policy: ServarrLanguageCandidatePolicy| {
            let req = LanguageRequirements {
                enabled: true,
                audio: audio.iter().map(|l| l.to_string()).collect(),
                subtitles: Vec::new(),
            };
            select_verified_release_for_target(
                &[release],
                Target::SonarrEpisode { episode_id: 1 },
                &req,
                policy,
                false,
            )
            .is_some()
        };
        let title_dub = json!({"title": "[GRP] Show - S04E02 [English Dub] [CR WEB-DL 1080p]", "rejected": false});
        let format_dub = json!({"title": "Show S04E02 1080p WEB-DL", "rejected": false, "customFormats": [{"name": "anime-dub"}]});
        let dual = json!({"title": "Show S04E02 1080p CR WEB-DL DUAL AAC2.0", "rejected": false});
        let title_or_format = ServarrLanguageCandidatePolicy::CustomFormatOrTitle;

        assert!(!select(&["eng", "jpn"], title_dub.clone(), title_or_format));
        assert!(!select(
            &["eng", "jpn"],
            format_dub.clone(),
            title_or_format
        ));
        assert!(!select(
            &["eng", "jpn"],
            title_dub.clone(),
            ServarrLanguageCandidatePolicy::TitleGuess
        ));
        assert!(select(&["eng", "jpn"], dual.clone(), title_or_format));
        assert!(select(&["eng"], title_dub, title_or_format));
        assert!(select(
            &["eng"],
            format_dub,
            ServarrLanguageCandidatePolicy::CustomFormat
        ));
        assert!(select(&["eng"], dual, title_or_format));
    }

    #[test]
    fn title_policy_accepts_bare_dual_tag() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let select = |title: &str| {
            select_verified_release_for_target(
                &[json!({ "title": title, "rejected": false })],
                Target::SonarrEpisode { episode_id: 1 },
                &req,
                ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
                false,
            )
            .is_some()
        };

        assert!(select("Show.S01E21.1080p.NF.WEB-DL.DUAL.AAC2.0.H.264-GRP"));
        assert!(select("[GRP] Show - 21 [1080p][DUAL]"));
        assert!(!select("Show.S01E21.1080p.NF.WEB-DL.AAC2.0.H.264-GRP"));
        assert!(!select("Show.S01E21.Dualism.1080p.WEB-DL.AAC2.0-GRP"));
    }

    #[test]
    fn selects_only_grabbable_release_with_required_audio_language() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let releases = vec![
            json!({"title":"bad", "rejected": true, "languages":[{"name":"English"}], "customFormatScore": 100}),
            json!({"title":"wrong language", "rejected": false, "languages":[{"name":"French"}], "customFormatScore": 200}),
            json!({"title":"good", "rejected": false, "languages":[{"name":"English"}], "customFormatScore": 10}),
        ];

        let selected = select_verified_release_for_target(
            &releases,
            Target::RadarrMovie { movie_id: 1 },
            &req,
            ServarrLanguageCandidatePolicy::Strict,
            false,
        )
        .unwrap();
        assert_eq!(release_title(selected).as_deref(), Some("good"));
    }

    #[test]
    fn prefer_non_torrent_selects_lower_scored_non_torrent_candidate() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        };
        let releases = vec![
            json!({
                "title":"torrent high score",
                "protocol":"torrent",
                "rejected": false,
                "languages":[{"name":"English"}],
                "customFormatScore": 1000
            }),
            json!({
                "title":"usenet lower score",
                "protocol":"usenet",
                "rejected": false,
                "languages":[{"name":"English"}],
                "customFormatScore": 10
            }),
        ];

        let selected = select_verified_release_for_target(
            &releases,
            Target::SonarrEpisode { episode_id: 77 },
            &req,
            ServarrLanguageCandidatePolicy::Strict,
            true,
        )
        .unwrap();
        assert_eq!(
            release_title(selected).as_deref(),
            Some("usenet lower score")
        );
    }

    #[test]
    fn rejects_subtitle_requirement_without_verified_subtitle_metadata() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: vec!["spa".to_string()],
        };
        let releases = vec![json!({"title":"ambiguous", "languages":[{"name":"English"}]})];
        assert!(select_verified_release_for_target(
            &releases,
            Target::RadarrMovie { movie_id: 1 },
            &req,
            ServarrLanguageCandidatePolicy::Strict,
            false,
        )
        .is_none());
    }

    #[test]
    fn accepts_subtitle_requirement_when_explicit_metadata_exists() {
        let req = LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: vec!["spa".to_string()],
        };
        let releases = vec![json!({
            "title":"explicit subtitles",
            "languages":[{"name":"English"}],
            "subtitleLanguages":[{"name":"Spanish"}]
        })];
        assert!(select_verified_release_for_target(
            &releases,
            Target::RadarrMovie { movie_id: 1 },
            &req,
            ServarrLanguageCandidatePolicy::Strict,
            false,
        )
        .is_some());
    }

    fn english_audio() -> LanguageRequirements {
        LanguageRequirements {
            enabled: true,
            audio: vec!["eng".to_string()],
            subtitles: Vec::new(),
        }
    }

    fn apply_options() -> RedownloadOptions {
        RedownloadOptions {
            dry_run: false,
            candidate_policy: ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
        }
    }

    fn multi_audio_release(title: &str, score: i64, info_hash: &str) -> Value {
        json!({
            "title": title,
            "rejected": false,
            "protocol": "torrent",
            "infoHash": info_hash,
            "mappedSeriesId": 1,
            "mappedEpisodeInfo": [{ "id": 77 }],
            "customFormatScore": score
        })
    }

    fn mock_sonarr_release_search(server: &mut mockito::Server, releases: Value) -> mockito::Mock {
        server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(releases.to_string())
            .create()
    }

    fn mock_sonarr_blocklist(server: &mut mockito::Server, records: Value) -> mockito::Mock {
        server
            .mock("GET", "/api/v3/blocklist")
            .match_query(Matcher::UrlEncoded("seriesIds".into(), "1".into()))
            .with_status(200)
            .with_body(json!({ "records": records }).to_string())
            .create()
    }

    fn mock_sonarr_episode_history(server: &mut mockito::Server, records: Value) -> mockito::Mock {
        server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "77".into()))
            .with_status(200)
            .with_body(json!({ "records": records }).to_string())
            .create()
    }

    fn mock_grab(server: &mut mockito::Server, title: &str, status: usize) -> mockito::Mock {
        server
            .mock("POST", "/api/v3/release")
            .match_body(Matcher::PartialJson(json!({ "title": title })))
            .with_status(status)
            .with_body("{}")
            .create()
    }

    fn mock_mark_failed(server: &mut mockito::Server, history_id: i64) -> mockito::Mock {
        server
            .mock(
                "POST",
                format!("/api/v3/history/failed/{history_id}").as_str(),
            )
            .with_status(200)
            .with_body("{}")
            .create()
    }

    fn import_and_grab_records() -> Value {
        json!([
            { "id": 1234, "eventType": "downloadFolderImported", "episodeId": 77, "downloadId": "ABC123" },
            { "id": 1200, "eventType": "grabbed", "episodeId": 77, "downloadId": "ABC123" }
        ])
    }

    #[test]
    fn sonarr_redownload_marks_grabbed_record_of_imported_download_failed() {
        let mut server = mockito::Server::new();
        let search = mock_sonarr_release_search(
            &mut server,
            json!([multi_audio_release("Show S01E01 Multi-Audio", 10, "aaa")]),
        );
        let blocklist = mock_sonarr_blocklist(&mut server, json!([]));
        // Read for the current release's titles and for the grab record.
        let history = mock_sonarr_episode_history(&mut server, import_and_grab_records()).expect(2);
        let grab = mock_grab(&mut server, "Show S01E01 Multi-Audio", 200);
        let mark_grab = mock_mark_failed(&mut server, 1200);
        let mark_import = mock_mark_failed(&mut server, 1234).expect(0);
        let client = test_client(IntegrationKind::Sonarr, server.url());

        let outcome = client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap();

        assert!(matches!(outcome, RedownloadOutcome::Grabbed { .. }));
        search.assert();
        blocklist.assert();
        history.assert();
        grab.assert();
        mark_grab.assert();
        mark_import.assert();
    }

    #[test]
    fn sonarr_redownload_looks_up_grab_by_download_id_when_not_in_episode_history() {
        let mut server = mockito::Server::new();
        let _search = mock_sonarr_release_search(
            &mut server,
            json!([multi_audio_release("Show S01E01 Multi-Audio", 10, "aaa")]),
        );
        let _blocklist = mock_sonarr_blocklist(&mut server, json!([]));
        let _history = mock_sonarr_episode_history(
            &mut server,
            json!([{ "id": 1234, "eventType": "downloadFolderImported", "downloadId": "ABC123" }]),
        );
        let by_download = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::AllOf(vec![
                Matcher::UrlEncoded("downloadId".into(), "ABC123".into()),
                Matcher::UrlEncoded("eventType".into(), "1".into()),
            ]))
            .with_status(200)
            .with_body(
                json!({ "records": [{ "id": 900, "eventType": "grabbed", "downloadId": "ABC123" }] })
                    .to_string(),
            )
            .create();
        let _grab = mock_grab(&mut server, "Show S01E01 Multi-Audio", 200);
        let mark_grab = mock_mark_failed(&mut server, 900);
        let client = test_client(IntegrationKind::Sonarr, server.url());

        client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap();

        by_download.assert();
        mark_grab.assert();
    }

    #[test]
    fn radarr_redownload_marks_grabbed_record_and_skips_blocklisted_release() {
        let mut server = mockito::Server::new();
        let search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("movieId".into(), "5".into()))
            .with_status(200)
            .with_body(
                json!([
                    { "title": "Movie.2020.Multi-Audio-GRP", "rejected": false, "customFormatScore": 50 },
                    { "title": "Movie 2020 Dual-Audio GRP2", "rejected": false, "customFormatScore": 10 }
                ])
                .to_string(),
            )
            .create();
        let blocklist = server
            .mock("GET", "/api/v3/blocklist/movie")
            .match_query(Matcher::UrlEncoded("movieId".into(), "5".into()))
            .with_status(200)
            .with_body(
                json!([{ "movieId": 5, "sourceTitle": "Movie 2020 Multi-Audio-GRP" }]).to_string(),
            )
            .create();
        let history = server
            .mock("GET", "/api/v3/history/movie")
            .match_query(Matcher::UrlEncoded("movieId".into(), "5".into()))
            .with_status(200)
            .with_body(
                json!([
                    { "id": 70, "eventType": "downloadFolderImported", "downloadId": "XYZ" },
                    { "id": 60, "eventType": "grabbed", "downloadId": "xyz" }
                ])
                .to_string(),
            )
            // Read for the current release's titles and for the grab record.
            .expect(2)
            .create();
        let skipped_grab = mock_grab(&mut server, "Movie.2020.Multi-Audio-GRP", 200).expect(0);
        let grab = mock_grab(&mut server, "Movie 2020 Dual-Audio GRP2", 200);
        let mark_grab = mock_mark_failed(&mut server, 60);
        let client = test_client(IntegrationKind::Radarr, server.url());

        let outcome = client
            .redownload_for_target_with_preference(
                Target::RadarrMovie { movie_id: 5 },
                HistoryToFail::Id(70),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap();

        assert_eq!(
            outcome,
            RedownloadOutcome::Grabbed {
                title: "Movie 2020 Dual-Audio GRP2".to_string()
            }
        );
        search.assert();
        blocklist.assert();
        history.assert();
        skipped_grab.assert();
        grab.assert();
        mark_grab.assert();
    }

    #[test]
    fn redownload_falls_back_to_given_history_id_without_grab_record() {
        let mut server = mockito::Server::new();
        let _search = mock_sonarr_release_search(
            &mut server,
            json!([multi_audio_release("Show S01E01 Multi-Audio", 10, "aaa")]),
        );
        let _blocklist = mock_sonarr_blocklist(&mut server, json!([]));
        let _history = mock_sonarr_episode_history(
            &mut server,
            json!([{ "id": 1234, "eventType": "downloadFolderImported" }]),
        );
        let _grab = mock_grab(&mut server, "Show S01E01 Multi-Audio", 200);
        let mark_import = mock_mark_failed(&mut server, 1234);
        let client = test_client(IntegrationKind::Sonarr, server.url());

        client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap();

        mark_import.assert();
    }

    #[test]
    fn redownload_tries_next_candidate_when_grab_fails() {
        let mut server = mockito::Server::new();
        let _search = mock_sonarr_release_search(
            &mut server,
            json!([
                multi_audio_release("Show S01E01 Multi-Audio A", 30, "aaa"),
                multi_audio_release("Show S01E01 Multi-Audio B", 20, "bbb")
            ]),
        );
        let _blocklist = mock_sonarr_blocklist(&mut server, json!([]));
        let _history = mock_sonarr_episode_history(&mut server, import_and_grab_records());
        let failed_grab = mock_grab(&mut server, "Show S01E01 Multi-Audio A", 500);
        let grab = mock_grab(&mut server, "Show S01E01 Multi-Audio B", 200);
        let mark_grab = mock_mark_failed(&mut server, 1200);
        let client = test_client(IntegrationKind::Sonarr, server.url());

        let outcome = client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap();

        assert_eq!(
            outcome,
            RedownloadOutcome::Grabbed {
                title: "Show S01E01 Multi-Audio B".to_string()
            }
        );
        failed_grab.assert();
        grab.assert();
        mark_grab.assert();
    }

    #[test]
    fn redownload_errors_without_marking_failed_when_every_grab_fails() {
        let mut server = mockito::Server::new();
        let releases = (0..5)
            .map(|idx| {
                multi_audio_release(&format!("Show S01E01 Multi-Audio {idx}"), 50 - idx, "h")
            })
            .collect::<Vec<_>>();
        let _search = mock_sonarr_release_search(&mut server, json!(releases));
        let _blocklist = mock_sonarr_blocklist(&mut server, json!([]));
        let grabs = server
            .mock("POST", "/api/v3/release")
            .with_status(500)
            .expect(SERVARR_MAX_GRAB_ATTEMPTS)
            .create();
        let mark = server
            .mock("POST", Matcher::Regex("^/api/v3/history/failed/".into()))
            .expect(0)
            .create();
        let client = test_client(IntegrationKind::Sonarr, server.url());

        let err = client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap_err();

        assert!(format!("{err:#}").contains("refused all 3 replacement candidates"));
        grabs.assert();
        mark.assert();
    }

    #[test]
    fn current_download_history_prefers_grabbed_record() {
        let _guard = env_lock();
        env::set_var("sonarr_download_id", "ABC123");
        let mut server = mockito::Server::new();
        let history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::UrlEncoded("downloadId".into(), "ABC123".into()))
            .with_status(200)
            .with_body(json!({ "records": import_and_grab_records() }).to_string())
            .create();
        let client = test_client(IntegrationKind::Sonarr, server.url());

        let id = client.find_current_history_id(IntegrationKind::Sonarr);

        env::remove_var("sonarr_download_id");
        assert_eq!(id.unwrap(), Some(1200));
        history.assert();
    }

    #[test]
    fn candidate_ranking_keeps_max_by_key_tie_order() {
        let releases = vec![
            json!({ "title": "first", "languages": [{"name": "English"}], "customFormatScore": 5 }),
            json!({ "title": "second", "languages": [{"name": "English"}], "customFormatScore": 5 }),
            json!({ "title": "low", "languages": [{"name": "English"}], "customFormatScore": 1 }),
        ];
        let titles = verified_release_candidates(
            &releases,
            Target::RadarrMovie { movie_id: 1 },
            &english_audio(),
            ServarrLanguageCandidatePolicy::Strict,
            false,
        )
        .into_iter()
        .map(|release| release_title(release).unwrap())
        .collect::<Vec<_>>();
        assert_eq!(titles, vec!["second", "first", "low"]);
    }

    const MULTI_TITLE: &str =
        "Show S02E04 REPACK 1080p CR WEB-DL MULTi AAC2.0 H.264-GRP (Alt Title, Multi-Audio, Multi-Subs)";
    const MULTI_VARIANT_TITLE: &str =
        "Show S02E04 REPACK 1080p CR WEB-DL MULTi AAC2.0 H.264-GRP (Alt Title, Multi-Audio, Multi-Subs) [h264]";
    const DUAL_TITLE: &str =
        "Show S02E04 REPACK 1080p CR WEB-DL DUAL AAC2.0 H.264-GRP (Alt Title, Dual-Audio, Multi-Subs)";

    #[test]
    fn blocklist_skip_matches_core_title() {
        let mut server = mockito::Server::new();
        let _blocklist = mock_sonarr_blocklist(
            &mut server,
            json!([{ "seriesId": 1, "episodeIds": [77], "sourceTitle": MULTI_TITLE }]),
        );
        let client = test_client(IntegrationKind::Sonarr, server.url());
        let _search = mock_sonarr_release_search(
            &mut server,
            json!([
                multi_audio_release(MULTI_VARIANT_TITLE, 40, "ddd"),
                multi_audio_release(DUAL_TITLE, 20, "bbb")
            ]),
        );

        let outcome = client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                RedownloadOptions {
                    dry_run: true,
                    ..apply_options()
                },
                false,
            )
            .unwrap();

        let RedownloadOutcome::DryRun { summary } = outcome else {
            panic!("expected dry-run outcome, got {outcome:?}");
        };
        assert!(summary.contains(DUAL_TITLE), "{summary}");
    }

    /// Gives this test thread its own pending-grab and no-candidate caches.
    fn use_temp_caches() -> tempfile::TempDir {
        let dir = tempfile::TempDir::new().unwrap();
        cache::use_test_cache_paths(
            dir.path().join("pending-grabs.json"),
            dir.path().join("no-candidates.json"),
        );
        dir
    }

    fn pending_grab(title: &str, age_secs: u64) -> PendingGrab {
        PendingGrab {
            kind: "Sonarr".to_string(),
            target_noun: "episode".to_string(),
            target_id: 77,
            release_title: title.to_string(),
            guid: Some("guid-multi".to_string()),
            download_id: None,
            grabbed_at_unix: current_unix_secs() - age_secs,
            requirements: english_audio(),
        }
    }

    #[test]
    fn superseded_queue_items_only_takes_later_downloads_of_this_episode_alone() {
        let mut grab = pending_grab("[Group] Show - 01 [Dual Audio]", 3_600);
        grab.download_id = Some("GRABBED".to_string());
        grab.grabbed_at_unix = iso_unix_secs("2026-12-27T08:00:00Z").unwrap();
        let mut records = Vec::new();
        let mut expected = Vec::new();
        let episode_sets: [&[i64]; 3] = [&[77], &[77, 78], &[78]];
        let added = [
            Some("2026-12-27T07:59:00Z"),
            Some("2026-12-27T08:01:00Z"),
            None,
        ];
        let download_ids = [Some("grabbed"), Some("OTHER"), None];
        let mut id = 0;
        for episodes in episode_sets {
            for added in added {
                for download_id in download_ids {
                    id += 1;
                    let mut item = json!({
                        "id": id,
                        "title": format!("item {id}"),
                        "episodeIds": episodes,
                    });
                    if let Some(added) = added {
                        item["added"] = json!(added);
                    }
                    if let Some(download_id) = download_id {
                        item["downloadId"] = json!(download_id);
                    }
                    if episodes == [77]
                        && added.and_then(iso_unix_secs) >= Some(grab.grabbed_at_unix)
                        && download_id != Some("grabbed")
                    {
                        expected.push(id);
                    }
                    records.push(item);
                }
            }
        }
        let target = Target::SonarrEpisode { episode_id: 77 };
        let selected: Vec<i64> = superseded_queue_items(&records, target, &grab)
            .into_iter()
            .map(|(id, _)| id)
            .collect();
        assert_eq!(selected, expected);
        assert_eq!(selected.len(), 2);
    }

    fn imported_grab_history(title: &str) -> Value {
        json!([
            { "id": 1234, "eventType": "downloadFolderImported", "episodeId": 77, "downloadId": "ABC123" },
            {
                "id": 1200,
                "eventType": "grabbed",
                "episodeId": 77,
                "downloadId": "ABC123",
                "sourceTitle": title,
                "data": { "guid": "guid-multi" }
            }
        ])
    }

    fn mock_sonarr_episode_file(server: &mut mockito::Server, audio: &str) -> Vec<mockito::Mock> {
        vec![
            server
                .mock("GET", "/api/v3/episode/77")
                .with_status(200)
                .with_body(json!({ "id": 77, "seriesId": 1, "episodeFileId": 555 }).to_string())
                .expect_at_least(1)
                .create(),
            server
                .mock("GET", "/api/v3/episodefile/555")
                .with_status(200)
                .with_body(
                    json!({
                        "id": 555,
                        "path": "/media/show-s02e04.mkv",
                        "mediaInfo": { "audioLanguages": audio, "subtitles": "eng" }
                    })
                    .to_string(),
                )
                .expect_at_least(1)
                .create(),
        ]
    }

    #[test]
    fn audit_grab_records_pending_grab() {
        let _caches = use_temp_caches();
        let mut server = mockito::Server::new();
        let _search = mock_sonarr_release_search(
            &mut server,
            json!([{
                "title": DUAL_TITLE,
                "guid": "guid-dual",
                "rejected": false,
                "mappedSeriesId": 1,
                "customFormatScore": 10
            }]),
        );
        let _blocklist = mock_sonarr_blocklist(&mut server, json!([]));
        let _history = mock_sonarr_episode_history(&mut server, import_and_grab_records());
        let _grab = mock_grab(&mut server, DUAL_TITLE, 200);
        let _mark = mock_mark_failed(&mut server, 1200);
        let client = test_client(IntegrationKind::Sonarr, server.url());

        client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap();

        let pending = cache::pending_grabs(IntegrationKind::Sonarr).unwrap();
        assert_eq!(pending.len(), 1);
        assert_eq!(pending[0].target_noun, "episode");
        assert_eq!(pending[0].target_id, 77);
        assert_eq!(pending[0].release_title, DUAL_TITLE);
        assert_eq!(pending[0].guid.as_deref(), Some("guid-dual"));
        assert_eq!(pending[0].requirements, english_audio());
    }

    #[test]
    fn compliant_import_drops_pending_grab_without_marking_failed() {
        let _caches = use_temp_caches();
        cache::record_pending_grab(pending_grab(MULTI_TITLE, 3_600)).unwrap();
        let mut server = mockito::Server::new();
        let _history = mock_sonarr_episode_history(&mut server, imported_grab_history(MULTI_TITLE));
        let _file = mock_sonarr_episode_file(&mut server, "jpn/eng");
        let mark = server
            .mock("POST", Matcher::Regex("^/api/v3/history/failed/".into()))
            .expect(0)
            .create();
        let client = test_client(IntegrationKind::Sonarr, server.url());
        let mut summary = AuditSummary::default();

        client.verify_pending_grabs(false, &UntaggedRetagOptions::default(), &mut summary);

        assert_eq!(summary.rejected_imports, 0);
        assert!(cache::pending_grabs(IntegrationKind::Sonarr)
            .unwrap()
            .is_empty());
        mark.assert();
    }

    #[test]
    fn pending_grab_is_kept_until_imported_and_dropped_once_expired() {
        let _caches = use_temp_caches();
        let mut waiting = pending_grab(MULTI_TITLE, 3_600);
        waiting.target_id = 77;
        let mut expired = pending_grab(DUAL_TITLE, PENDING_GRAB_MAX_AGE_SECS + 60);
        expired.target_id = 78;
        cache::record_pending_grab(waiting.clone()).unwrap();
        cache::record_pending_grab(expired).unwrap();
        let mut server = mockito::Server::new();
        // Grabbed but not imported yet.
        let waiting_history = mock_sonarr_episode_history(
            &mut server,
            json!([{
                "id": 1200,
                "eventType": "grabbed",
                "downloadId": "ABC123",
                "sourceTitle": MULTI_TITLE
            }]),
        );
        let expired_history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::UrlEncoded("episodeId".into(), "78".into()))
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();
        let client = test_client(IntegrationKind::Sonarr, server.url());
        let mut summary = AuditSummary::default();

        client.verify_pending_grabs(false, &UntaggedRetagOptions::default(), &mut summary);

        assert_eq!(
            cache::pending_grabs(IntegrationKind::Sonarr).unwrap(),
            vec![waiting]
        );
        waiting_history.assert();
        expired_history.assert();
    }

    #[test]
    fn dry_run_reports_non_compliant_import_but_changes_nothing() {
        let _caches = use_temp_caches();
        let grab = pending_grab(MULTI_TITLE, 3_600);
        cache::record_pending_grab(grab.clone()).unwrap();
        cache::record_no_candidate(
            IntegrationKind::Sonarr,
            "episode",
            77,
            &english_audio(),
            "no approved release",
        )
        .unwrap();
        let mut server = mockito::Server::new();
        let _history = mock_sonarr_episode_history(&mut server, imported_grab_history(MULTI_TITLE));
        let _file = mock_sonarr_episode_file(&mut server, "jpn/deu/fra");
        let mark = server.mock("POST", Matcher::Any).expect(0).create();
        let client = test_client(IntegrationKind::Sonarr, server.url());
        let mut summary = AuditSummary::default();

        client.verify_pending_grabs(true, &UntaggedRetagOptions::default(), &mut summary);

        assert_eq!(summary.rejected_imports, 0);
        assert_eq!(
            cache::pending_grabs(IntegrationKind::Sonarr).unwrap(),
            vec![grab]
        );
        assert!(cache::no_candidate_cooldown_remaining_days(
            IntegrationKind::Sonarr,
            "episode",
            77,
            &english_audio(),
            14,
            true,
        )
        .unwrap()
        .is_some());
        mark.assert();
    }

    #[test]
    fn non_compliant_import_is_blocklisted_and_searched_again_in_the_same_run() {
        let _caches = use_temp_caches();
        cache::record_pending_grab(pending_grab(MULTI_TITLE, 3_600)).unwrap();
        cache::record_no_candidate(
            IntegrationKind::Sonarr,
            "episode",
            77,
            &english_audio(),
            "no approved release",
        )
        .unwrap();
        let mut server = mockito::Server::new();
        let _queue = mock_empty_queue(&mut server);
        let _file = mock_sonarr_episode_file(&mut server, "jpn/deu/fra");
        let history = mock_sonarr_episode_history(&mut server, imported_grab_history(MULTI_TITLE))
            .expect_at_least(1);
        // Marked once by the post-import check; the replacement grab of the
        // same run resolves to the same record and does not mark it again.
        let mark = mock_mark_failed(&mut server, 1200).expect(1);
        let search = mock_sonarr_release_search(
            &mut server,
            json!([
                multi_audio_release(MULTI_VARIANT_TITLE, 40, "ddd"),
                multi_audio_release(DUAL_TITLE, 20, "bbb")
            ]),
        );
        let blocklist = mock_sonarr_blocklist(
            &mut server,
            json!([{ "seriesId": 1, "episodeIds": [77], "sourceTitle": MULTI_TITLE }]),
        );
        let variant_grab = mock_grab(&mut server, MULTI_VARIANT_TITLE, 200).expect(0);
        let grab = mock_grab(&mut server, DUAL_TITLE, 200);

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &english_audio(),
            apply_options(),
            AuditOptions {
                scope: ServarrLanguageAuditScope::Inventory,
                no_candidate_cooldown_days: 14,
                episode_ids: vec![77],
                ..AuditOptions::default()
            },
        )
        .unwrap();

        assert_eq!(summary.rejected_imports, 1);
        assert_eq!(summary.skipped_no_candidate_cooldown, 0);
        assert_eq!(summary.searched, 1);
        assert_eq!(summary.grabbed, 1);
        assert_eq!(summary.errors, 0);
        history.assert();
        mark.assert();
        search.assert();
        blocklist.assert();
        variant_grab.assert();
        grab.assert();
        let pending = cache::pending_grabs(IntegrationKind::Sonarr).unwrap();
        assert_eq!(pending.len(), 1);
        assert_eq!(pending[0].release_title, DUAL_TITLE);
        assert_eq!(
            cache::no_candidate_cooldown_remaining_days(
                IntegrationKind::Sonarr,
                "episode",
                77,
                &english_audio(),
                14,
                true,
            )
            .unwrap(),
            None
        );
    }

    #[test]
    fn iso_unix_secs_parses_arr_timestamps() {
        assert_eq!(iso_unix_secs("1970-01-02T00:00:01Z"), Some(86_401));
        assert_eq!(
            iso_unix_secs("2026-11-07T06:12:34.1234567Z"),
            Some(1_794_031_954)
        );
        assert_eq!(iso_unix_secs("not a date"), None);
    }

    const MULTI_DOTTED_TITLE: &str = "Show.S02E04.REPACK.1080p.CR.WEB-DL.MULTi.AAC2.0.H.264-GRP";

    fn current_release_history() -> Value {
        json!([
            {
                "id": 1234,
                "eventType": "downloadFolderImported",
                "episodeId": 77,
                "downloadId": "ABC123",
                "sourceTitle": MULTI_TITLE
            },
            {
                "id": 1200,
                "eventType": "grabbed",
                "episodeId": 77,
                "downloadId": "ABC123",
                "sourceTitle": MULTI_DOTTED_TITLE
            }
        ])
    }

    fn current_release_candidates() -> Value {
        let mut dotted = multi_audio_release(MULTI_DOTTED_TITLE, 35, "eee");
        dotted["customFormats"] = json!([{ "name": "Multi-Audio" }]);
        json!([
            multi_audio_release(MULTI_VARIANT_TITLE, 40, "ddd"),
            dotted,
            multi_audio_release(DUAL_TITLE, 20, "bbb")
        ])
    }

    #[test]
    fn redownload_skips_candidates_that_are_the_current_release() {
        let mut server = mockito::Server::new();
        let _search = mock_sonarr_release_search(&mut server, current_release_candidates());
        let _blocklist = mock_sonarr_blocklist(&mut server, json!([]));
        let _history = mock_sonarr_episode_history(&mut server, current_release_history());
        let variant_grab = mock_grab(&mut server, MULTI_VARIANT_TITLE, 200).expect(0);
        let dotted_grab = mock_grab(&mut server, MULTI_DOTTED_TITLE, 200).expect(0);
        let grab = mock_grab(&mut server, DUAL_TITLE, 200);
        let mark = mock_mark_failed(&mut server, 1200);
        let client = test_client(IntegrationKind::Sonarr, server.url());

        let outcome = client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap();

        assert_eq!(
            outcome,
            RedownloadOutcome::Grabbed {
                title: DUAL_TITLE.to_string()
            }
        );
        variant_grab.assert();
        dotted_grab.assert();
        grab.assert();
        mark.assert();
    }

    #[test]
    fn dry_run_skips_candidates_that_are_the_current_release() {
        let mut server = mockito::Server::new();
        let _search = mock_sonarr_release_search(&mut server, current_release_candidates());
        let _blocklist = mock_sonarr_blocklist(&mut server, json!([]));
        let _history = mock_sonarr_episode_history(&mut server, current_release_history());
        let posts = server.mock("POST", Matcher::Any).expect(0).create();
        let client = test_client(IntegrationKind::Sonarr, server.url());

        let outcome = client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                RedownloadOptions {
                    dry_run: true,
                    ..apply_options()
                },
                false,
            )
            .unwrap();

        let RedownloadOutcome::DryRun { summary } = outcome else {
            panic!("expected dry-run outcome, got {outcome:?}");
        };
        assert!(summary.contains(DUAL_TITLE), "{summary}");
        posts.assert();
    }

    #[test]
    fn radarr_skips_candidate_matching_current_file_scene_name() {
        let mut server = mockito::Server::new();
        let _search = server
            .mock("GET", "/api/v3/release")
            .match_query(Matcher::UrlEncoded("movieId".into(), "5".into()))
            .with_status(200)
            .with_body(
                json!([
                    { "title": "Movie 2020 MULTi-GRP (Multi-Audio) [h264]", "rejected": false, "customFormatScore": 50 },
                    { "title": "Movie 2020 DUAL-GRP (Dual-Audio)", "rejected": false, "customFormatScore": 10 }
                ])
                .to_string(),
            )
            .create();
        let _blocklist = server
            .mock("GET", "/api/v3/blocklist/movie")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body("[]")
            .create();
        let _history = server
            .mock("GET", "/api/v3/history/movie")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body("[]")
            .create();
        let movie = server
            .mock("GET", "/api/v3/movie/5")
            .with_status(200)
            .with_body(json!({ "id": 5, "movieFileId": 9 }).to_string())
            .create();
        let movie_file = server
            .mock("GET", "/api/v3/moviefile/9")
            .with_status(200)
            .with_body(json!({ "id": 9, "sceneName": "Movie.2020.MULTi-GRP" }).to_string())
            .create();
        let client = test_client(IntegrationKind::Radarr, server.url());

        let outcome = client
            .redownload_for_target_with_preference(
                Target::RadarrMovie { movie_id: 5 },
                HistoryToFail::Id(70),
                &english_audio(),
                RedownloadOptions {
                    dry_run: true,
                    ..apply_options()
                },
                false,
            )
            .unwrap();

        let RedownloadOutcome::DryRun { summary } = outcome else {
            panic!("expected dry-run outcome, got {outcome:?}");
        };
        assert!(summary.contains("Movie 2020 DUAL-GRP"), "{summary}");
        movie.assert();
        movie_file.assert();
    }

    #[test]
    fn no_candidate_reason_counts_current_release_skips() {
        let mut server = mockito::Server::new();
        let _search = mock_sonarr_release_search(
            &mut server,
            json!([multi_audio_release(MULTI_VARIANT_TITLE, 40, "ddd")]),
        );
        let _history = mock_sonarr_episode_history(&mut server, current_release_history());
        let client = test_client(IntegrationKind::Sonarr, server.url());

        let outcome = client
            .redownload_for_target_with_preference(
                Target::SonarrEpisode { episode_id: 77 },
                HistoryToFail::Id(1234),
                &english_audio(),
                apply_options(),
                false,
            )
            .unwrap();

        let RedownloadOutcome::NoVerifiedRelease { reason } = outcome else {
            panic!("expected no verified release, got {outcome:?}");
        };
        assert!(
            reason.contains("1 same release as the current file"),
            "{reason}"
        );
    }

    /// A stubbed probe result: path, audio languages, subtitle languages.
    type ProbedDownload = (PathBuf, Vec<String>, Vec<String>);

    thread_local! {
        /// Stream languages the pending-download probe reports in this test
        /// thread, by path; other paths are probed for real.
        static PROBED_DOWNLOADS: RefCell<Vec<ProbedDownload>> = const { RefCell::new(Vec::new()) };
    }

    pub(super) fn stubbed_probe(
        path: &Path,
        requirements: &LanguageRequirements,
    ) -> Option<LanguageCheckReport> {
        PROBED_DOWNLOADS.with(|probed| {
            probed
                .borrow()
                .iter()
                .find(|(probed_path, _, _)| probed_path == path)
                .map(|(_, audio, subtitles)| {
                    report_from_present(audio.clone(), subtitles.clone(), requirements)
                })
        })
    }

    fn stub_probe(path: &str, audio: &[&str], subtitles: &[&str]) {
        PROBED_DOWNLOADS.with(|probed| {
            probed.borrow_mut().push((
                PathBuf::from(path),
                audio.iter().map(|lang| lang.to_string()).collect(),
                subtitles.iter().map(|lang| lang.to_string()).collect(),
            ))
        });
    }

    /// Runs a Sonarr audit over one pending download whose manual-import item
    /// reports `item_languages`, expecting `imports` ManualImport commands.
    fn run_sonarr_probe_force_import(
        item_languages: Value,
        queue_output_path: Option<&str>,
        dry_run: bool,
        imports: usize,
    ) -> AuditSummary {
        let mut server = mockito::Server::new();
        let mut queue_item = sonarr_pending_queue_item();
        queue_item["title"] = json!("Show.S01E01.1080p.WEB-DL.MULTi.AAC2.0.H.264.MSubs-GRP");
        if let Some(path) = queue_output_path {
            queue_item["outputPath"] = json!(path);
        }
        let _queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [queue_item] }).to_string())
            .create();
        let _current_file = server
            .mock("GET", "/api/v3/episodefile/555")
            .with_status(200)
            .with_body(
                json!({
                    "id": 555,
                    "path": "/shows/current.mkv",
                    "mediaInfo": { "audioLanguages": "jpn", "subtitles": "eng" }
                })
                .to_string(),
            )
            .create();
        let _history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();
        let _series = mock_sonarr_series_lookup(&mut server, "Example Show");
        let _manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/show-s01e01.mkv",
                    "episodes": [{"id": 77}],
                    "series": {"id": 1},
                    "languages": item_languages
                }])
                .to_string(),
            )
            .create();
        let import_command = server
            .mock("POST", "/api/v3/command")
            .match_body(Matcher::PartialJson(json!({"name": "ManualImport"})))
            .with_status(201)
            .with_body(json!({"id": 9, "status": "queued"}).to_string())
            .expect(imports)
            .create();
        let _command_status = server
            .mock("GET", "/api/v3/command/9")
            .with_status(200)
            .with_body(json!({"id": 9, "status": "completed"}).to_string())
            .create();
        let _episode = server
            .mock("GET", "/api/v3/episode/77")
            .with_status(200)
            .with_body(json!({"id": 77, "seriesId": 1, "episodeFileId": 556}).to_string())
            .create();
        let _delete_queue = server
            .mock("DELETE", "/api/v3/queue/321")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body("{}")
            .create();

        let summary = run_sonarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &language_requirements(),
            RedownloadOptions {
                dry_run,
                candidate_policy: ServarrLanguageCandidatePolicy::CustomFormatOrTitle,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                ..AuditOptions::default()
            },
        )
        .unwrap();
        import_command.assert();
        summary
    }

    #[test]
    fn force_import_follows_downloaded_file_with_required_languages() {
        stub_probe("/downloads/show-s01e01.mkv", &["eng", "jpn"], &["eng"]);

        let summary = run_sonarr_probe_force_import(json!([{"name": "Japanese"}]), None, false, 1);

        assert_eq!(summary.grabbed, 1);
        assert_eq!(summary.errors, 0);
    }

    #[test]
    fn force_import_skips_downloaded_file_missing_required_languages() {
        stub_probe("/downloads/show-s01e01.mkv", &["jpn"], &["eng"]);

        let summary = run_sonarr_probe_force_import(
            json!([{"name": "English"}, {"name": "Japanese"}]),
            None,
            false,
            0,
        );

        assert_eq!(summary.grabbed, 0);
        assert_eq!(summary.missing, 0);
    }

    #[test]
    fn force_import_probes_queue_output_path_when_item_path_is_unreadable() {
        stub_probe(
            "/downloads/complete/show-s01e01.mkv",
            &["eng", "jpn"],
            &["eng"],
        );

        let summary = run_sonarr_probe_force_import(
            json!([{"name": "Japanese"}]),
            Some("/downloads/complete/show-s01e01.mkv"),
            false,
            1,
        );

        assert_eq!(summary.grabbed, 1);
    }

    #[test]
    fn force_import_falls_back_to_release_evidence_when_file_is_unreadable() {
        let weak = run_sonarr_probe_force_import(json!([{"name": "Japanese"}]), None, false, 0);
        assert_eq!(weak.grabbed, 0);

        let strong = run_sonarr_probe_force_import(
            json!([{"name": "English"}, {"name": "Japanese"}]),
            None,
            false,
            1,
        );
        assert_eq!(strong.grabbed, 1);
    }

    #[test]
    fn force_import_dry_run_reports_probed_decision_without_importing() {
        stub_probe("/downloads/show-s01e01.mkv", &["eng", "jpn"], &["eng"]);

        let summary = run_sonarr_probe_force_import(json!([{"name": "Japanese"}]), None, true, 0);

        assert_eq!(summary.dry_run, 1);
        assert_eq!(summary.grabbed, 0);
    }

    #[test]
    fn radarr_force_import_follows_downloaded_file() {
        stub_probe("/downloads/movie.mkv", &["jpn"], &["eng"]);
        let mut server = mockito::Server::new();
        let _queue = server
            .mock("GET", "/api/v3/queue")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [radarr_pending_queue_item()] }).to_string())
            .create();
        let _manual = server
            .mock("GET", "/api/v3/manualimport")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(
                json!([{
                    "path": "/downloads/movie.mkv",
                    "languages": [{"name":"English"}, {"name":"Japanese"}],
                    "subtitleLanguages": [{"name":"English"}]
                }])
                .to_string(),
            )
            .create();
        let _history = server
            .mock("GET", "/api/v3/history")
            .match_query(Matcher::Any)
            .with_status(200)
            .with_body(json!({ "records": [] }).to_string())
            .create();

        let summary = run_radarr_language_audit(
            &ApiSettings {
                url: Some(server.url()),
                api_key: Some("test-key".to_string()),
            },
            &radarr_requirements(),
            RedownloadOptions {
                dry_run: true,
                candidate_policy: ServarrLanguageCandidatePolicy::Strict,
            },
            AuditOptions {
                scope: ServarrLanguageAuditScope::History,
                ..AuditOptions::default()
            },
        )
        .unwrap();

        assert_eq!(summary.dry_run, 0);
        assert_eq!(summary.missing, 0);
    }
}
