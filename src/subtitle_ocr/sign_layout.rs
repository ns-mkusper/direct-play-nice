//! Separates on-screen signs from dialogue in PGS OCR output.
//!
//! The PGS line route attaches the positioned objects of each display set to
//! its cue. This pass classifies each object as dialogue or sign, emits signs
//! as their own cues with their own timing (merging a sign that stays on
//! screen across several display sets into one cue), and keeps dialogue cues
//! free of sign text.
//!
//! Overlapping cues are fine in an SRT sidecar, but an MP4 `mov_text` track
//! shows one sample at a time. [`flatten_for_mux`] therefore slices the
//! timeline at every cue boundary and shows any active signs above the
//! dialogue for the duration of each slice.

use super::{CueKind, CueObject, SubtitleCue};
use log::debug;

/// Gap (ms) under which two appearances of the same sign count as one.
const SIGN_JOIN_GAP_MS: i64 = 50;

fn median(values: &mut [f32]) -> Option<f32> {
    if values.is_empty() {
        return None;
    }
    values.sort_by(|a, b| a.total_cmp(b));
    Some(values[values.len() / 2])
}

/// Typical dialogue style: the median line height and fill colour of upright
/// objects in the bottom band of the screen (else of all upright objects).
struct DialogueStyle {
    height: f32,
    fill: Option<(u8, u8, u8)>,
}

fn in_bottom_band(o: &CueObject) -> bool {
    o.bbox.3 as f32 >= 0.7 * o.canvas.1 as f32
}

fn dialogue_style(objects: &[&CueObject]) -> Option<DialogueStyle> {
    let bottom: Vec<&&CueObject> = objects
        .iter()
        .filter(|o| !o.rotated && in_bottom_band(o))
        .collect();
    let pool: Vec<&&CueObject> = if bottom.is_empty() {
        objects.iter().filter(|o| !o.rotated).collect()
    } else {
        bottom
    };
    let mut heights: Vec<f32> = pool.iter().map(|o| o.line_height).collect();
    let height = median(&mut heights)?;
    // Most frequent fill colour (coarsely quantized) among those objects.
    type Rgb = (u8, u8, u8);
    let mut counts: std::collections::HashMap<Rgb, (usize, Rgb)> = std::collections::HashMap::new();
    for o in &pool {
        if let Some(f) = o.fill {
            let key = (f.0 / 32, f.1 / 32, f.2 / 32);
            counts.entry(key).or_insert((0, f)).0 += 1;
        }
    }
    let fill = counts.values().max_by_key(|v| v.0).map(|v| v.1);
    Some(DialogueStyle { height, fill })
}

fn colour_matches(a: Option<(u8, u8, u8)>, b: Option<(u8, u8, u8)>) -> bool {
    match (a, b) {
        (Some(a), Some(b)) => {
            let d = |x: u8, y: u8| (f32::from(x) - f32::from(y)).powi(2);
            (d(a.0, b.0) + d(a.1, b.1) + d(a.2, b.2)).sqrt() <= 60.0
        }
        _ => false,
    }
}

fn is_dialogue(object: &CueObject, style: &DialogueStyle) -> bool {
    let (w, h) = (object.canvas.0 as f32, object.canvas.1 as f32);
    let (left, top, right) = (
        object.bbox.0 as f32,
        object.bbox.1 as f32,
        object.bbox.2 as f32,
    );
    let centred = ((left + right) / 2.0 - w / 2.0).abs() <= 0.12 * w;
    let sized =
        object.line_height >= 0.6 * style.height && object.line_height <= 1.6 * style.height;
    if object.rotated || !centred || !sized {
        return false;
    }
    if in_bottom_band(object) {
        return true;
    }
    // Dialogue moved to the top of the screen keeps the dialogue colour; signs
    // there usually do not.
    top <= 0.2 * h && colour_matches(object.fill, style.fill)
}

fn object_text(object: &CueObject) -> String {
    object.lines.join("\n")
}

/// Splits cues that carry PGS objects into dialogue and sign cues.
/// Cues without objects are left unchanged.
pub(super) fn apply_sign_layout(cues: &mut Vec<SubtitleCue>) {
    let objects: Vec<&CueObject> = cues.iter().flat_map(|c| c.objects.iter()).collect();
    let Some(style) = dialogue_style(&objects) else {
        return;
    };
    let mut out: Vec<SubtitleCue> = Vec::with_capacity(cues.len());
    let mut signs: Vec<SubtitleCue> = Vec::new();
    for cue in cues.drain(..) {
        if cue.objects.is_empty() {
            out.push(cue);
            continue;
        }
        let mut dialogue: Vec<&CueObject> = Vec::new();
        for object in &cue.objects {
            debug!(
                "sign layout at {} ms: {:?} bbox={:?} h={:.1} rotated={} dialogue={}",
                cue.start_ms,
                object.lines,
                object.bbox,
                object.line_height,
                object.rotated,
                is_dialogue(object, &style)
            );
            if is_dialogue(object, &style) {
                dialogue.push(object);
            } else if !object.lines.is_empty() {
                signs.push(SubtitleCue {
                    start_ms: cue.start_ms,
                    end_ms: cue.end_ms,
                    text: object_text(object),
                    kind: CueKind::Sign,
                    objects: vec![object.clone()],
                });
            }
        }
        dialogue.sort_by_key(|o| (o.bbox.1, o.bbox.0));
        let text = dialogue
            .iter()
            .map(|o| object_text(o))
            .collect::<Vec<_>>()
            .join("\n");
        if !text.is_empty() {
            out.push(SubtitleCue {
                start_ms: cue.start_ms,
                end_ms: cue.end_ms,
                text,
                kind: CueKind::Dialogue,
                objects: Vec::new(),
            });
        }
    }
    // One cue per continuous appearance of a sign.
    signs.sort_by(|a, b| a.text.cmp(&b.text).then(a.start_ms.cmp(&b.start_ms)));
    let mut merged: Vec<SubtitleCue> = Vec::new();
    for sign in signs {
        match merged.last_mut() {
            Some(last)
                if last.text == sign.text && sign.start_ms <= last.end_ms + SIGN_JOIN_GAP_MS =>
            {
                last.end_ms = last.end_ms.max(sign.end_ms);
            }
            _ => merged.push(sign),
        }
    }
    out.extend(merged);
    out.sort_by_key(|c| (c.start_ms, c.kind == CueKind::Dialogue));
    *cues = out;
}

/// Whether any cue is a sign (only then do mux and sidecar outputs differ).
pub(super) fn has_signs(cues: &[SubtitleCue]) -> bool {
    cues.iter().any(|c| c.kind == CueKind::Sign)
}

fn sign_order(cue: &SubtitleCue) -> (i32, i64) {
    (cue.objects.first().map_or(0, |o| o.bbox.1), cue.start_ms)
}

/// Produces non-overlapping cues for a single-sample-at-a-time track: each
/// slice shows active signs (top to bottom) above the active dialogue.
pub(super) fn flatten_for_mux(cues: &[SubtitleCue]) -> Vec<SubtitleCue> {
    if !has_signs(cues) {
        return cues.to_vec();
    }
    let mut bounds: Vec<i64> = cues.iter().flat_map(|c| [c.start_ms, c.end_ms]).collect();
    bounds.sort_unstable();
    bounds.dedup();
    let mut out: Vec<SubtitleCue> = Vec::new();
    for pair in bounds.windows(2) {
        let (a, b) = (pair[0], pair[1]);
        let mut signs: Vec<&SubtitleCue> = cues
            .iter()
            .filter(|c| c.kind == CueKind::Sign && c.start_ms <= a && c.end_ms >= b)
            .collect();
        signs.sort_by_key(|c| sign_order(c));
        let mut dialogue: Vec<&SubtitleCue> = cues
            .iter()
            .filter(|c| c.kind == CueKind::Dialogue && c.start_ms <= a && c.end_ms >= b)
            .collect();
        dialogue.sort_by_key(|c| c.start_ms);
        let text = signs
            .iter()
            .chain(dialogue.iter())
            .map(|c| c.text.as_str())
            .filter(|t| !t.is_empty())
            .collect::<Vec<_>>()
            .join("\n");
        if text.is_empty() {
            continue;
        }
        match out.last_mut() {
            Some(last) if last.end_ms == a && last.text == text => last.end_ms = b,
            _ => out.push(SubtitleCue {
                start_ms: a,
                end_ms: b,
                text,
                kind: CueKind::Dialogue,
                objects: Vec::new(),
            }),
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn object(lines: &[&str], bbox: (i32, i32, i32, i32), h: f32) -> CueObject {
        CueObject {
            lines: lines.iter().map(|s| s.to_string()).collect(),
            bbox,
            line_height: h,
            rotated: false,
            canvas: (1920, 1080),
            fill: Some((255, 255, 0)),
        }
    }

    fn cue(start: i64, end: i64, objects: Vec<CueObject>) -> SubtitleCue {
        SubtitleCue {
            start_ms: start,
            end_ms: end,
            text: String::new(),
            kind: CueKind::Dialogue,
            objects,
        }
    }

    #[test]
    fn persistent_sign_becomes_one_cue_and_leaves_dialogue_clean() {
        let menu = object(&["Ice Cream", "Snow Cones"], (900, 20, 1600, 300), 30.0);
        let mut cues = vec![
            cue(
                1000,
                2000,
                vec![
                    object(&["Nobuko"], (850, 960, 1070, 1020), 45.0),
                    menu.clone(),
                ],
            ),
            cue(
                2000,
                3500,
                vec![
                    object(&["Are you fired up?"], (720, 960, 1200, 1030), 45.0),
                    menu.clone(),
                ],
            ),
            cue(
                3500,
                4000,
                vec![object(&["Fired up?"], (830, 960, 1090, 1030), 45.0), menu],
            ),
        ];
        apply_sign_layout(&mut cues);
        let signs: Vec<_> = cues.iter().filter(|c| c.kind == CueKind::Sign).collect();
        assert_eq!(signs.len(), 1);
        assert_eq!((signs[0].start_ms, signs[0].end_ms), (1000, 4000));
        let dialogue: Vec<_> = cues
            .iter()
            .filter(|c| c.kind == CueKind::Dialogue)
            .map(|c| c.text.as_str())
            .collect();
        assert_eq!(dialogue, ["Nobuko", "Are you fired up?", "Fired up?"]);

        let flat = flatten_for_mux(&cues);
        assert_eq!(flat.len(), 3);
        assert_eq!(flat[1].text, "Ice Cream\nSnow Cones\nAre you fired up?");
        assert!(flat.windows(2).all(|w| w[0].end_ms <= w[1].start_ms));
    }

    #[test]
    fn rotated_objects_are_signs() {
        let mut rotated = object(&["HELP"], (800, 700, 1100, 1000), 45.0);
        rotated.rotated = true;
        let mut cues = vec![cue(
            0,
            1000,
            vec![object(&["Hi."], (900, 960, 1000, 1030), 45.0), rotated],
        )];
        apply_sign_layout(&mut cues);
        assert_eq!(cues.iter().filter(|c| c.kind == CueKind::Sign).count(), 1);
    }

    #[test]
    fn cues_without_objects_pass_through() {
        let mut cues = vec![SubtitleCue {
            start_ms: 0,
            end_ms: 10,
            text: "x".into(),
            ..Default::default()
        }];
        apply_sign_layout(&mut cues);
        assert_eq!(cues.len(), 1);
        assert_eq!(flatten_for_mux(&cues).len(), 1);
    }
}
