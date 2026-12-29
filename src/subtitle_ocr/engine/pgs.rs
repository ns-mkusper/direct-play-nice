//! PGS object recognition backed by audited whole-line recognizers.
//!
//! English uses the PP-OCRv5 English recognizer and other Latin-script
//! languages the PP-OCRv5 Latin recognizer. Results are cached per worker by
//! object bitmap, so repeated openings, endings and persistent signs are
//! recognized once and come out identical every time.

use anyhow::Result;
use image::{GrayImage, RgbImage};
use log::{info, warn};
use std::collections::HashMap;
use std::path::Path;

use super::converters::OcrRecProfile;
use super::whole_line::ExperimentalLineRecognizer;
use crate::subtitle_ocr::pgs_lines::{self, PgsLine, RgbaBitmap};

/// Upper bound on cached objects per worker (a feature film has a few thousand).
const MAX_CACHE_ENTRIES: usize = 20_000;

/// Whether the PGS line pipeline is enabled (`DPN_OCR_PGS_LINES=off` disables it).
pub(in crate::subtitle_ocr) fn pgs_lines_enabled() -> bool {
    !matches!(
        std::env::var("DPN_OCR_PGS_LINES")
            .unwrap_or_default()
            .trim()
            .to_ascii_lowercase()
            .as_str(),
        "0" | "off" | "false"
    )
}

#[derive(Default)]
pub(in crate::subtitle_ocr) struct PgsObjectOcr {
    english: Option<ExperimentalLineRecognizer>,
    latin: Option<ExperimentalLineRecognizer>,
    cache: HashMap<([u8; 32], bool), Vec<PgsLine>>,
}

impl PgsObjectOcr {
    /// Loads the audited recognizers available in `model_dir`. Missing models
    /// leave the corresponding profile on the existing detector route.
    pub(in crate::subtitle_ocr) fn load(model_dir: &Path, latin_rec: Option<&Path>) -> Self {
        if !pgs_lines_enabled() {
            info!("PGS line OCR disabled by DPN_OCR_PGS_LINES.");
            return Self::default();
        }
        let english =
            match super::models::ensure_pgs_english_rec_model(model_dir).and_then(|path| {
                super::whole_line::read_audited_model_for_profile(&path, OcrRecProfile::English)
            }) {
                Ok(bytes) => Some(ExperimentalLineRecognizer::new(bytes)),
                Err(err) => {
                    warn!(
                    "PGS line OCR unavailable for English (PP-OCRv5 English recognizer): {err:#}"
                );
                    None
                }
            };
        let latin = latin_rec.and_then(|path| {
            match super::whole_line::read_audited_model_for_profile(path, OcrRecProfile::Latin) {
                Ok(bytes) => Some(ExperimentalLineRecognizer::new(bytes)),
                Err(err) => {
                    info!("PGS line OCR unavailable for Latin-script languages: {err:#}");
                    None
                }
            }
        });
        Self {
            english,
            latin,
            cache: HashMap::new(),
        }
    }

    pub(in crate::subtitle_ocr) fn supports(&self, profile: OcrRecProfile) -> bool {
        match profile {
            OcrRecProfile::English => self.english.is_some(),
            OcrRecProfile::Latin => self.latin.is_some(),
            _ => false,
        }
    }

    /// Recognizes one object, or `None` when this profile has no recognizer.
    pub(in crate::subtitle_ocr) fn recognize(
        &mut self,
        bitmap: &RgbaBitmap,
        profile: OcrRecProfile,
    ) -> Result<Option<Vec<PgsLine>>> {
        let english = profile == OcrRecProfile::English;
        let key = (bitmap.content_hash(), english);
        if let Some(hit) = self.cache.get(&key) {
            return Ok(Some(hit.clone()));
        }
        let recognizer = match profile {
            OcrRecProfile::English => self.english.as_mut(),
            OcrRecProfile::Latin => self.latin.as_mut(),
            _ => None,
        };
        let Some(recognizer) = recognizer else {
            return Ok(None);
        };
        let mut rec = |crop: &GrayImage, stretch: f32| -> Result<(String, f32)> {
            let rgb: RgbImage = image::DynamicImage::ImageLuma8(crop.clone()).to_rgb8();
            let line = recognizer.recognize_stretched(&rgb, stretch)?;
            Ok((line.text, line.score.unwrap_or(0.0)))
        };
        let lines = pgs_lines::ocr_object(bitmap, english, &mut rec)?;
        if self.cache.len() >= MAX_CACHE_ENTRIES {
            self.cache.clear();
        }
        self.cache.insert(key, lines.clone());
        Ok(Some(lines))
    }
}
