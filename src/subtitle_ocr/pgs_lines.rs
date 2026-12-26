//! Line-oriented OCR for PGS composition objects.
//!
//! Each PGS composition object is recognized on its own. The object is
//! rendered to an ink image, split into text lines by grouping connected
//! glyph components, and each line is cut out with only its own pixels and
//! recognized in one pass. Punctuation that CTC decoding tends to collapse
//! (ellipses) is restored from the dot components found in the line.
//!
//! The module is pure image processing. Recognition is supplied by the caller
//! as a closure, so everything here is testable without OCR models.

use anyhow::Result;
use image::{GrayImage, Luma};
use std::collections::HashMap;

/// Ink threshold separating glyph pixels from background (0..=255 ink scale).
const INK_THRESHOLD: u8 = 96;
/// White margin added around each line crop before upscaling.
const LINE_PAD: u32 = 6;
/// Upscale factor applied to line crops before recognition.
const LINE_SCALE: u32 = 2;
/// Horizontal stretch used for the second recognition pass. Stretching helps
/// CTC keep repeated letters ("ll", "ii") that otherwise share output frames.
const ENSEMBLE_STRETCH: f32 = 1.25;
/// Gap between components (in line heights) that splits one row into segments.
const WORD_GAP_FACTOR: f32 = 2.2;
/// Largest object side accepted (PGS objects are at most the video frame).
const MAX_OBJECT_SIDE: usize = 4096;

/// An RGBA bitmap of one composition object.
#[derive(Clone)]
pub(super) struct RgbaBitmap {
    pub(super) width: usize,
    pub(super) height: usize,
    pub(super) pixels: Vec<[u8; 4]>,
}

impl RgbaBitmap {
    fn alpha(&self, x: usize, y: usize) -> u8 {
        self.pixels[y * self.width + x][3]
    }

    /// Typical text fill colour: the median of the brighter opaque pixels.
    pub(super) fn fill_color(&self) -> Option<(u8, u8, u8)> {
        let solid: Vec<[u8; 4]> = self.pixels.iter().copied().filter(|p| p[3] > 200).collect();
        if solid.is_empty() {
            return None;
        }
        let luma =
            |p: &[u8; 4]| u32::from(p[0]) * 299 + u32::from(p[1]) * 587 + u32::from(p[2]) * 114;
        let mut lumas: Vec<u32> = solid.iter().map(luma).collect();
        lumas.sort_unstable();
        let cut = lumas[(lumas.len() * 6) / 10];
        let bright: Vec<&[u8; 4]> = solid.iter().filter(|p| luma(p) >= cut).collect();
        let channel = |c: usize| {
            let mut v: Vec<u8> = bright.iter().map(|p| p[c]).collect();
            v.sort_unstable();
            v[v.len() / 2]
        };
        Some((channel(0), channel(1), channel(2)))
    }

    /// Stable content hash for the per-worker recognition cache.
    pub(super) fn content_hash(&self) -> [u8; 32] {
        use sha2::{Digest, Sha256};
        let mut hasher = Sha256::new();
        hasher.update((self.width as u64).to_le_bytes());
        hasher.update((self.height as u64).to_le_bytes());
        for px in &self.pixels {
            hasher.update(px);
        }
        hasher.finalize().into()
    }
}

/// One recognized line segment, in object coordinates.
#[derive(Debug, Clone, PartialEq)]
pub(super) struct PgsLine {
    pub(super) text: String,
    pub(super) confidence: f32,
    /// Bounding box in object pixels: left, top, right, bottom (exclusive).
    pub(super) bbox: (i32, i32, i32, i32),
    /// Segments with the same key belong to one visual line (joined with a space).
    pub(super) line_key: usize,
    /// Typical glyph height of the line in object pixels.
    pub(super) line_height: f32,
    /// Rotation (degrees) applied to the region before segmentation.
    pub(super) angle: f32,
}

/// Recognizer callback: `(crop, horizontal_stretch) -> (text, confidence)`.
pub(super) type Recognize<'a> = dyn FnMut(&GrayImage, f32) -> Result<(String, f32)> + 'a;

/// Grayscale working image (ink scale, 255 = strongest glyph pixel).
#[derive(Clone)]
struct Ink {
    w: usize,
    h: usize,
    px: Vec<u8>,
}

impl Ink {
    fn new(w: usize, h: usize) -> Self {
        Self {
            w,
            h,
            px: vec![0; w * h],
        }
    }
    fn get(&self, x: usize, y: usize) -> u8 {
        self.px[y * self.w + x]
    }
    fn fg(&self) -> Vec<bool> {
        self.px.iter().map(|&v| v >= INK_THRESHOLD).collect()
    }
}

/// Ink = fill luminance scaled by alpha. Works for the usual bright fill with a
/// dark outline, where the outline drops out as background.
fn ink_luma(bmp: &RgbaBitmap) -> Ink {
    let mut ink = Ink::new(bmp.width, bmp.height);
    for (dst, px) in ink.px.iter_mut().zip(&bmp.pixels) {
        let luma = 0.299 * f32::from(px[0]) + 0.587 * f32::from(px[1]) + 0.114 * f32::from(px[2]);
        *dst = (luma * f32::from(px[3]) / 255.0).clamp(0.0, 255.0) as u8;
    }
    ink
}

/// Ink = similarity to each opaque blob's fill colour, where the fill is the
/// colour found deep inside strokes and the outline is the colour that touches
/// transparency. Handles outlines that are brighter than the fill.
fn ink_fill(bmp: &RgbaBitmap) -> Ink {
    let (w, h) = (bmp.width, bmp.height);
    let opaque: Vec<bool> = bmp.pixels.iter().map(|p| p[3] >= 128).collect();
    let mut ink = Ink::new(w, h);
    if !opaque.iter().any(|&o| o) {
        return ink;
    }
    let dist = distance_to_background(&opaque, w, h);
    let (labels, stats) = components(&opaque, w, h);
    // Pixels of each blob, gathered once.
    let mut members: Vec<Vec<usize>> = vec![Vec::new(); stats.len()];
    for (i, &l) in labels.iter().enumerate() {
        if l != 0 {
            members[(l - 1) as usize].push(i);
        }
    }
    for pixels in members {
        let solid: Vec<usize> = pixels
            .iter()
            .copied()
            .filter(|&i| bmp.pixels[i][3] >= 200)
            .collect();
        let full = |ink: &mut Ink| {
            for &i in &pixels {
                ink.px[i] = 255;
            }
        };
        if solid.len() < 4 {
            full(&mut ink);
            continue;
        }
        // Group colours by 16-level quantization; track count, mean distance, mean colour.
        let mut groups: HashMap<u32, (usize, f64, [f64; 3])> = HashMap::new();
        for &i in &solid {
            let p = bmp.pixels[i];
            let key = u32::from(p[0] / 16) * 256 + u32::from(p[1] / 16) * 16 + u32::from(p[2] / 16);
            let e = groups.entry(key).or_insert((0, 0.0, [0.0; 3]));
            e.0 += 1;
            e.1 += f64::from(dist[i]);
            for c in 0..3 {
                e.2[c] += f64::from(p[c]);
            }
        }
        let min_count = 3usize.max((0.03 * solid.len() as f64) as usize);
        let sig: Vec<(f64, [f64; 3])> = groups
            .values()
            .filter(|g| g.0 >= min_count)
            .map(|g| {
                (
                    g.1 / g.0 as f64,
                    [
                        g.2[0] / g.0 as f64,
                        g.2[1] / g.0 as f64,
                        g.2[2] / g.0 as f64,
                    ],
                )
            })
            .collect();
        if sig.len() < 2 {
            full(&mut ink);
            continue;
        }
        let maxd = sig.iter().map(|s| s.0).fold(f64::MIN, f64::max);
        let mind = sig.iter().map(|s| s.0).fold(f64::MAX, f64::min);
        if maxd - mind < 0.8 {
            full(&mut ink);
            continue;
        }
        let cut = mind + 0.6 * (maxd - mind);
        let fill: Vec<[f64; 3]> = sig.iter().filter(|s| s.0 >= cut).map(|s| s.1).collect();
        let outline: Vec<[f64; 3]> = sig.iter().filter(|s| s.0 < cut).map(|s| s.1).collect();
        let nearest = |set: &[[f64; 3]], p: [u8; 4]| {
            set.iter()
                .map(|c| {
                    let d: f64 = (0..3).map(|k| (f64::from(p[k]) - c[k]).powi(2)).sum();
                    d.sqrt()
                })
                .fold(f64::MAX, f64::min)
        };
        for &i in &pixels {
            let p = bmp.pixels[i];
            let df = nearest(&fill, p);
            let dout = nearest(&outline, p);
            let v = 255.0 * dout / (df + dout).max(1e-3);
            ink.px[i] = (v * f64::from(p[3]) / 255.0).clamp(0.0, 255.0) as u8;
        }
    }
    ink
}

/// Chamfer (3-4) distance from each set pixel to the nearest unset pixel or the
/// image border, in pixel units.
fn distance_to_background(mask: &[bool], w: usize, h: usize) -> Vec<f32> {
    const INF: u32 = u32::MAX / 4;
    let mut d: Vec<u32> = mask.iter().map(|&m| if m { INF } else { 0 }).collect();
    let at = |d: &Vec<u32>, x: isize, y: isize| -> u32 {
        if x < 0 || y < 0 || x >= w as isize || y >= h as isize {
            0
        } else {
            d[y as usize * w + x as usize]
        }
    };
    for y in 0..h as isize {
        for x in 0..w as isize {
            let i = y as usize * w + x as usize;
            if d[i] == 0 {
                continue;
            }
            let v = d[i]
                .min(at(&d, x - 1, y) + 3)
                .min(at(&d, x, y - 1) + 3)
                .min(at(&d, x - 1, y - 1) + 4)
                .min(at(&d, x + 1, y - 1) + 4);
            d[i] = v;
        }
    }
    for y in (0..h as isize).rev() {
        for x in (0..w as isize).rev() {
            let i = y as usize * w + x as usize;
            if d[i] == 0 {
                continue;
            }
            let v = d[i]
                .min(at(&d, x + 1, y) + 3)
                .min(at(&d, x, y + 1) + 3)
                .min(at(&d, x + 1, y + 1) + 4)
                .min(at(&d, x - 1, y + 1) + 4);
            d[i] = v;
        }
    }
    d.into_iter().map(|v| v as f32 / 3.0).collect()
}

#[derive(Debug, Clone, Copy)]
struct CompStat {
    x0: usize,
    y0: usize,
    x1: usize,
    y1: usize,
    area: usize,
}

impl CompStat {
    fn w(&self) -> usize {
        self.x1 - self.x0
    }
    fn h(&self) -> usize {
        self.y1 - self.y0
    }
}

/// 8-connected component labelling. Labels start at 1; 0 is background.
fn components(mask: &[bool], w: usize, h: usize) -> (Vec<u32>, Vec<CompStat>) {
    let mut labels = vec![0u32; w * h];
    let mut parent: Vec<u32> = vec![0];
    fn find(parent: &mut [u32], mut x: u32) -> u32 {
        while parent[x as usize] != x {
            parent[x as usize] = parent[parent[x as usize] as usize];
            x = parent[x as usize];
        }
        x
    }
    for y in 0..h {
        for x in 0..w {
            let i = y * w + x;
            if !mask[i] {
                continue;
            }
            let mut neigh = [0u32; 4];
            let mut n = 0;
            if x > 0 && labels[i - 1] != 0 {
                neigh[n] = labels[i - 1];
                n += 1;
            }
            if y > 0 {
                for dx in [-1isize, 0, 1] {
                    let nx = x as isize + dx;
                    if nx >= 0 && (nx as usize) < w {
                        let l = labels[(y - 1) * w + nx as usize];
                        if l != 0 {
                            neigh[n] = l;
                            n += 1;
                        }
                    }
                }
            }
            if n == 0 {
                let l = parent.len() as u32;
                parent.push(l);
                labels[i] = l;
            } else {
                let mut root = find(&mut parent, neigh[0]);
                for &l in &neigh[1..n] {
                    let r = find(&mut parent, l);
                    if r != root {
                        let (a, b) = if r < root { (r, root) } else { (root, r) };
                        parent[b as usize] = a;
                        root = a;
                    }
                }
                labels[i] = root;
            }
        }
    }
    // Compact labels and collect stats.
    let mut remap = vec![0u32; parent.len()];
    let mut stats: Vec<CompStat> = Vec::new();
    for y in 0..h {
        for x in 0..w {
            let i = y * w + x;
            if labels[i] == 0 {
                continue;
            }
            let root = find(&mut parent, labels[i]) as usize;
            if remap[root] == 0 {
                stats.push(CompStat {
                    x0: x,
                    y0: y,
                    x1: x + 1,
                    y1: y + 1,
                    area: 0,
                });
                remap[root] = stats.len() as u32;
            }
            let l = remap[root];
            labels[i] = l;
            let s = &mut stats[(l - 1) as usize];
            s.x0 = s.x0.min(x);
            s.y0 = s.y0.min(y);
            s.x1 = s.x1.max(x + 1);
            s.y1 = s.y1.max(y + 1);
            s.area += 1;
        }
    }
    (labels, stats)
}

fn median(values: &mut [f32]) -> f32 {
    if values.is_empty() {
        return 0.0;
    }
    values.sort_by(|a, b| a.total_cmp(b));
    let n = values.len();
    if n % 2 == 1 {
        values[n / 2]
    } else {
        (values[n / 2 - 1] + values[n / 2]) / 2.0
    }
}

/// Rotates `ink` by `angle` degrees about its centre onto an expanded canvas
/// (bilinear sampling). Positive angles turn the content counter-clockwise.
fn rotate(ink: &Ink, angle: f32, background: u8) -> Ink {
    let (s, c) = angle.to_radians().sin_cos();
    let (w, h) = (ink.w as f32, ink.h as f32);
    let nw = (h * s.abs() + w * c.abs()).ceil() as usize + 4;
    let nh = (h * c.abs() + w * s.abs()).ceil() as usize + 4;
    let mut out = Ink {
        w: nw,
        h: nh,
        px: vec![background; nw * nh],
    };
    let (cx, cy) = (w / 2.0, h / 2.0);
    let (ncx, ncy) = (nw as f32 / 2.0, nh as f32 / 2.0);
    for y in 0..nh {
        for x in 0..nw {
            // Inverse of: x' = c*dx + s*dy, y' = -s*dx + c*dy
            let dx = x as f32 + 0.5 - ncx;
            let dy = y as f32 + 0.5 - ncy;
            let sx = c * dx - s * dy + cx - 0.5;
            let sy = s * dx + c * dy + cy - 0.5;
            if sx < -1.0 || sy < -1.0 || sx > w || sy > h {
                continue;
            }
            let x0 = sx.floor();
            let y0 = sy.floor();
            let fx = sx - x0;
            let fy = sy - y0;
            let sample = |xx: f32, yy: f32| -> f32 {
                if xx < 0.0 || yy < 0.0 || xx >= w || yy >= h {
                    f32::from(background)
                } else {
                    f32::from(ink.get(xx as usize, yy as usize))
                }
            };
            let v = sample(x0, y0) * (1.0 - fx) * (1.0 - fy)
                + sample(x0 + 1.0, y0) * fx * (1.0 - fy)
                + sample(x0, y0 + 1.0) * (1.0 - fx) * fy
                + sample(x0 + 1.0, y0 + 1.0) * fx * fy;
            out.px[y * nw + x] = v.round().clamp(0.0, 255.0) as u8;
        }
    }
    out
}

/// Finds the rotation that best aligns the text with horizontal rows, by
/// maximizing the energy of the row projection. Returns the deskewed ink and
/// the angle applied (0 when the text is already upright).
fn object_deskew(ink: &Ink) -> (Ink, f32) {
    let fg = ink.fg();
    let points: Vec<(f32, f32)> = (0..ink.h)
        .flat_map(|y| (0..ink.w).map(move |x| (x, y)))
        .filter(|&(x, y)| fg[y * ink.w + x])
        .map(|(x, y)| (x as f32 - ink.w as f32 / 2.0, y as f32 - ink.h as f32 / 2.0))
        .collect();
    if points.len() < 50 {
        return (ink.clone(), 0.0);
    }
    // Subsample large objects; the projection shape is what matters.
    let step = (points.len() / 40_000).max(1);
    let diag = ((ink.w * ink.w + ink.h * ink.h) as f32).sqrt();
    let bins = (diag as usize / 2).max(8);
    let score = |angle: f32| -> f64 {
        let (s, c) = angle.to_radians().sin_cos();
        let mut hist = vec![0u32; bins + 1];
        for &(x, y) in points.iter().step_by(step) {
            let yr = -s * x + c * y;
            let b = ((yr + diag / 2.0) / diag * bins as f32).clamp(0.0, bins as f32) as usize;
            hist[b] += 1;
        }
        hist.iter().map(|&v| f64::from(v) * f64::from(v)).sum()
    };
    let base = score(0.0);
    let (mut best, mut best_score) = (0.0f32, base);
    for a in -60..=60 {
        let angle = a as f32;
        let sc = score(angle);
        if sc > best_score {
            best = angle;
            best_score = sc;
        }
    }
    if best.abs() < 3.0 || best_score < 1.15 * base {
        return (ink.clone(), 0.0);
    }
    (rotate(ink, best, 0), best)
}

/// Splits an object into spatially separate regions; each may carry its own angle.
fn regions(ink: &Ink) -> Vec<(usize, usize, Ink)> {
    let fg = ink.fg();
    let (_, stats) = components(&fg, ink.w, ink.h);
    let mut hs: Vec<f32> = stats
        .iter()
        .filter(|s| s.area >= 6)
        .map(|s| s.h() as f32)
        .collect();
    if hs.len() < 2 {
        return vec![(0, 0, ink.clone())];
    }
    let hm = median(&mut hs);
    let radius = (hm * 0.8).max(1.5);
    // Pixels within `radius` of ink belong to its region.
    let inv: Vec<bool> = fg.iter().map(|&f| !f).collect();
    let dist = distance_to_background(&inv, ink.w, ink.h);
    let near: Vec<bool> = dist
        .iter()
        .zip(&fg)
        .map(|(&d, &f)| f || d <= radius)
        .collect();
    let (labels, rstats) = components(&near, ink.w, ink.h);
    if rstats.len() <= 1 {
        return vec![(0, 0, ink.clone())];
    }
    let mut out: Vec<(usize, usize, Ink)> = rstats
        .iter()
        .enumerate()
        .map(|(r, s)| {
            let mut sub = Ink::new(s.w(), s.h());
            for y in s.y0..s.y1 {
                for x in s.x0..s.x1 {
                    if labels[y * ink.w + x] == (r + 1) as u32 {
                        sub.px[(y - s.y0) * sub.w + (x - s.x0)] = ink.get(x, y);
                    }
                }
            }
            (s.x0, s.y0, sub)
        })
        .collect();
    out.sort_by_key(|r| (r.1, r.0));
    out
}

#[derive(Debug, Clone)]
struct Comp {
    id: u32,
    s: CompStat,
    cy: f32,
    mark: bool,
}

impl Comp {
    fn h(&self) -> f32 {
        self.s.h() as f32
    }
    fn w(&self) -> f32 {
        self.s.w() as f32
    }
}

struct Line {
    members: Vec<usize>,
    cy: f32,
    h: f32,
}

/// A segment of one line: its bounding box, a mask of its pixels within the box,
/// the line index and the typical glyph height of the line.
struct Segment {
    x0: usize,
    y0: usize,
    x1: usize,
    y1: usize,
    mask: Vec<bool>,
    line: usize,
    line_h: f32,
}

fn line_height(comps: &[Comp], members: &[usize]) -> f32 {
    let top = members.iter().map(|&m| comps[m].h()).fold(0.0, f32::max);
    let mut hs: Vec<f32> = members
        .iter()
        .map(|&m| comps[m].h())
        .filter(|&h| h >= 0.5 * top)
        .collect();
    median(&mut hs)
}

fn overlap(a0: usize, a1: usize, b0: usize, b1: usize) -> f32 {
    (a1.min(b1) as f32 - a0.max(b0) as f32).max(0.0)
}

/// Groups glyph components into lines and returns the line segments.
fn segment(ink: &Ink) -> Vec<Segment> {
    let fg = ink.fg();
    let (labels, stats) = components(&fg, ink.w, ink.h);
    let mut comps: Vec<Comp> = stats
        .iter()
        .enumerate()
        .filter(|(_, s)| s.area >= 2)
        .map(|(i, s)| Comp {
            id: (i + 1) as u32,
            s: *s,
            cy: s.y0 as f32 + s.h() as f32 / 2.0,
            mark: false,
        })
        .collect();
    if comps.is_empty() {
        return Vec::new();
    }
    // Marks (punctuation, i-dots) are much shorter than the glyphs beside them.
    let marks: Vec<bool> = comps
        .iter()
        .map(|c| {
            let mut near_h: Vec<f32> = comps
                .iter()
                .filter(|o| {
                    let reach = 3.0 * c.h().max(o.h());
                    o.id != c.id
                        && overlap(o.s.y0, o.s.y1, c.s.y0, c.s.y1) >= 0.3 * c.h()
                        && (o.s.x0 as f32 - c.s.x1 as f32) <= reach
                        && (c.s.x0 as f32 - o.s.x1 as f32) <= reach
                })
                .map(|o| o.h())
                .collect();
            c.h() < 3.0 || (!near_h.is_empty() && median(&mut near_h) >= 2.2 * c.h())
        })
        .collect();
    for (c, m) in comps.iter_mut().zip(marks) {
        c.mark = m;
    }
    // Seed lines with real glyphs, tallest first.
    let mut cand: Vec<usize> = (0..comps.len()).filter(|&i| !comps[i].mark).collect();
    cand.sort_by(|&a, &b| comps[b].h().total_cmp(&comps[a].h()));
    let mut lines: Vec<Line> = Vec::new();
    for ci in cand {
        let c = &comps[ci];
        let mut best: Option<(usize, f32)> = None;
        for (li, l) in lines.iter().enumerate() {
            let d = (c.cy - l.cy).abs();
            if d <= 0.45 * l.h && c.h() <= 1.8 * l.h && best.is_none_or(|(_, bd)| d < bd) {
                best = Some((li, d));
            }
        }
        match best {
            None => lines.push(Line {
                members: vec![ci],
                cy: c.cy,
                h: c.h(),
            }),
            Some((li, _)) => {
                lines[li].members.push(ci);
                let h = line_height(&comps, &lines[li].members);
                lines[li].h = h;
                let mut cys: Vec<f32> = lines[li]
                    .members
                    .iter()
                    .filter(|&&m| comps[m].h() >= 0.5 * h)
                    .map(|&m| comps[m].cy)
                    .collect();
                lines[li].cy = median(&mut cys);
            }
        }
    }
    // Dissolve lines made only of marks inside a taller neighbour's glyph band
    // (quotes at cap height, commas below the baseline).
    loop {
        let mut dissolved = None;
        let mut order: Vec<usize> = (0..lines.len()).collect();
        order.sort_by(|&a, &b| lines[a].h.total_cmp(&lines[b].h));
        'outer: for &li in &order {
            for (oi, o) in lines.iter().enumerate() {
                if oi == li || o.h < 1.6 * lines[li].h {
                    continue;
                }
                let top = o.members.iter().map(|&m| comps[m].s.y0).min().unwrap_or(0) as f32;
                let bot = o.members.iter().map(|&m| comps[m].s.y1).max().unwrap_or(0) as f32;
                let inside = lines[li].members.iter().all(|&m| {
                    let s = comps[m].s;
                    s.y0 as f32 >= top - 0.15 * o.h
                        && s.y1 as f32 <= bot + 0.6 * o.h
                        && comps[m].h() < 0.6 * o.h
                        && comps[m].w() < 0.6 * o.h
                });
                if inside {
                    dissolved = Some(li);
                    break 'outer;
                }
            }
        }
        match dissolved {
            Some(li) if lines.len() > 1 => {
                let l = lines.remove(li);
                for m in l.members {
                    comps[m].mark = true;
                }
            }
            _ => break,
        }
    }
    if lines.is_empty() {
        return Vec::new();
    }
    for l in &mut lines {
        l.h = line_height(&comps, &l.members);
    }
    // Attach marks to the line of the nearest placed glyph (placed marks become anchors).
    let mut owner: HashMap<usize, usize> = HashMap::new();
    for (li, l) in lines.iter().enumerate() {
        for &m in &l.members {
            owner.insert(m, li);
        }
    }
    let mut anchors: Vec<usize> = owner.keys().copied().collect();
    let mut pending: Vec<usize> = (0..comps.len())
        .filter(|i| !owner.contains_key(i))
        .collect();
    let gap = |a: &CompStat, b: &CompStat| -> f32 {
        let dx = (a.x0 as f32 - b.x1 as f32)
            .max(b.x0 as f32 - a.x1 as f32)
            .max(0.0);
        let dy = (a.y0 as f32 - b.y1 as f32)
            .max(b.y0 as f32 - a.y1 as f32)
            .max(0.0);
        (dx * dx + dy * dy).sqrt()
    };
    while !pending.is_empty() {
        let mut best: Option<(f32, usize, usize)> = None;
        for (pi, &c) in pending.iter().enumerate() {
            let Some((g, o)) = anchors
                .iter()
                .map(|&o| (gap(&comps[o].s, &comps[c].s), o))
                .min_by(|a, b| a.0.total_cmp(&b.0))
            else {
                break;
            };
            if g <= 1.2 * lines[owner[&o]].h && best.is_none_or(|(bg, _, _)| g < bg) {
                best = Some((g, pi, o));
            }
        }
        let Some((_, pi, o)) = best else { break };
        let c = pending.swap_remove(pi);
        let li = owner[&o];
        lines[li].members.push(c);
        owner.insert(c, li);
        anchors.push(c);
    }
    // Order lines top to bottom and split rows at very large horizontal gaps.
    lines.sort_by(|a, b| a.cy.total_cmp(&b.cy));
    let mut segs = Vec::new();
    for (li, l) in lines.iter().enumerate() {
        let mut ms = l.members.clone();
        ms.sort_by_key(|&m| comps[m].s.x0);
        let mut groups: Vec<Vec<usize>> = Vec::new();
        let mut cur: Vec<usize> = Vec::new();
        let mut right = 0usize;
        for m in ms {
            if !cur.is_empty() && comps[m].s.x0 as f32 - right as f32 > WORD_GAP_FACTOR * l.h {
                groups.push(std::mem::take(&mut cur));
            }
            right = if cur.is_empty() {
                comps[m].s.x1
            } else {
                right.max(comps[m].s.x1)
            };
            cur.push(m);
        }
        if !cur.is_empty() {
            groups.push(cur);
        }
        for g in groups {
            let x0 = g.iter().map(|&m| comps[m].s.x0).min().unwrap();
            let y0 = g.iter().map(|&m| comps[m].s.y0).min().unwrap();
            let x1 = g.iter().map(|&m| comps[m].s.x1).max().unwrap();
            let y1 = g.iter().map(|&m| comps[m].s.y1).max().unwrap();
            let ids: std::collections::HashSet<u32> = g.iter().map(|&m| comps[m].id).collect();
            let mut mask = vec![false; (x1 - x0) * (y1 - y0)];
            for y in y0..y1 {
                for x in x0..x1 {
                    mask[(y - y0) * (x1 - x0) + (x - x0)] = ids.contains(&labels[y * ink.w + x]);
                }
            }
            segs.push(Segment {
                x0,
                y0,
                x1,
                y1,
                mask,
                line: li,
                line_h: l.h,
            });
        }
    }
    segs
}

/// Dark-on-white crop holding only this segment's pixels (plus a 1-pixel halo
/// for antialiased edges), padded with white.
fn crop_line(ink: &Ink, seg: &Segment) -> Ink {
    let (w, h) = (seg.x1 - seg.x0, seg.y1 - seg.y0);
    let pad = LINE_PAD as usize;
    let mut out = Ink {
        w: w + 2 * pad,
        h: h + 2 * pad,
        px: vec![255; (w + 2 * pad) * (h + 2 * pad)],
    };
    for y in 0..h {
        for x in 0..w {
            let mut keep = false;
            'n: for dy in -1i32..=1 {
                for dx in -1i32..=1 {
                    let (nx, ny) = (x as i32 + dx, y as i32 + dy);
                    if nx >= 0
                        && ny >= 0
                        && (nx as usize) < w
                        && (ny as usize) < h
                        && seg.mask[ny as usize * w + nx as usize]
                    {
                        keep = true;
                        break 'n;
                    }
                }
            }
            if keep {
                out.px[(y + pad) * out.w + x + pad] = 255 - ink.get(seg.x0 + x, seg.y0 + y);
            }
        }
    }
    out
}

/// Straightens a single (already dark-on-white) line crop whose baseline is tilted.
fn deskew_line(crop: &Ink) -> (Ink, f32) {
    let mut xs = Vec::new();
    let mut ys = Vec::new();
    for x in 0..crop.w {
        if let Some(y) = (0..crop.h).rev().find(|&y| crop.get(x, y) < 128) {
            xs.push(x as f64);
            ys.push(y as f64);
        }
    }
    if xs.len() < 20 {
        return (crop.clone(), 0.0);
    }
    let n = xs.len() as f64;
    let (mx, my) = (xs.iter().sum::<f64>() / n, ys.iter().sum::<f64>() / n);
    let sxy: f64 = xs.iter().zip(&ys).map(|(x, y)| (x - mx) * (y - my)).sum();
    let sxx: f64 = xs.iter().map(|x| (x - mx).powi(2)).sum();
    if sxx == 0.0 {
        return (crop.clone(), 0.0);
    }
    let angle = (sxy / sxx).atan().to_degrees() as f32;
    if angle.abs() < 2.5 || angle.abs() > 30.0 {
        return (crop.clone(), 0.0);
    }
    (rotate(crop, angle, 255), angle)
}

/// Lengths of runs of period-like dots on the baseline, left to right. Dots
/// under '!' and '?' are excluded.
fn dot_runs(seg: &Segment) -> Vec<usize> {
    let (w, h) = (seg.x1 - seg.x0, seg.y1 - seg.y0);
    let (_, stats) = components(&seg.mask, w, h);
    if stats.is_empty() {
        return Vec::new();
    }
    let lh = seg.line_h;
    let mut bottoms: Vec<f32> = stats
        .iter()
        .filter(|s| s.h() as f32 >= 0.6 * lh)
        .map(|s| s.y1 as f32)
        .collect();
    let base = if bottoms.is_empty() {
        stats.iter().map(|s| s.y1).max().unwrap_or(0) as f32
    } else {
        bottoms.sort_by(|a, b| a.total_cmp(b));
        bottoms[bottoms.len() / 2]
    };
    let has_stem_above = |d: &CompStat| {
        stats.iter().any(|o| {
            o.y1 <= d.y0 + 1
                && overlap(o.x0, o.x1, d.x0, d.x1) >= 0.3 * d.w() as f32
                && (d.y0 as f32 - o.y1 as f32) <= 0.35 * lh
                && o.h() as f32 >= 0.4 * lh
        })
    };
    let mut dots: Vec<&CompStat> = stats
        .iter()
        .filter(|s| {
            let (sw, sh) = (s.w() as f32, s.h() as f32);
            sh <= 0.32 * lh
                && sw <= 0.32 * lh
                && (0.5..=2.0).contains(&(sw / sh.max(1.0)))
                && (s.y1 as f32 - base).abs() <= 0.15 * lh
                && !has_stem_above(s)
        })
        .collect();
    dots.sort_by_key(|s| s.x0);
    let mut runs = Vec::new();
    let mut cur = 0usize;
    let mut last: Option<usize> = None;
    for d in dots {
        match last {
            Some(l) if (d.x0 as f32 - l as f32) <= (0.6 * lh).max(2.0 * d.w() as f32) => cur += 1,
            _ => {
                if cur > 0 {
                    runs.push(cur);
                }
                cur = 1;
            }
        }
        last = Some(d.x1);
    }
    if cur > 0 {
        runs.push(cur);
    }
    runs
}

/// Replaces each run of '.' in `text` with the dot count measured in the image,
/// when the number of runs agrees.
pub(super) fn fix_dots(text: &str, runs: &[usize]) -> String {
    let chars: Vec<char> = text.chars().collect();
    let mut spans = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        if chars[i] == '.' {
            let s = i;
            while i < chars.len() && chars[i] == '.' {
                i += 1;
            }
            spans.push((s, i));
        } else {
            i += 1;
        }
    }
    if runs.is_empty() || spans.len() != runs.len() {
        return text.to_owned();
    }
    let mut out = String::with_capacity(text.len() + 4);
    let mut last = 0;
    for ((s, e), &k) in spans.iter().zip(runs) {
        out.extend(&chars[last..*s]);
        out.extend(std::iter::repeat_n('.', k));
        last = *e;
    }
    out.extend(&chars[last..]);
    out
}

/// In sans-serif subtitle fonts capital I and lowercase l are the same glyph.
/// Fixes the unambiguous standalone forms ("l'm", "l", "ls"); English only.
pub(super) fn fix_l_i(text: &str) -> String {
    const TABLE: [(&str, &str); 9] = [
        ("l", "I"),
        ("l'm", "I'm"),
        ("l'll", "I'll"),
        ("l've", "I've"),
        ("l'd", "I'd"),
        ("ls", "Is"),
        ("lt", "It"),
        ("lf", "If"),
        ("ln", "In"),
    ];
    let is_word = |c: char| c.is_alphabetic() || c == '\'';
    let chars: Vec<char> = text.chars().collect();
    let mut out = String::with_capacity(text.len());
    let mut i = 0;
    while i < chars.len() {
        if is_word(chars[i]) {
            let s = i;
            while i < chars.len() && is_word(chars[i]) {
                i += 1;
            }
            let word: String = chars[s..i].iter().collect();
            match TABLE.iter().find(|(from, _)| *from == word) {
                Some((_, to)) => out.push_str(to),
                None => out.push_str(&word),
            }
        } else {
            out.push(chars[i]);
            i += 1;
        }
    }
    out
}

fn to_gray_image(ink: &Ink) -> GrayImage {
    GrayImage::from_fn(ink.w as u32, ink.h as u32, |x, y| {
        Luma([ink.get(x as usize, y as usize)])
    })
}

fn from_gray_image(img: &GrayImage) -> Ink {
    Ink {
        w: img.width() as usize,
        h: img.height() as usize,
        px: img.as_raw().clone(),
    }
}

/// Recognizes one region (deskewed as a whole), returning its line segments.
fn ocr_region(ink: &Ink, english: bool, rec: &mut Recognize<'_>) -> Result<Vec<PgsLine>> {
    let (ink, angle) = object_deskew(ink);
    let mut out = Vec::new();
    for seg in segment(&ink) {
        let crop = crop_line(&ink, &seg);
        let scaled = image::imageops::resize(
            &to_gray_image(&crop),
            crop.w as u32 * LINE_SCALE,
            crop.h as u32 * LINE_SCALE,
            image::imageops::FilterType::CatmullRom,
        );
        let (straight, _) = deskew_line(&from_gray_image(&scaled));
        let img = to_gray_image(&straight);
        let (mut text, mut conf) = rec(&img, 1.0)?;
        let (t2, c2) = rec(&img, ENSEMBLE_STRETCH)?;
        if c2 > conf {
            text = t2;
            conf = c2;
        }
        let mut text = fix_dots(text.trim(), &dot_runs(&seg));
        if english {
            text = fix_l_i(&text);
        }
        let alnum = text.chars().filter(|c| c.is_alphanumeric()).count();
        if text.is_empty() || alnum == 0 || (conf < 0.6 && alnum < 3) {
            continue; // outline fragments, decorations
        }
        out.push(PgsLine {
            text,
            confidence: conf,
            bbox: (seg.x0 as i32, seg.y0 as i32, seg.x1 as i32, seg.y1 as i32),
            line_key: seg.line,
            line_height: seg.line_h,
            angle,
        });
    }
    Ok(out)
}

fn ocr_ink(ink: &Ink, english: bool, rec: &mut Recognize<'_>) -> Result<Vec<PgsLine>> {
    let mut regs = regions(ink);
    if regs.len() > 1 {
        let all_upright = regs
            .iter()
            .all(|(_, _, sub)| object_deskew(sub).1.abs() < 3.0);
        if all_upright {
            // Keep the object whole so labels and dashes stay with their line.
            regs = vec![(0, 0, ink.clone())];
        }
    }
    let mut out = Vec::new();
    for (ri, (rx, ry, sub)) in regs.iter().enumerate() {
        let lines = ocr_region(sub, english, rec)?;
        if is_scrap(&lines) {
            // Text set along a curve or broken decoration reads as letter scraps.
            continue;
        }
        for mut line in lines {
            // Boxes of rotated regions are approximate (region bounds).
            if line.angle != 0.0 {
                line.bbox = (0, 0, sub.w as i32, sub.h as i32);
            }
            line.bbox.0 += *rx as i32;
            line.bbox.2 += *rx as i32;
            line.bbox.1 += *ry as i32;
            line.bbox.3 += *ry as i32;
            line.line_key += ri * 1000;
            out.push(line);
        }
    }
    Ok(out)
}

/// Three or more segments that each hold at most two letters or digits.
fn is_scrap(lines: &[PgsLine]) -> bool {
    lines.len() >= 3
        && lines
            .iter()
            .all(|l| l.text.chars().filter(|c| c.is_alphanumeric()).count() <= 2)
}

fn char_count(lines: &[PgsLine]) -> usize {
    lines
        .iter()
        .map(|l| l.text.chars().filter(|c| !c.is_whitespace()).count())
        .sum()
}

fn mean_confidence(lines: &[PgsLine]) -> f32 {
    let n: usize = lines
        .iter()
        .map(|l| l.text.chars().filter(|c| c.is_alphanumeric()).count())
        .sum();
    if n == 0 {
        return 0.0;
    }
    lines
        .iter()
        .map(|l| l.confidence * l.text.chars().filter(|c| c.is_alphanumeric()).count() as f32)
        .sum::<f32>()
        / n as f32
}

/// Recognizes one composition object. Renders it two ways (fill luminance and
/// fill colour); when the renders differ, keeps the one that recovers at least
/// as much text with higher confidence.
pub(super) fn ocr_object(
    bmp: &RgbaBitmap,
    english: bool,
    rec: &mut Recognize<'_>,
) -> Result<Vec<PgsLine>> {
    if bmp.width == 0
        || bmp.height == 0
        || bmp.width > MAX_OBJECT_SIDE
        || bmp.height > MAX_OBJECT_SIDE
    {
        return Ok(Vec::new());
    }
    if !(0..bmp.height).any(|y| (0..bmp.width).any(|x| bmp.alpha(x, y) > 0)) {
        return Ok(Vec::new());
    }
    let a = ink_luma(bmp);
    let b = ink_fill(bmp);
    let (fa, fb) = (a.fg(), b.fg());
    let union = fa.iter().zip(&fb).filter(|(x, y)| **x || **y).count();
    let both = fa.iter().zip(&fb).filter(|(x, y)| **x && **y).count();
    if union == 0 || both as f32 / union as f32 > 0.97 {
        return ocr_ink(&a, english, rec);
    }
    let ra = ocr_ink(&a, english, rec)?;
    let rb = ocr_ink(&b, english, rec)?;
    let (na, nb) = (char_count(&ra), char_count(&rb));
    let (ca, cb) = (mean_confidence(&ra), mean_confidence(&rb));
    if (nb >= na && cb > ca + 0.01) || (ca < 0.8 && cb > ca + 0.1 && nb as f32 >= 0.7 * na as f32) {
        Ok(rb)
    } else {
        Ok(ra)
    }
}

/// Joins an object's segments into display lines, top to bottom.
pub(super) fn object_text_lines(lines: &[PgsLine]) -> Vec<String> {
    let mut keys: Vec<usize> = Vec::new();
    let mut by_key: HashMap<usize, Vec<&PgsLine>> = HashMap::new();
    for l in lines {
        if !by_key.contains_key(&l.line_key) {
            keys.push(l.line_key);
        }
        by_key.entry(l.line_key).or_default().push(l);
    }
    keys.sort_unstable();
    keys.into_iter()
        .map(|k| {
            let mut segs = by_key.remove(&k).unwrap_or_default();
            segs.sort_by_key(|l| l.bbox.0);
            segs.iter()
                .map(|l| l.text.as_str())
                .collect::<Vec<_>>()
                .join(" ")
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn bitmap_from_ascii(rows: &[&str]) -> RgbaBitmap {
        let h = rows.len();
        let w = rows[0].len();
        let mut pixels = Vec::with_capacity(w * h);
        for r in rows {
            for ch in r.chars() {
                pixels.push(match ch {
                    '#' => [255, 255, 0, 255],
                    'o' => [0, 0, 0, 255],
                    _ => [0, 0, 0, 0],
                });
            }
        }
        RgbaBitmap {
            width: w,
            height: h,
            pixels,
        }
    }

    #[test]
    fn components_label_8_connected_blobs() {
        let mask: Vec<bool> = "#.#\n.#.\n...#"
            .lines()
            .flat_map(|l| {
                format!("{l:4}")
                    .chars()
                    .map(|c| c == '#')
                    .collect::<Vec<_>>()
            })
            .collect();
        let (_, stats) = components(&mask, 4, 3);
        assert_eq!(stats.len(), 2);
        assert_eq!(stats[0].area, 3);
    }

    #[test]
    fn fix_dots_uses_measured_runs() {
        assert_eq!(fix_dots("Koizumi..", &[3]), "Koizumi...");
        assert_eq!(fix_dots("so.. so..!", &[3, 3]), "so... so...!");
        // Disagreeing run counts leave the text untouched.
        assert_eq!(fix_dots("a.. b..", &[3]), "a.. b..");
    }

    #[test]
    fn fix_l_i_only_touches_standalone_forms() {
        assert_eq!(
            fix_l_i("l'm sure l can. ...ls it?"),
            "I'm sure I can. ...Is it?"
        );
        assert_eq!(fix_l_i("little lights"), "little lights");
    }

    #[test]
    fn two_lines_with_touching_descender_split_into_two_segments() {
        // Line 1 has a descender reaching into line 2's rows (no empty row between).
        let rows = [
            "............................",
            ".####..####..####..####.....",
            ".####..####..####..####.....",
            ".####..####..####..####.....",
            ".####..####..####..####.....",
            ".####..####..####..####.....",
            ".####..####..####..####.....",
            "..................##........",
            "..................##........",
            ".####..####.......##........",
            ".####..####.................",
            ".####..####.................",
            ".####..####.................",
            ".####..####.................",
            ".####..####.................",
            "............................",
        ];
        let bmp = bitmap_from_ascii(&rows);
        let segs = segment(&ink_luma(&bmp));
        let lines: std::collections::BTreeSet<usize> = segs.iter().map(|s| s.line).collect();
        assert_eq!(lines.len(), 2, "expected two lines");
    }

    #[test]
    fn fill_render_prefers_interior_colour_over_brighter_outline() {
        // Orange fill (interior) inside a near-white outline, on transparency.
        let (w, h) = (12usize, 9usize);
        let mut pixels = vec![[0u8; 4]; w * h];
        for y in 1..8 {
            for x in 1..11 {
                let edge =
                    y == 1 || y == 7 || x == 1 || x == 10 || y == 2 || y == 6 || x == 2 || x == 9;
                pixels[y * w + x] = if edge {
                    [245, 240, 230, 255]
                } else {
                    [230, 130, 40, 255]
                };
            }
        }
        let bmp = RgbaBitmap {
            width: w,
            height: h,
            pixels,
        };
        let ink = ink_fill(&bmp);
        assert!(ink.get(5, 4) > 200, "fill should be ink");
        assert!(ink.get(1, 1) < 60, "outline should be background");
        // The luminance render gets this backwards.
        let luma = ink_luma(&bmp);
        assert!(luma.get(1, 1) > luma.get(5, 4));
    }

    #[test]
    fn dot_runs_skip_exclamation_dots() {
        // "x...!" at line height 20: three baseline dots, then '!' (stem + dot).
        let (w, h) = (40usize, 22usize);
        let mut mask = vec![false; w * h];
        let mut block = |x0: usize, y0: usize, x1: usize, y1: usize| {
            for y in y0..y1 {
                for x in x0..x1 {
                    mask[y * w + x] = true;
                }
            }
        };
        block(0, 0, 6, 20); // tall glyph
        for i in 0..3 {
            block(8 + i * 5, 17, 11 + i * 5, 20); // dots
        }
        block(30, 0, 33, 14); // '!' stem
        block(30, 17, 33, 20); // '!' dot
        let seg = Segment {
            x0: 0,
            y0: 0,
            x1: w,
            y1: h,
            mask,
            line: 0,
            line_h: 20.0,
        };
        assert_eq!(dot_runs(&seg), vec![3]);
    }

    /// Scores the PGS line pipeline against hand-checked cues. Needs the
    /// PP-OCRv5 English recognizer and private test data, so it is ignored by
    /// default:
    ///
    /// `DPN_OCR_PGS_SUP=episode.sup DPN_OCR_PGS_GT=cues.tsv DPN_OCR_PGS_REC=en_PP-OCRv5_rec_mobile_ir9.onnx`
    /// `cargo test --release pgs_ground_truth -- --ignored --nocapture`
    ///
    /// The TSV holds `start_seconds<TAB>line / line` per display set, lines in
    /// top-to-bottom order. `DPN_OCR_PGS_MIN_EXACT` (default 0.95) is the
    /// required share of exact matches.
    #[test]
    #[ignore = "requires private PGS test data and OCR models"]
    fn pgs_ground_truth() {
        let var = |k: &str| std::env::var(k).unwrap_or_else(|_| panic!("{k} is required"));
        let sup = std::fs::read(var("DPN_OCR_PGS_SUP")).expect("read sup");
        let gt = std::fs::read_to_string(var("DPN_OCR_PGS_GT")).expect("read ground truth");
        let model = std::fs::read(var("DPN_OCR_PGS_REC")).expect("read recognizer");
        let min_exact: f32 = std::env::var("DPN_OCR_PGS_MIN_EXACT")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(0.95);
        let mut recognizer =
            crate::subtitle_ocr::engine::whole_line::ExperimentalLineRecognizer::new(model);
        let mut rec = |crop: &GrayImage, stretch: f32| -> Result<(String, f32)> {
            let rgb = image::DynamicImage::ImageLuma8(crop.clone()).to_rgb8();
            let line = recognizer.recognize_stretched(&rgb, stretch)?;
            Ok((line.text, line.score.unwrap_or(0.0)))
        };
        let sets = test_sup::display_sets(&sup);
        let (mut exact, mut total) = (0usize, 0usize);
        for row in gt.lines().filter(|l| !l.trim().is_empty()) {
            let (t, want) = row.split_once('\t').expect("tab-separated row");
            let t: f64 = t.parse().expect("start seconds");
            let Some(set) = sets.iter().find(|s| (s.pts - t).abs() < 0.01) else {
                panic!("no display set at {t}");
            };
            let mut objects: Vec<(i32, i32, Vec<String>)> = Vec::new();
            for (x, y, bmp) in &set.objects {
                let lines = ocr_object(bmp, true, &mut rec).expect("ocr");
                if !lines.is_empty() {
                    objects.push((*y, *x, object_text_lines(&lines)));
                }
            }
            objects.sort();
            let got = objects
                .into_iter()
                .flat_map(|o| o.2)
                .collect::<Vec<_>>()
                .join(" / ");
            total += 1;
            if got == want {
                exact += 1;
            } else {
                println!("{t:.3}\n  want: {want}\n  got:  {got}");
            }
        }
        println!("exact {exact}/{total}");
        assert!(
            exact as f32 >= min_exact * total as f32,
            "exact {exact}/{total}"
        );
    }

    #[test]
    fn letter_scraps_are_dropped_but_short_dialogue_is_kept() {
        let line = |t: &str| PgsLine {
            text: t.into(),
            confidence: 0.9,
            bbox: (0, 0, 1, 1),
            line_key: 0,
            line_height: 10.0,
            angle: 0.0,
        };
        assert!(is_scrap(&[
            line("t F"),
            line("e i"),
            line("dg"),
            line("Fi")
        ]));
        assert!(!is_scrap(&[line("- Oh!"), line("- No!")]));
        assert!(!is_scrap(&[line("Hi"), line("Fidget"), line("ok")]));
    }

    #[test]
    fn rotate_keeps_ink() {
        let mut ink = Ink::new(20, 10);
        for x in 2..18 {
            ink.px[5 * 20 + x] = 255;
        }
        let r = rotate(&ink, 30.0, 0);
        assert!(r.px.iter().filter(|&&v| v > 100).count() >= 10);
    }

    /// Minimal PGS (.sup) reader for the ground-truth test.
    mod test_sup {
        use super::RgbaBitmap;
        use std::collections::HashMap;

        type Crop = Option<(usize, usize, usize, usize)>;
        type Composition = (f64, u8, Vec<(u16, i32, i32, Crop)>);

        pub(super) struct DisplaySet {
            pub(super) pts: f64,
            pub(super) objects: Vec<(i32, i32, RgbaBitmap)>,
        }

        fn ycbcr(y: u8, cr: u8, cb: u8) -> [u8; 3] {
            let (y, cr, cb) = (
                f32::from(y) - 16.0,
                f32::from(cr) - 128.0,
                f32::from(cb) - 128.0,
            );
            let c = |v: f32| v.clamp(0.0, 255.0) as u8;
            [
                c(1.164 * y + 1.793 * cr),
                c(1.164 * y - 0.213 * cb - 0.533 * cr),
                c(1.164 * y + 2.112 * cb),
            ]
        }

        fn rle(data: &[u8], w: usize, h: usize) -> Vec<u8> {
            let mut out = vec![0u8; w * h];
            let (mut i, mut x, mut y) = (0usize, 0usize, 0usize);
            while i < data.len() && y < h {
                let b = data[i];
                i += 1;
                if b != 0 {
                    if x < w {
                        out[y * w + x] = b;
                    }
                    x += 1;
                    continue;
                }
                let b2 = data[i];
                i += 1;
                if b2 == 0 {
                    x = 0;
                    y += 1;
                    continue;
                }
                let (len, col) = match b2 >> 6 {
                    0 => (usize::from(b2 & 0x3f), 0),
                    1 => {
                        i += 1;
                        ((usize::from(b2 & 0x3f) << 8) | usize::from(data[i - 1]), 0)
                    }
                    2 => {
                        i += 1;
                        (usize::from(b2 & 0x3f), data[i - 1])
                    }
                    _ => {
                        i += 2;
                        (
                            (usize::from(b2 & 0x3f) << 8) | usize::from(data[i - 2]),
                            data[i - 1],
                        )
                    }
                };
                for k in 0..len {
                    if x + k < w {
                        out[y * w + x + k] = col;
                    }
                }
                x += len;
            }
            out
        }

        pub(super) fn display_sets(buf: &[u8]) -> Vec<DisplaySet> {
            let mut sets = Vec::new();
            let mut palettes: HashMap<u8, [[u8; 4]; 256]> = HashMap::new();
            let mut objects: HashMap<u16, (usize, usize, Vec<u8>)> = HashMap::new();
            let mut partial: HashMap<u16, (usize, usize, Vec<u8>)> = HashMap::new();
            let mut current: Option<Composition> = None;
            let mut pos = 0usize;
            while pos + 13 <= buf.len() {
                let pts =
                    u32::from_be_bytes([buf[pos + 2], buf[pos + 3], buf[pos + 4], buf[pos + 5]]);
                let kind = buf[pos + 10];
                let size = usize::from(u16::from_be_bytes([buf[pos + 11], buf[pos + 12]]));
                let seg = &buf[pos + 13..pos + 13 + size];
                pos += 13 + size;
                let be16 = |o: usize| usize::from(u16::from_be_bytes([seg[o], seg[o + 1]]));
                match kind {
                    0x16 => {
                        let state = seg[7];
                        let palette_id = seg[9];
                        let count = usize::from(seg[10]);
                        let mut comps = Vec::new();
                        let mut o = 11;
                        for _ in 0..count {
                            let id = be16(o) as u16;
                            let flags = seg[o + 3];
                            let (x, y) = (be16(o + 4) as i32, be16(o + 6) as i32);
                            o += 8;
                            let crop = if flags & 0x80 != 0 {
                                let c = (be16(o), be16(o + 2), be16(o + 4), be16(o + 6));
                                o += 8;
                                Some(c)
                            } else {
                                None
                            };
                            comps.push((id, x, y, crop));
                        }
                        if state == 0x80 {
                            objects.clear();
                        }
                        current = Some((f64::from(pts) / 90000.0, palette_id, comps));
                    }
                    0x14 => {
                        let pal = palettes.entry(seg[0]).or_insert([[0u8; 4]; 256]);
                        for e in seg[2..].as_chunks::<5>().0 {
                            let rgb = ycbcr(e[1], e[2], e[3]);
                            pal[usize::from(e[0])] = [rgb[0], rgb[1], rgb[2], e[4]];
                        }
                    }
                    0x15 => {
                        let id = be16(0) as u16;
                        let flags = seg[3];
                        if flags & 0x80 != 0 {
                            partial.insert(id, (be16(7), be16(9), seg[11..].to_vec()));
                        } else if let Some(p) = partial.get_mut(&id) {
                            p.2.extend_from_slice(&seg[4..]);
                        }
                        if flags & 0x40 != 0 {
                            if let Some(p) = partial.remove(&id) {
                                objects.insert(id, p);
                            }
                        }
                    }
                    0x80 => {
                        let Some((pts, palette_id, comps)) = current.take() else {
                            continue;
                        };
                        let pal = palettes
                            .get(&palette_id)
                            .copied()
                            .unwrap_or([[0u8; 4]; 256]);
                        let mut out = Vec::new();
                        for (id, x, y, crop) in comps {
                            let Some((w, h, data)) = objects.get(&id) else {
                                continue;
                            };
                            let idx = rle(data, *w, *h);
                            let (cx, cy, cw, ch) = crop.unwrap_or((0, 0, *w, *h));
                            let mut pixels = Vec::with_capacity(cw * ch);
                            for yy in cy..(cy + ch).min(*h) {
                                for xx in cx..(cx + cw).min(*w) {
                                    pixels.push(pal[usize::from(idx[yy * w + xx])]);
                                }
                            }
                            let width = cw.min(w - cx);
                            let height = pixels.len() / width.max(1);
                            out.push((
                                x,
                                y,
                                RgbaBitmap {
                                    width,
                                    height,
                                    pixels,
                                },
                            ));
                        }
                        sets.push(DisplaySet { pts, objects: out });
                    }
                    _ => {}
                }
            }
            sets
        }
    }
}
