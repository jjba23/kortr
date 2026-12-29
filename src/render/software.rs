// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! The always-available software renderer.
//!
//! It follows the same data path the GPU tiers are planned around: first draw
//! static geography into a province ID buffer (one 16-bit ID per pixel), then
//! colour from a per-province palette and darken borders by comparing
//! neighbouring IDs.  Changing an owner changes one palette entry, not the
//! geometry.  A click is a lookup in the same ID buffer, not a polygon test.

use crate::campaign::{Campaign, Rgb};
use crate::map::{EMPTY_PROVINCE_ID, ProvinceId, ProvinceKind};
use crate::render::MapRenderer;
use crate::render::frame::{Frame, FrameError, MAX_FRAME_PIXELS, MAX_FRAME_SIDE};
use crate::render::plan::RenderTier;

const BACKGROUND: Rgb = Rgb::new(14, 20, 28);
const BORDER: Rgb = Rgb::new(15, 18, 26);
const STRONG_BORDER_MIX: f32 = 0.58;
const SUBTLE_BORDER_MIX: f32 = 0.22;

/// Transform from integer map units to continuous frame pixels.
#[derive(Debug, Clone, Copy)]
struct Viewport {
    scale: f64,
    offset_x: f64,
    offset_y: f64,
}

impl Viewport {
    fn fit(map_width: u32, map_height: u32, frame_width: u32, frame_height: u32) -> Self {
        let scale =
            (frame_width as f64 / map_width as f64).min(frame_height as f64 / map_height as f64);
        let scaled_width = map_width as f64 * scale;
        let scaled_height = map_height as f64 * scale;

        Self {
            scale,
            offset_x: (frame_width as f64 - scaled_width) / 2.0,
            offset_y: (frame_height as f64 - scaled_height) / 2.0,
        }
    }

    fn x(self, map_x: i32) -> f64 {
        self.offset_x + map_x as f64 * self.scale
    }

    fn y(self, map_y: i32) -> f64 {
        self.offset_y + map_y as f64 * self.scale
    }
}

/// Render the campaign's political map into an RGB frame using only the CPU.
///
/// The map is scaled uniformly to fit inside the frame and centred; spare
/// space becomes the background colour.  Province borders are subtle, coast
/// and realm borders are strong.  Unclaimed land and sea get stable colours
/// derived from their keys, so the map reads before any script runs.
pub fn render_software(campaign: &Campaign, width: u32, height: u32) -> Result<Frame, FrameError> {
    if width == 0 || height == 0 {
        return Err(FrameError::ZeroSize);
    }
    if width > MAX_FRAME_SIDE || height > MAX_FRAME_SIDE {
        return Err(FrameError::TooLarge { width, height });
    }

    let pixel_count = (width as usize)
        .checked_mul(height as usize)
        .filter(|count| *count <= MAX_FRAME_PIXELS)
        .ok_or(FrameError::TooLarge { width, height })?;

    let map = campaign.map();
    let viewport = Viewport::fit(map.width(), map.height(), width, height);
    let mut ids = vec![EMPTY_PROVINCE_ID; pixel_count];

    for province in map.provinces() {
        for polygon in &province.polygons {
            rasterise_polygon(polygon, &viewport, &mut ids, width, height, province.id.0);
        }
    }

    let palette = build_palette(campaign);
    let mut pixels = vec![BACKGROUND; pixel_count];
    let frame_width = width as usize;
    let frame_height = height as usize;

    // 1. Flat fill from the current mode's palette.
    for y in 0..frame_height {
        let row = y * frame_width;
        for x in 0..frame_width {
            let id = ids[row + x];
            if id != EMPTY_PROVINCE_ID {
                pixels[row + x] = palette[id as usize];
            }
        }
    }

    // 2. Borders.  Each pixel compares its province with its four neighbours:
    //    a different province is a subtle line, while a coast, a change of
    //    realm, or the edge of the map is a strong line.  Both sides of a
    //    border are darkened, which makes the line two pixels wide.
    for y in 0..frame_height {
        let row = y * frame_width;
        for x in 0..frame_width {
            let index = row + x;
            let id = ids[index];
            if id == EMPTY_PROVINCE_ID {
                continue;
            }

            let mut mix = 0.0f32;
            let neighbours = [
                (x.checked_sub(1), Some(y)),
                (x.checked_add(1).filter(|nx| *nx < frame_width), Some(y)),
                (Some(x), y.checked_sub(1)),
                (Some(x), y.checked_add(1).filter(|ny| *ny < frame_height)),
            ];

            for (nx, ny) in neighbours {
                let neighbour = match (nx, ny) {
                    (Some(nx), Some(ny)) => ids[ny * frame_width + nx],
                    _ => EMPTY_PROVINCE_ID,
                };
                if neighbour == id {
                    continue;
                }

                let amount = if neighbour == EMPTY_PROVINCE_ID {
                    STRONG_BORDER_MIX
                } else {
                    border_mix(campaign, ProvinceId(id), ProvinceId(neighbour))
                };
                mix = mix.max(amount);
            }

            if mix > 0.0 {
                pixels[index] = mix_rgb(palette[id as usize], BORDER, mix);
            }
        }
    }

    Ok(Frame {
        width,
        height,
        pixels,
        ids,
    })
}

/// The software backend, registered with a [`RendererHost`](super::RendererHost)
/// when the host offers [`RenderTier::Software`].  It needs no GPU resources
/// and has no optional quality settings, so it holds no state.
#[derive(Debug, Clone, Copy, Default)]
pub struct SoftwareRenderer;

impl MapRenderer for SoftwareRenderer {
    fn tier(&self) -> RenderTier {
        RenderTier::Software
    }

    fn render(&self, campaign: &Campaign, width: u32, height: u32) -> Result<Frame, FrameError> {
        render_software(campaign, width, height)
    }
}

fn mix_rgb(from: Rgb, to: Rgb, amount: f32) -> Rgb {
    let amount = amount.clamp(0.0, 1.0);
    let channel = |start: u8, end: u8| -> u8 {
        (start as f32 + (end as f32 - start as f32) * amount)
            .round()
            .clamp(0.0, 255.0) as u8
    };

    Rgb::new(
        channel(from.r, to.r),
        channel(from.g, to.g),
        channel(from.b, to.b),
    )
}

/// Fill one outer ring into the ID buffer with a scanline even-odd rule.
///
/// Edges are half-open in `y`, so a scanline through a vertex counts that
/// vertex once.  Coordinates are transformed to frame pixels and tested
/// against pixel centres `(x + 0.5, y + 0.5)`.
fn rasterise_polygon(
    polygon: &[crate::map::Point],
    viewport: &Viewport,
    ids: &mut [u16],
    width: u32,
    height: u32,
    province_id: u16,
) {
    if polygon.len() < 3 {
        return;
    }

    let points: Vec<(f64, f64)> = polygon
        .iter()
        .map(|point| (viewport.x(point.x), viewport.y(point.y)))
        .collect();

    let mut min_y = f64::INFINITY;
    let mut max_y = f64::NEG_INFINITY;
    for &(_, y) in &points {
        min_y = min_y.min(y);
        max_y = max_y.max(y);
    }

    let first_row = (min_y.floor() as i64).clamp(0, height as i64) as usize;
    let last_row = (max_y.ceil() as i64).clamp(0, height as i64) as usize;
    let mut crossings: Vec<f64> = Vec::with_capacity(8);
    let frame_width = width as usize;

    for y in first_row..last_row {
        let sample_y = y as f64 + 0.5;
        crossings.clear();

        for index in 0..points.len() {
            let (x0, y0) = points[index];
            let (x1, y1) = points[(index + 1) % points.len()];
            let crosses = (y0 <= sample_y && sample_y < y1) || (y1 <= sample_y && sample_y < y0);
            if crosses {
                let t = (sample_y - y0) / (y1 - y0);
                crossings.push(x0 + t * (x1 - x0));
            }
        }

        crossings.sort_by(|left, right| left.total_cmp(right));

        for [left, right] in crossings.as_chunks::<2>().0 {
            // Pixel x is inside when xa <= x + 0.5 < xb.
            let start = (*left - 0.5).ceil().clamp(0.0, width as f64) as usize;
            let end = (*right - 0.5).ceil().clamp(0.0, width as f64) as usize;

            if start < end {
                let row = y * frame_width;
                for slot in &mut ids[row + start..row + end] {
                    *slot = province_id;
                }
            }
        }
    }
}

/// How strongly a border between two provinces is drawn.
fn border_mix(campaign: &Campaign, left: ProvinceId, right: ProvinceId) -> f32 {
    let map = campaign.map();
    let (Some(a), Some(b)) = (map.province(left), map.province(right)) else {
        return SUBTLE_BORDER_MIX;
    };

    if a.kind != b.kind {
        return STRONG_BORDER_MIX;
    }

    match (campaign.owner(left), campaign.owner(right)) {
        (Some(left_realm), Some(right_realm)) if left_realm == right_realm => SUBTLE_BORDER_MIX,
        (Some(_), _) | (_, Some(_)) => STRONG_BORDER_MIX,
        (None, None) => SUBTLE_BORDER_MIX,
    }
}

/// The current-mode colour of every province, indexed by province ID.
fn build_palette(campaign: &Campaign) -> Vec<Rgb> {
    campaign
        .map()
        .provinces()
        .iter()
        .map(
            |province| match (campaign.owner(province.id), province.kind) {
                (Some(realm_id), _) => campaign
                    .realm(realm_id)
                    .map(|realm| {
                        realm
                            .color
                            .unwrap_or_else(|| fallback_realm_color(&realm.key))
                    })
                    .unwrap_or(BACKGROUND),
                (None, ProvinceKind::Sea) => sea_color(&province.key),
                (None, ProvinceKind::Land) => unclaimed_land_color(&province.key),
            },
        )
        .collect()
}

/// FNV-1a: small, stable across runs and platforms, independent of Rust's
/// randomly seeded hasher.  Colours must not change between runs.
fn hash_key(key: &str) -> u64 {
    let mut hash = 0xcbf2_9ce4_8422_2325u64;
    for byte in key.bytes() {
        hash ^= byte as u64;
        hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
    }
    hash
}

fn fallback_realm_color(key: &str) -> Rgb {
    let hue = (hash_key(key) % 360) as f64;
    hsv_to_rgb(hue, 0.56, 0.80)
}

fn unclaimed_land_color(key: &str) -> Rgb {
    let hue = 35.0 + (hash_key(key) % 91) as f64;
    hsv_to_rgb(hue, 0.24, 0.70)
}

fn sea_color(key: &str) -> Rgb {
    let hash = hash_key(key);
    let hue = 200.0 + (hash % 22) as f64;
    let value = 0.34 + (hash % 7) as f64 / 100.0;
    hsv_to_rgb(hue, 0.42, value)
}

fn hsv_to_rgb(hue: f64, saturation: f64, value: f64) -> Rgb {
    let sector = hue.rem_euclid(360.0) / 60.0;
    let chroma = value * saturation;
    let x = chroma * (1.0 - ((sector % 2.0) - 1.0).abs());
    let base = value - chroma;

    let (red, green, blue) = match sector as u32 {
        0 => (chroma, x, 0.0),
        1 => (x, chroma, 0.0),
        2 => (0.0, chroma, x),
        3 => (0.0, x, chroma),
        4 => (x, 0.0, chroma),
        _ => (chroma, 0.0, x),
    };

    Rgb::new(
        ((red + base) * 255.0).round().clamp(0.0, 255.0) as u8,
        ((green + base) * 255.0).round().clamp(0.0, 255.0) as u8,
        ((blue + base) * 255.0).round().clamp(0.0, 255.0) as u8,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::map::{Map, Point, ProvinceDraft};

    fn square(key: &str, x: i32) -> ProvinceDraft {
        ProvinceDraft::new(
            key,
            key,
            ProvinceKind::Land,
            vec![vec![
                Point::new(x, 0),
                Point::new(x + 50, 0),
                Point::new(x + 50, 50),
                Point::new(x, 50),
            ]],
        )
    }

    fn two_province_campaign() -> Campaign {
        let map =
            Map::from_provinces("Pair", 100, 50, vec![square("a", 0), square("b", 50)]).unwrap();
        let mut campaign = Campaign::new(map);
        let a = campaign.map().id_of("a").unwrap();
        let b = campaign.map().id_of("b").unwrap();
        campaign.set_owner(a, "red").unwrap();
        campaign.set_owner(b, "blue").unwrap();
        campaign
            .set_realm_color("red", Rgb::new(200, 40, 40))
            .unwrap();
        campaign
            .set_realm_color("blue", Rgb::new(40, 80, 200))
            .unwrap();
        campaign
    }

    #[test]
    fn fills_provinces_and_darkens_borders() {
        let campaign = two_province_campaign();
        let frame = render_software(&campaign, 100, 50).unwrap();
        let a = campaign.map().id_of("a").unwrap();
        let b = campaign.map().id_of("b").unwrap();

        assert_eq!(frame.province_at(25, 25), Some(a));
        assert_eq!(frame.province_at(75, 25), Some(b));
        assert_eq!(frame.province_at(25, 25), Some(a));
        assert_eq!(frame.pixel(25, 25), Some(Rgb::new(200, 40, 40)));
        assert_eq!(frame.pixel(75, 25), Some(Rgb::new(40, 80, 200)));

        // The border at x=50 affects pixels 49 and 50, on both sides.
        let border_left = frame.pixel(49, 25).unwrap();
        let border_right = frame.pixel(50, 25).unwrap();
        assert_ne!(border_left, Rgb::new(200, 40, 40));
        assert_ne!(border_right, Rgb::new(40, 80, 200));
        assert_eq!(
            border_left,
            mix_rgb(Rgb::new(200, 40, 40), BORDER, STRONG_BORDER_MIX)
        );
        assert_eq!(frame.pixel(48, 25), Some(Rgb::new(200, 40, 40)));
    }

    #[test]
    fn fits_the_map_without_stretching_it() {
        let campaign = two_province_campaign();
        // Map is 100x50.  A 200x50 frame adds 50 pixels of background on each side.
        let frame = render_software(&campaign, 200, 50).unwrap();
        let a = campaign.map().id_of("a").unwrap();

        assert_eq!(frame.province_at(0, 25), None);
        assert_eq!(frame.pixel(49, 25), Some(BACKGROUND));
        assert_eq!(frame.province_at(75, 25), Some(a));
        assert_eq!(frame.pixel(75, 25), Some(Rgb::new(200, 40, 40)));
        assert_eq!(frame.pixel(199, 25), Some(BACKGROUND));
        assert_eq!(frame.pixel(300, 0), None);
    }

    #[test]
    fn same_realm_border_is_subtler_than_a_realm_border() {
        let mut campaign = two_province_campaign();
        let b = campaign.map().id_of("b").unwrap();
        campaign.set_owner(b, "red").unwrap();
        let frame = render_software(&campaign, 100, 50).unwrap();

        assert_eq!(
            frame.pixel(49, 25),
            Some(mix_rgb(Rgb::new(200, 40, 40), BORDER, SUBTLE_BORDER_MIX))
        );
        assert_ne!(
            frame.pixel(49, 25),
            Some(mix_rgb(Rgb::new(200, 40, 40), BORDER, STRONG_BORDER_MIX))
        );
    }

    #[test]
    fn rejects_empty_and_oversized_frames() {
        let campaign = two_province_campaign();
        assert!(matches!(
            render_software(&campaign, 0, 10),
            Err(FrameError::ZeroSize)
        ));
        assert!(matches!(
            render_software(&campaign, MAX_FRAME_SIDE + 1, 10),
            Err(FrameError::TooLarge { .. })
        ));
        assert!(matches!(
            render_software(&campaign, 5000, 5000),
            Err(FrameError::TooLarge { .. })
        ));
    }

    #[test]
    fn five_thousand_provinces_all_appear_and_are_pickable() {
        let columns = 100;
        let rows = 50;
        let cell = 16;
        let mut drafts = Vec::with_capacity(columns * rows);

        for row in 0..rows {
            for column in 0..columns {
                let x = (column * cell) as i32;
                let y = (row * cell) as i32;
                drafts.push(ProvinceDraft::new(
                    format!("p{row:02}_{column:02}"),
                    format!("Province {row}-{column}"),
                    ProvinceKind::Land,
                    vec![vec![
                        Point::new(x, y),
                        Point::new(x + cell as i32, y),
                        Point::new(x + cell as i32, y + cell as i32),
                        Point::new(x, y + cell as i32),
                    ]],
                ));
            }
        }

        let map = Map::from_provinces("Grid", 1600, 800, drafts).unwrap();
        let campaign = Campaign::new(map);
        // 1600x800 map into 1280x640: scale 0.8, every province is 12.8 px square.
        let frame = render_software(&campaign, 1280, 640).unwrap();

        let mut seen = vec![false; 5000];
        for &id in &frame.ids {
            if id != EMPTY_PROVINCE_ID {
                seen[id as usize] = true;
            }
        }
        assert!(seen.into_iter().all(|present| present));

        let first = campaign.map().id_of("p00_00").unwrap();
        let last = campaign.map().id_of("p49_99").unwrap();
        assert_eq!(frame.province_at(5, 5), Some(first));
        assert_eq!(frame.province_at(1274, 634), Some(last));
    }
}
