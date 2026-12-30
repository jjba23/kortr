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
//! geometry; changing the [`MapMode`] rewrites the palette and the border
//! groups, not the geometry either.  A click is a lookup in the same ID
//! buffer, not a polygon test.

use crate::campaign::{Campaign, Rgb};
use crate::map::{EMPTY_PROVINCE_ID, ProvinceKind};
use crate::render::frame::{Frame, FrameError, MAX_FRAME_PIXELS, MAX_FRAME_SIDE};
use crate::render::mode::{BACKGROUND, build_border_groups, build_palette};
use crate::render::plan::RenderTier;
use crate::render::{MapMode, MapRenderer};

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

/// Render the campaign into an RGB frame using only the CPU, coloured by
/// `mode`.
///
/// The map is scaled uniformly to fit inside the frame and centred; spare
/// space becomes the background colour.  Province borders are subtle; coast,
/// map edge and borders between different groups are strong.  In
/// [`MapMode::Political`] the group is the owner realm, so realm borders are
/// strong; in the data modes it is the culture, religion or country value.
/// Unclaimed land and sea get stable colours derived from their keys, so the
/// map reads before any script runs.
pub fn render_software(
    campaign: &Campaign,
    width: u32,
    height: u32,
    mode: MapMode,
) -> Result<Frame, FrameError> {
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
        for (outer_index, polygon) in province.polygons.iter().enumerate() {
            let holes: Vec<&[crate::map::Point]> = province
                .holes
                .iter()
                .filter(|hole| hole.outer == outer_index)
                .map(|hole| hole.ring.as_slice())
                .collect();
            rasterise_polygon(
                polygon,
                &holes,
                &viewport,
                &mut ids,
                width,
                height,
                province.id.0,
            );
        }
    }

    let palette = build_palette(campaign, mode);
    let groups = build_border_groups(campaign, mode);
    let kinds: Vec<ProvinceKind> = map
        .provinces()
        .iter()
        .map(|province| province.kind)
        .collect();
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
    //    a different province is a subtle line, while a coast, a different
    //    border group (owner realm in Political mode, or the selected data
    //    value), or the edge of the map is a strong line.  Both sides of a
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

                let amount = if neighbour == EMPTY_PROVINCE_ID
                    || kinds[id as usize] != kinds[neighbour as usize]
                    || groups[id as usize] != groups[neighbour as usize]
                {
                    STRONG_BORDER_MIX
                } else {
                    SUBTLE_BORDER_MIX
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

    fn render(
        &self,
        campaign: &Campaign,
        width: u32,
        height: u32,
        mode: MapMode,
    ) -> Result<Frame, FrameError> {
        render_software(campaign, width, height, mode)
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

/// Fill one outer ring, minus its holes, into the ID buffer with a scanline
/// even-odd rule.
///
/// The outer ring and the holes that cut it contribute crossings to the same
/// list, so even-odd pairs leave the hole area untouched: the province keeps
/// its ID outside the holes and earlier IDs show through inside them.  Edges
/// are half-open in `y`, so a scanline through a vertex counts that vertex
/// once.  Coordinates are transformed to frame pixels and tested against
/// pixel centres `(x + 0.5, y + 0.5)`.
fn rasterise_polygon(
    polygon: &[crate::map::Point],
    holes: &[&[crate::map::Point]],
    viewport: &Viewport,
    ids: &mut [u16],
    width: u32,
    height: u32,
    province_id: u16,
) {
    if polygon.len() < 3 {
        return;
    }

    let mut rings: Vec<Vec<(f64, f64)>> = Vec::with_capacity(1 + holes.len());
    rings.push(
        polygon
            .iter()
            .map(|point| (viewport.x(point.x), viewport.y(point.y)))
            .collect(),
    );
    for hole in holes {
        if hole.len() < 3 {
            continue;
        }
        rings.push(
            hole.iter()
                .map(|point| (viewport.x(point.x), viewport.y(point.y)))
                .collect(),
        );
    }

    let mut min_y = f64::INFINITY;
    let mut max_y = f64::NEG_INFINITY;
    for ring in &rings {
        for &(_, y) in ring {
            min_y = min_y.min(y);
            max_y = max_y.max(y);
        }
    }

    let first_row = (min_y.floor() as i64).clamp(0, height as i64) as usize;
    let last_row = (max_y.ceil() as i64).clamp(0, height as i64) as usize;
    let mut crossings: Vec<f64> = Vec::with_capacity(8);
    let frame_width = width as usize;

    for y in first_row..last_row {
        let sample_y = y as f64 + 0.5;
        crossings.clear();

        for ring in &rings {
            for index in 0..ring.len() {
                let (x0, y0) = ring[index];
                let (x1, y1) = ring[(index + 1) % ring.len()];
                let crosses =
                    (y0 <= sample_y && sample_y < y1) || (y1 <= sample_y && sample_y < y0);
                if crosses {
                    let t = (sample_y - y0) / (y1 - y0);
                    crossings.push(x0 + t * (x1 - x0));
                }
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::map::{Map, Point, ProvinceData, ProvinceDraft};
    use crate::render::mode::{TERRAIN_LAND, sea_color, unclaimed_land_color};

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
        let frame = render_software(&campaign, 100, 50, MapMode::Political).unwrap();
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
        let frame = render_software(&campaign, 200, 50, MapMode::Political).unwrap();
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
        let frame = render_software(&campaign, 100, 50, MapMode::Political).unwrap();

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
            render_software(&campaign, 0, 10, MapMode::Political),
            Err(FrameError::ZeroSize)
        ));
        assert!(matches!(
            render_software(&campaign, MAX_FRAME_SIDE + 1, 10, MapMode::Political),
            Err(FrameError::TooLarge { .. })
        ));
        assert!(matches!(
            render_software(&campaign, 5000, 5000, MapMode::Terrain),
            Err(FrameError::TooLarge { .. })
        ));
    }

    fn data_draft(
        key: &str,
        x: i32,
        culture: Option<&str>,
        religion: Option<&str>,
        country: Option<&str>,
    ) -> ProvinceDraft {
        square(key, x).with_data(ProvinceData {
            country: country.map(str::to_owned),
            culture: culture.map(str::to_owned),
            religion: religion.map(str::to_owned),
            ..ProvinceData::default()
        })
    }

    #[test]
    fn map_modes_recolour_the_same_geography() {
        // Four land provinces in a row: A and B share every value, C differs
        // only in religion, D differs only in country.  All four share one
        // culture.
        let map = Map::from_provinces(
            "Modes",
            200,
            50,
            vec![
                data_draft("a", 0, Some("dutch"), Some("secular"), Some("netherlands")),
                data_draft("b", 50, Some("dutch"), Some("secular"), Some("netherlands")),
                data_draft(
                    "c",
                    100,
                    Some("dutch"),
                    Some("catholic"),
                    Some("netherlands"),
                ),
                data_draft("d", 150, Some("dutch"), Some("secular"), Some("belgium")),
            ],
        )
        .unwrap();
        let mut campaign = Campaign::new(map);
        let a = campaign.map().id_of("a").unwrap();
        campaign.set_owner(a, "red").unwrap();
        campaign
            .set_realm_color("red", Rgb::new(200, 40, 40))
            .unwrap();

        // Every mode keeps the same province ID buffer.
        let political = render_software(&campaign, 200, 50, MapMode::Political).unwrap();
        let terrain = render_software(&campaign, 200, 50, MapMode::Terrain).unwrap();
        let culture = render_software(&campaign, 200, 50, MapMode::Culture).unwrap();
        let religion = render_software(&campaign, 200, 50, MapMode::Religion).unwrap();
        let country = render_software(&campaign, 200, 50, MapMode::Country).unwrap();
        for frame in [&terrain, &culture, &religion, &country] {
            assert_eq!(frame.ids, political.ids);
        }

        // Political: the owned province uses its realm colour.
        assert_eq!(political.pixel(25, 25), Some(Rgb::new(200, 40, 40)));

        // Terrain: every land province shares the land colour.
        for x in [25, 75, 125, 175] {
            assert_eq!(terrain.pixel(x, 25), Some(TERRAIN_LAND));
        }

        // Culture: all four provinces have the same culture and colour, and
        // the border between them stays subtle.
        let dutch = culture.pixel(25, 25).unwrap();
        for x in [75, 125, 175] {
            assert_eq!(culture.pixel(x, 25), Some(dutch));
        }
        assert_eq!(
            culture.pixel(49, 25),
            Some(mix_rgb(dutch, BORDER, SUBTLE_BORDER_MIX))
        );
        // The map edge is always a strong border.
        assert_eq!(
            culture.pixel(199, 25),
            Some(mix_rgb(dutch, BORDER, STRONG_BORDER_MIX))
        );

        // Religion: A, B and D share a colour; C differs.  The C-D border is
        // strong because the religion group changes there.
        let secular = religion.pixel(25, 25).unwrap();
        assert_eq!(religion.pixel(75, 25), Some(secular));
        assert_eq!(religion.pixel(175, 25), Some(secular));
        let catholic = religion.pixel(125, 25).unwrap();
        assert_ne!(catholic, secular);
        assert_eq!(
            religion.pixel(49, 25),
            Some(mix_rgb(secular, BORDER, SUBTLE_BORDER_MIX))
        );
        assert_eq!(
            religion.pixel(149, 25),
            Some(mix_rgb(catholic, BORDER, STRONG_BORDER_MIX))
        );
        assert_eq!(
            religion.pixel(99, 25),
            Some(mix_rgb(secular, BORDER, STRONG_BORDER_MIX))
        );

        // Country: A, B and C share a colour; D differs.  The B-C border is
        // now subtle and the C-D border is strong.
        let netherlands = country.pixel(25, 25).unwrap();
        assert_eq!(country.pixel(75, 25), Some(netherlands));
        assert_eq!(country.pixel(125, 25), Some(netherlands));
        let belgium = country.pixel(175, 25).unwrap();
        assert_ne!(belgium, netherlands);
        assert_eq!(
            country.pixel(99, 25),
            Some(mix_rgb(netherlands, BORDER, SUBTLE_BORDER_MIX))
        );
        assert_eq!(
            country.pixel(149, 25),
            Some(mix_rgb(netherlands, BORDER, STRONG_BORDER_MIX))
        );
        assert_eq!(
            country.pixel(150, 25),
            Some(mix_rgb(belgium, BORDER, STRONG_BORDER_MIX))
        );
    }

    #[test]
    fn terrain_mode_keeps_sea_colours_and_land_without_data_stays_readable() {
        let sea = ProvinceDraft::new(
            "sea",
            "Sea",
            ProvinceKind::Sea,
            vec![vec![
                Point::new(0, 0),
                Point::new(50, 0),
                Point::new(50, 50),
                Point::new(0, 50),
            ]],
        );
        let land = square("land", 50);
        let map = Map::from_provinces("Coast", 100, 50, vec![sea, land]).unwrap();
        let campaign = Campaign::new(map);

        let terrain = render_software(&campaign, 100, 50, MapMode::Terrain).unwrap();
        assert_eq!(terrain.pixel(25, 25), Some(sea_color("sea")));
        assert_eq!(terrain.pixel(75, 25), Some(TERRAIN_LAND));

        // A land province with no culture data falls back to its unclaimed
        // colour in data modes, and sea keeps its sea colour there too.
        let culture = render_software(&campaign, 100, 50, MapMode::Culture).unwrap();
        assert_eq!(culture.pixel(25, 25), Some(sea_color("sea")));
        assert_eq!(culture.pixel(75, 25), Some(unclaimed_land_color("land")));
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
        let frame = render_software(&campaign, 1280, 640, MapMode::Political).unwrap();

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

    #[test]
    fn holes_show_the_province_underneath_and_enclaves_fill_them() {
        let outer_ring = vec![
            Point::new(0, 0),
            Point::new(100, 0),
            Point::new(100, 100),
            Point::new(0, 100),
        ];
        let inner_ring = vec![
            Point::new(40, 40),
            Point::new(60, 40),
            Point::new(60, 60),
            Point::new(40, 60),
        ];

        // `under` is declared first; the hole in `outer` lets its ID show.
        let under = ProvinceDraft::new(
            "under",
            "Under",
            ProvinceKind::Land,
            vec![outer_ring.clone()],
        );
        let outer = ProvinceDraft::new(
            "outer",
            "Outer",
            ProvinceKind::Land,
            vec![outer_ring.clone()],
        )
        .with_hole(inner_ring.clone());
        let map = Map::from_provinces("Hole", 100, 100, vec![under, outer]).unwrap();
        let campaign = Campaign::new(map);
        let frame = render_software(&campaign, 100, 100, MapMode::Political).unwrap();
        let under_id = campaign.map().id_of("under").unwrap();
        let outer_id = campaign.map().id_of("outer").unwrap();
        assert_eq!(frame.province_at(10, 10), Some(outer_id));
        assert_eq!(
            frame.province_at(50, 50),
            Some(under_id),
            "the hole shows the earlier province"
        );
        assert_eq!(frame.province_at(40, 50), Some(under_id));
        assert_eq!(frame.province_at(39, 50), Some(outer_id));

        // An enclave declared after `outer` fills the same hole and shares
        // the hole edges, so the two provinces are neighbours.
        let under = ProvinceDraft::new(
            "under",
            "Under",
            ProvinceKind::Land,
            vec![outer_ring.clone()],
        );
        let outer = ProvinceDraft::new("outer", "Outer", ProvinceKind::Land, vec![outer_ring])
            .with_hole(inner_ring.clone());
        let enclave =
            ProvinceDraft::new("enclave", "Enclave", ProvinceKind::Land, vec![inner_ring]);
        let map = Map::from_provinces("Enclave", 100, 100, vec![under, outer, enclave]).unwrap();
        let campaign = Campaign::new(map);
        let frame = render_software(&campaign, 100, 100, MapMode::Political).unwrap();
        let outer_id = campaign.map().id_of("outer").unwrap();
        let enclave_id = campaign.map().id_of("enclave").unwrap();
        assert_eq!(frame.province_at(50, 50), Some(enclave_id));
        assert_eq!(frame.province_at(25, 25), Some(outer_id));
        assert!(
            campaign
                .map()
                .province(outer_id)
                .unwrap()
                .neighbors
                .contains(&enclave_id)
        );
    }

    #[test]
    fn two_holes_in_one_outer_ring_render_on_the_same_scanline() {
        let ring = vec![
            Point::new(0, 0),
            Point::new(100, 0),
            Point::new(100, 100),
            Point::new(0, 100),
        ];
        let under = ProvinceDraft::new("under", "Under", ProvinceKind::Land, vec![ring.clone()]);
        let outer = ProvinceDraft::new("outer", "Outer", ProvinceKind::Land, vec![ring])
            .with_hole(vec![
                Point::new(20, 40),
                Point::new(35, 40),
                Point::new(35, 60),
                Point::new(20, 60),
            ])
            .with_hole(vec![
                Point::new(65, 40),
                Point::new(80, 40),
                Point::new(80, 60),
                Point::new(65, 60),
            ]);
        let map = Map::from_provinces("Two holes", 100, 100, vec![under, outer]).unwrap();
        let campaign = Campaign::new(map);
        let frame = render_software(&campaign, 100, 100, MapMode::Political).unwrap();
        let under_id = campaign.map().id_of("under").unwrap();
        let outer_id = campaign.map().id_of("outer").unwrap();
        assert_eq!(frame.province_at(10, 50), Some(outer_id));
        assert_eq!(frame.province_at(27, 50), Some(under_id));
        assert_eq!(frame.province_at(50, 50), Some(outer_id));
        assert_eq!(frame.province_at(72, 50), Some(under_id));
        assert_eq!(frame.province_at(90, 50), Some(outer_id));
    }
}
