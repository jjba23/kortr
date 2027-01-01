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
use crate::map::{EMPTY_PROVINCE_ID, ProvinceId, ProvinceKind};
use crate::render::frame::{Frame, FrameError, MAX_FRAME_PIXELS, MAX_FRAME_SIDE};
use crate::render::mode::{BACKGROUND, build_border_groups, build_palette};
use crate::render::plan::RenderTier;
use crate::render::view::Camera;
use crate::render::{MapMode, MapRenderer};
use crate::scanline::{ScanGrid, visit_polygon_spans};

const BORDER: Rgb = Rgb::new(15, 18, 26);
const STRONG_BORDER_MIX: f32 = 0.58;
const SUBTLE_BORDER_MIX: f32 = 0.22;
const SELECTED_MIX: f32 = 0.34;
const HOVERED_MIX: f32 = 0.18;
const SELECTED_COLOR: Rgb = Rgb::new(255, 236, 120);
const HOVERED_COLOR: Rgb = Rgb::new(255, 255, 255);

/// Provinces to draw brighter than the rest, e.g. the hovered and clicked
/// province in an interactive window.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct Highlights {
    pub hovered: Option<ProvinceId>,
    pub selected: Option<ProvinceId>,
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
    let camera = Camera::fit(
        campaign.map().width(),
        campaign.map().height(),
        width,
        height,
    );
    render_software_view(campaign, width, height, mode, camera, Highlights::default())
}

/// Render the campaign through `camera` into an RGB frame, highlighting the
/// requested provinces.  The frame is still a full CPU-readable [`Frame`] for
/// picking; a camera showing part of the map leaves the rest of the frame as
/// the background colour.
pub fn render_software_view(
    campaign: &Campaign,
    width: u32,
    height: u32,
    mode: MapMode,
    camera: Camera,
    highlights: Highlights,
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
    let mut ids = vec![EMPTY_PROVINCE_ID; pixel_count];
    let grid = ScanGrid {
        width: width as usize,
        height: height as usize,
        scale_x: 1.0,
        scale_y: 1.0,
    };

    for province in map.provinces() {
        for (outer_index, polygon) in province.polygons.iter().enumerate() {
            visit_polygon_spans(
                polygon,
                &province.holes,
                outer_index,
                grid,
                |point| camera.map_to_frame(point),
                |row, start, end| {
                    let row_base = row * grid.width;
                    ids[row_base + start..row_base + end].fill(province.id.0);
                },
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

    // 1. Flat fill from the current mode's palette, with the hovered and
    //    selected provinces tinted.
    for y in 0..frame_height {
        let row = y * frame_width;
        for x in 0..frame_width {
            let id = ids[row + x];
            if id == EMPTY_PROVINCE_ID {
                continue;
            }
            let mut color = palette[id as usize];
            if highlights.selected == Some(ProvinceId(id)) {
                color = mix_rgb(color, SELECTED_COLOR, SELECTED_MIX);
            } else if highlights.hovered == Some(ProvinceId(id)) {
                color = mix_rgb(color, HOVERED_COLOR, HOVERED_MIX);
            }
            pixels[row + x] = color;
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
                pixels[index] = mix_rgb(pixels[index], BORDER, mix);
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
    fn camera_view_highlights_and_picks_inside_the_subview() {
        let campaign = two_province_campaign();
        let a = campaign.map().id_of("a").unwrap();
        let b = campaign.map().id_of("b").unwrap();
        let fit = Camera::fit(100, 50, 100, 50);
        let zoomed = fit.zoom_at(25.0, 25.0, 2.0);

        let plain = render_software_view(
            &campaign,
            100,
            50,
            MapMode::Political,
            zoomed,
            Highlights::default(),
        )
        .unwrap();
        assert_eq!(plain.province_at(25, 25), Some(a));

        let highlighted = render_software_view(
            &campaign,
            100,
            50,
            MapMode::Political,
            zoomed,
            Highlights {
                hovered: Some(b),
                selected: Some(a),
            },
        )
        .unwrap();
        assert_eq!(highlighted.province_at(25, 25), Some(a));
        assert_ne!(highlighted.pixel(25, 25), plain.pixel(25, 25));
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
