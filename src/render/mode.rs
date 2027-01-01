// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Map modes: ways to colour the same geography.
//!
//! The province ID buffer never changes between modes.  A mode is a palette
//! function over the campaign and the map data, plus a border group per
//! province.  [`build_palette`] and [`build_border_groups`] are shared by every
//! renderer backend; changing the mode rewrites the palette and the small
//! group table, never the geometry.
//!
//! | Mode | Fill | Border group |
//! |------|------|--------------|
//! | [`MapMode::Political`] | owner realm colour, or unclaimed land and sea | owner realm |
//! | [`MapMode::Terrain`] | the province's dominant terrain trait, or the fallback land and sea colours | terrain trait |
//! | [`MapMode::Culture`] | stable colour per default culture | culture |
//! | [`MapMode::Religion`] | stable colour per default religion | religion |
//! | [`MapMode::Country`] | stable colour per default country | country |
//!
//! Data modes read each province's default data for the map's reference year.
//! A land province without a value in the selected field falls back to its
//! unclaimed-land colour and stands alone as a border group.  Sea zones keep
//! their stable per-key sea colour in every mode.

use std::collections::BTreeMap;
use std::fmt;
use std::str::FromStr;

use crate::campaign::{Campaign, Rgb};
use crate::map::{Province, ProvinceKind};

/// The frame background colour outside the fitted map.
pub const BACKGROUND: Rgb = Rgb::new(14, 20, 28);

/// The fill colour of land in [`MapMode::Terrain`] when the province declares
/// no terrain trait.
pub const TERRAIN_LAND: Rgb = Rgb::new(121, 154, 110);

/// The stable colour of each terrain trait in [`MapMode::Terrain`].  Land
/// traits run green and grey-blue, sea traits run from slate to pale blue.
pub fn trait_color(trait_: crate::map::Trait) -> Rgb {
    use crate::map::Trait;
    match trait_ {
        Trait::Mountainous => Rgb::new(150, 146, 140),
        Trait::Hilly => Rgb::new(163, 156, 122),
        Trait::Plateau => Rgb::new(178, 158, 116),
        Trait::Valley => Rgb::new(158, 178, 128),
        Trait::Plain => Rgb::new(186, 191, 138),
        Trait::Forest => Rgb::new(96, 138, 96),
        Trait::Marsh => Rgb::new(122, 158, 148),
        Trait::Swamp => Rgb::new(102, 132, 118),
        Trait::Steppe => Rgb::new(201, 186, 126),
        Trait::Tundra => Rgb::new(178, 186, 180),
        Trait::Desert => Rgb::new(210, 190, 132),
        Trait::Volcanic => Rgb::new(126, 110, 108),
        Trait::Island => Rgb::new(140, 178, 150),
        Trait::Rough => Rgb::new(52, 82, 112),
        Trait::Calm => Rgb::new(76, 116, 140),
        Trait::Shallow => Rgb::new(104, 146, 166),
        Trait::Deep => Rgb::new(36, 62, 92),
        Trait::Tidal => Rgb::new(72, 108, 128),
        Trait::Icy => Rgb::new(150, 176, 190),
        Trait::Reefs => Rgb::new(96, 148, 152),
    }
}

/// How the renderer colours provinces.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum MapMode {
    /// Owner realm colours, or unclaimed land and sea colours.  The default.
    #[default]
    Political,
    /// Land and sea: one land colour and stable sea-zone colours.
    Terrain,
    /// Stable colours derived from each province's default culture.
    Culture,
    /// Stable colours derived from each province's default religion.
    Religion,
    /// Stable colours derived from each province's default country.
    Country,
}

impl MapMode {
    /// Every mode, in help and documentation order.
    pub const ALL: [Self; 5] = [
        Self::Political,
        Self::Terrain,
        Self::Culture,
        Self::Religion,
        Self::Country,
    ];

    /// The mode's name on the command line and in the summary.
    pub const fn name(self) -> &'static str {
        match self {
            Self::Political => "political",
            Self::Terrain => "terrain",
            Self::Culture => "culture",
            Self::Religion => "religion",
            Self::Country => "country",
        }
    }
}

impl fmt::Display for MapMode {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.name())
    }
}

impl FromStr for MapMode {
    type Err = String;

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        match text.to_ascii_lowercase().as_str() {
            "political" => Ok(Self::Political),
            "terrain" => Ok(Self::Terrain),
            "culture" => Ok(Self::Culture),
            "religion" => Ok(Self::Religion),
            "country" => Ok(Self::Country),
            other => Err(format!(
                "unknown map mode `{other}` (use political, terrain, culture, religion or country)"
            )),
        }
    }
}

/// The data value a mode colours and groups by, if the province has one.
fn mode_value(mode: MapMode, province: &Province) -> Option<&str> {
    match mode {
        MapMode::Culture => province.data.culture.as_deref(),
        MapMode::Religion => province.data.religion.as_deref(),
        MapMode::Country => province.data.country.as_deref(),
        MapMode::Political | MapMode::Terrain => None,
    }
}

/// The colour of every province in `mode`, indexed by province ID.
///
/// This is the palette function behind a map mode: every backend, GPU or
/// software, can build the same palette from the campaign and the map data.
pub fn build_palette(campaign: &Campaign, mode: MapMode) -> Vec<Rgb> {
    campaign
        .map()
        .provinces()
        .iter()
        .map(|province| match mode {
            MapMode::Political => match (campaign.owner(province.id), province.kind) {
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
            // The province's dominant trait colours the land or the sea; a
            // province without traits keeps the fallback land or sea colour.
            MapMode::Terrain => match province.data.primary_trait() {
                Some(trait_) => trait_color(trait_),
                None => match province.kind {
                    ProvinceKind::Land => TERRAIN_LAND,
                    ProvinceKind::Sea => sea_color(&province.key),
                },
            },
            MapMode::Culture | MapMode::Religion | MapMode::Country => match province.kind {
                ProvinceKind::Sea => sea_color(&province.key),
                ProvinceKind::Land => match mode_value(mode, province) {
                    Some(value) => data_color(value),
                    None => unclaimed_land_color(&province.key),
                },
            },
        })
        .collect()
}

/// A border group per province, indexed by province ID.  Two provinces in the
/// same group share a subtle border; different groups get a strong border.
/// Group IDs only need equality, never a stable order, but a `BTreeMap`
/// keeps assignment deterministic anyway.
pub fn build_border_groups(campaign: &Campaign, mode: MapMode) -> Vec<u32> {
    let map = campaign.map();
    match mode {
        MapMode::Political => map
            .provinces()
            .iter()
            .map(|province| match campaign.owner(province.id) {
                Some(realm) => u32::from(realm.0) + 1,
                None => 0,
            })
            .collect(),
        // Terrain groups provinces of the same dominant trait together, so a
        // mountain range reads as one mass and its neighbours stand out.
        MapMode::Terrain => map
            .provinces()
            .iter()
            .map(|province| match province.data.primary_trait() {
                Some(trait_) => trait_group(trait_),
                None => match province.kind {
                    ProvinceKind::Land => 1,
                    ProvinceKind::Sea => 2,
                },
            })
            .collect(),
        MapMode::Culture | MapMode::Religion | MapMode::Country => {
            let mut ids: BTreeMap<&str, u32> = BTreeMap::new();
            map.provinces()
                .iter()
                .map(|province| {
                    let value = mode_value(mode, province)?;
                    let next = ids.len() as u32 + 1;
                    Some(*ids.entry(value).or_insert(next))
                })
                .map(|id| id.unwrap_or(0))
                .collect()
        }
    }
}

/// The border group of a terrain trait: land traits and sea traits never share
/// a group.
fn trait_group(trait_: crate::map::Trait) -> u32 {
    let index = crate::map::Trait::ALL
        .iter()
        .position(|candidate| *candidate == trait_)
        .unwrap_or(0) as u32;
    match trait_.kind() {
        ProvinceKind::Land => 10 + index,
        ProvinceKind::Sea => 100 + index,
    }
}

/// A stable colour derived from a key: same input, same colour on every run
/// and platform.  Used for fallback realm colours and data values.
fn derived_color(key: &str, saturation: f64, value: f64) -> Rgb {
    let hue = (hash_key(key) % 360) as f64;
    hsv_to_rgb(hue, saturation, value)
}

fn fallback_realm_color(key: &str) -> Rgb {
    derived_color(key, 0.56, 0.80)
}

fn data_color(value: &str) -> Rgb {
    derived_color(value, 0.46, 0.82)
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

pub(crate) fn unclaimed_land_color(key: &str) -> Rgb {
    let hue = 35.0 + (hash_key(key) % 91) as f64;
    hsv_to_rgb(hue, 0.24, 0.70)
}

pub(crate) fn sea_color(key: &str) -> Rgb {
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

    #[test]
    fn mode_names_parse_and_round_trip() {
        for mode in MapMode::ALL {
            assert_eq!(mode.name().parse::<MapMode>(), Ok(mode));
            assert_eq!(mode.to_string(), mode.name());
        }
        assert_eq!("Culture".parse::<MapMode>(), Ok(MapMode::Culture));
        assert_eq!(MapMode::default(), MapMode::Political);

        let error = "elevation".parse::<MapMode>().unwrap_err();
        assert!(error.contains("unknown map mode `elevation`"), "{error}");
        assert!(
            error.contains("political, terrain, culture, religion or country"),
            "{error}"
        );
    }

    #[test]
    fn palette_builders_are_deterministic_and_group_shared_values() {
        use crate::map::{Map, Point, ProvinceData, ProvinceDraft};

        let square = |key: &str, x: i32, culture: Option<&str>| {
            ProvinceDraft::new(
                key,
                key,
                ProvinceKind::Land,
                vec![vec![
                    Point::new(x, 0),
                    Point::new(x + 10, 0),
                    Point::new(x + 10, 10),
                    Point::new(x, 10),
                ]],
            )
            .with_data(ProvinceData {
                culture: culture.map(str::to_owned),
                ..ProvinceData::default()
            })
        };
        let map = Map::from_provinces(
            "Modes",
            30,
            10,
            vec![
                square("a", 0, Some("dutch")),
                square("b", 10, Some("dutch")),
                square("c", 20, Some("frisian")),
            ],
        )
        .unwrap();
        let campaign = Campaign::new(map);

        let palette = build_palette(&campaign, MapMode::Culture);
        assert_eq!(palette.len(), 3);
        assert_eq!(palette[0], palette[1]);
        assert_ne!(palette[0], palette[2]);
        assert_eq!(palette, build_palette(&campaign, MapMode::Culture));

        let groups = build_border_groups(&campaign, MapMode::Culture);
        assert_eq!(groups[0], groups[1]);
        assert_ne!(groups[0], groups[2]);
        assert_ne!(groups[2], 0);

        assert_eq!(
            build_border_groups(&campaign, MapMode::Terrain),
            vec![1, 1, 1]
        );
        assert_eq!(
            build_border_groups(&campaign, MapMode::Political),
            vec![0, 0, 0]
        );
        assert_eq!(
            build_palette(&campaign, MapMode::Terrain),
            vec![TERRAIN_LAND; 3],
            "provinces without traits keep the fallback land colour"
        );
    }

    #[test]
    fn terrain_mode_colours_and_groups_by_the_dominant_trait() {
        use crate::map::{Map, Point, ProvinceData, ProvinceDraft, Trait};

        let province = |key: &str, x: i32, kind: ProvinceKind, traits: Vec<Trait>| {
            ProvinceDraft::new(
                key,
                key,
                kind,
                vec![vec![
                    Point::new(x, 0),
                    Point::new(x + 10, 0),
                    Point::new(x + 10, 10),
                    Point::new(x, 10),
                ]],
            )
            .with_data(ProvinceData {
                traits,
                ..ProvinceData::default()
            })
        };
        let map = Map::from_provinces(
            "Terrain",
            50,
            10,
            vec![
                province(
                    "alps",
                    0,
                    ProvinceKind::Land,
                    vec![Trait::Mountainous, Trait::Valley],
                ),
                province(
                    "dolomites",
                    10,
                    ProvinceKind::Land,
                    vec![Trait::Mountainous],
                ),
                province("puszta", 20, ProvinceKind::Land, vec![Trait::Plain]),
                province("bare", 30, ProvinceKind::Land, vec![]),
                province(
                    "sea",
                    40,
                    ProvinceKind::Sea,
                    vec![Trait::Rough, Trait::Shallow],
                ),
            ],
        )
        .unwrap();
        let campaign = Campaign::new(map);

        let palette = build_palette(&campaign, MapMode::Terrain);
        assert_eq!(palette[0], trait_color(Trait::Mountainous));
        assert_eq!(
            palette[0], palette[1],
            "the dominant trait decides the colour, not the secondary one"
        );
        assert_eq!(palette[2], trait_color(Trait::Plain));
        assert_eq!(palette[3], TERRAIN_LAND, "no trait falls back to land");
        assert_eq!(palette[4], trait_color(Trait::Rough));
        assert_ne!(palette[0], palette[2]);
        assert_ne!(palette[2], palette[4]);

        let groups = build_border_groups(&campaign, MapMode::Terrain);
        assert_eq!(groups[0], groups[1], "two mountain provinces share a group");
        assert_ne!(groups[0], groups[2], "mountains and plain stand apart");
        assert_ne!(groups[2], groups[3], "plain and traitless land stand apart");
        assert_ne!(groups[0], groups[4], "land and sea never share a group");
        assert_ne!(groups[2], groups[4]);

        // Every trait has its own colour and its own border group.
        let mut colours: Vec<Rgb> = Trait::ALL.iter().map(|t| trait_color(*t)).collect();
        colours.sort_by_key(|colour| (colour.r, colour.g, colour.b));
        colours.dedup();
        assert_eq!(colours.len(), Trait::ALL.len());
        let mut groups: Vec<u32> = Trait::ALL.iter().map(|t| trait_group(*t)).collect();
        groups.sort_unstable();
        groups.dedup();
        assert_eq!(groups.len(), Trait::ALL.len());
    }
}
