// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! The map: vector provinces, their topology and the `.kortr` text format.
//!
//! Coordinates are integer map units, with the origin at the top left and `y`
//! growing down.  Polygons must share complete edges for provinces to become
//! neighbours; touching at one corner is not enough.  Most borders therefore
//! need no separate adjacency table.  For crossings that share no edge, such
//! as a strait or an island drawn inside a sea zone, a `link A B` line adds a
//! two-way connection explicitly.

use std::collections::{HashMap, HashSet};
use std::fmt;
use std::path::Path;

/// The number of usable provinces.  IDs are 16-bit; `u16::MAX` is reserved
/// for "no province" in the software ID buffer and in the planned GPU path.
pub const MAX_PROVINCES: usize = u16::MAX as usize;

/// The ID that means "outside every province" in an ID buffer.
pub const EMPTY_PROVINCE_ID: u16 = u16::MAX;

/// A point in map units.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Point {
    pub x: i32,
    pub y: i32,
}

impl Point {
    pub const fn new(x: i32, y: i32) -> Self {
        Self { x, y }
    }
}

/// A dense province identifier.  `0..map.len()` are valid province indices.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ProvinceId(pub u16);

impl ProvinceId {
    /// The index of this province in [`Map::provinces`].
    pub const fn index(self) -> usize {
        self.0 as usize
    }
}

impl fmt::Display for ProvinceId {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}", self.0)
    }
}

/// The broad kind of a province.  Game rules decide what each kind means.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ProvinceKind {
    Land,
    Sea,
}

impl ProvinceKind {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Land => "land",
            Self::Sea => "sea",
        }
    }

    pub fn parse(text: &str) -> Option<Self> {
        match text {
            "land" => Some(Self::Land),
            "sea" => Some(Self::Sea),
            _ => None,
        }
    }
}

impl fmt::Display for ProvinceKind {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.as_str())
    }
}

/// The axis-aligned bounding box of a province, in map units.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Bounds {
    pub min_x: i32,
    pub min_y: i32,
    pub max_x: i32,
    pub max_y: i32,
}

impl Bounds {
    fn from_points(points: &[Point]) -> Option<Self> {
        let first = points.first()?;
        let mut bounds = Self {
            min_x: first.x,
            min_y: first.y,
            max_x: first.x,
            max_y: first.y,
        };

        for point in &points[1..] {
            bounds.min_x = bounds.min_x.min(point.x);
            bounds.min_y = bounds.min_y.min(point.y);
            bounds.max_x = bounds.max_x.max(point.x);
            bounds.max_y = bounds.max_y.max(point.y);
        }

        Some(bounds)
    }

    fn include(&mut self, other: Self) {
        self.min_x = self.min_x.min(other.min_x);
        self.min_y = self.min_y.min(other.min_y);
        self.max_x = self.max_x.max(other.max_x);
        self.max_y = self.max_y.max(other.max_y);
    }
}

/// A province in a loaded map.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Province {
    /// Dense ID, equal to this province's index in the map.
    pub id: ProvinceId,
    /// Stable ASCII key used by map files and Scheme scripts.
    pub key: String,
    /// Display name.  May contain any Unicode text.
    pub name: String,
    pub kind: ProvinceKind,
    /// Outer rings.  A province with islands has more than one ring; holes
    /// are not supported in this first format.
    pub polygons: Vec<Vec<Point>>,
    /// Provinces that share at least one complete edge with this province,
    /// plus any provinces joined to it by a `link` directive in a map file.
    pub neighbors: Vec<ProvinceId>,
    /// Bounding box of all rings.
    pub bounds: Bounds,
}

/// A province before it receives an ID and its derived topology.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProvinceDraft {
    pub key: String,
    pub name: String,
    pub kind: ProvinceKind,
    pub polygons: Vec<Vec<Point>>,
}

impl ProvinceDraft {
    pub fn new(
        key: impl Into<String>,
        name: impl Into<String>,
        kind: ProvinceKind,
        polygons: Vec<Vec<Point>>,
    ) -> Self {
        Self {
            key: key.into(),
            name: name.into(),
            kind,
            polygons,
        }
    }
}

/// A loaded map and its province graph.
#[derive(Debug, Clone)]
pub struct Map {
    name: String,
    width: u32,
    height: u32,
    provinces: Vec<Province>,
    index_by_key: HashMap<String, ProvinceId>,
}

/// A map file or topology error.  An error found on a known source line
/// carries its 1-based line number.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MapError {
    pub line: Option<usize>,
    pub message: String,
}

impl MapError {
    fn general(message: impl Into<String>) -> Self {
        Self {
            line: None,
            message: message.into(),
        }
    }

    fn at(line: usize, message: impl Into<String>) -> Self {
        Self {
            line: Some(line),
            message: message.into(),
        }
    }
}

impl fmt::Display for MapError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.line {
            Some(line) => write!(formatter, "line {line}: {}", self.message),
            None => formatter.write_str(&self.message),
        }
    }
}

impl std::error::Error for MapError {}

/// Keys are the stable names that map files and Scheme share.  Keeping them
/// ASCII and short avoids locale and quoting surprises at the script boundary.
pub fn is_valid_key(key: &str) -> bool {
    !key.is_empty()
        && key.len() <= 64
        && key
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_' || byte == b'-')
}

impl Map {
    /// Read a map from a `.kortr` file.
    pub fn from_file(path: &Path) -> Result<Self, MapError> {
        let source = std::fs::read_to_string(path).map_err(|error| {
            MapError::general(format!("could not read {}: {error}", path.display()))
        })?;

        Self::parse(&source)
    }

    /// Parse the line-oriented `.kortr` map format.
    ///
    /// ```text
    /// map "The Netherlands"
    /// size 1440 810
    /// province groningen "Groningen" land
    /// polygon 960 71  1022 127  1022 187  914 139
    /// ```
    ///
    /// A province may have more than one `polygon` line (for islands, such as
    /// Texel as a ring of Noord-Holland).  The `size` line must come before the
    /// first province.  A `link KEY_A KEY_B` line adds a two-way neighbour link
    /// for a strait, a separate island province, or a sea zone that shares no
    /// edge with the land; links may appear before or after the provinces they
    /// name.
    pub fn parse(source: &str) -> Result<Self, MapError> {
        let mut name = "Unnamed map".to_owned();
        let mut seen_name = false;
        let mut size: Option<(u32, u32)> = None;
        let mut drafts: Vec<ProvinceDraft> = Vec::new();
        let mut province_lines: Vec<usize> = Vec::new();
        let mut links: Vec<(usize, String, String)> = Vec::new();
        let mut keys: HashSet<String> = HashSet::new();
        let mut current: Option<usize> = None;

        for (line_index, raw_line) in source.lines().enumerate() {
            let line = line_index + 1;
            let tokens = tokenize(raw_line).map_err(|message| MapError::at(line, message))?;

            if tokens.is_empty() {
                continue;
            }

            match tokens[0].as_str() {
                "map" => {
                    if tokens.len() != 2 {
                        return Err(MapError::at(line, "map needs one name"));
                    }
                    if seen_name {
                        return Err(MapError::at(line, "map may appear only once"));
                    }
                    if !drafts.is_empty() {
                        return Err(MapError::at(line, "map must come before provinces"));
                    }
                    name = tokens[1].clone();
                    seen_name = true;
                }
                "size" => {
                    if tokens.len() != 3 {
                        return Err(MapError::at(line, "size needs WIDTH HEIGHT"));
                    }
                    if size.is_some() {
                        return Err(MapError::at(line, "size may appear only once"));
                    }
                    let width = parse_dimension(&tokens[1], line, "width")?;
                    let height = parse_dimension(&tokens[2], line, "height")?;
                    size = Some((width, height));
                }
                "province" => {
                    if size.is_none() {
                        return Err(MapError::at(line, "size must come before provinces"));
                    }
                    if tokens.len() != 4 {
                        return Err(MapError::at(line, "province needs KEY \"NAME\" land|sea"));
                    }

                    let key = &tokens[1];
                    if !is_valid_key(key) {
                        return Err(MapError::at(
                            line,
                            format!(
                                "invalid province key `{key}` (use 1-64 ASCII letters, digits, `_` or `-`)"
                            ),
                        ));
                    }
                    if !keys.insert(key.clone()) {
                        return Err(MapError::at(
                            line,
                            format!("duplicate province key `{key}`"),
                        ));
                    }

                    let kind = ProvinceKind::parse(&tokens[3]).ok_or_else(|| {
                        MapError::at(
                            line,
                            format!("unknown province kind `{}` (use land or sea)", tokens[3]),
                        )
                    })?;

                    if drafts.len() >= MAX_PROVINCES {
                        return Err(MapError::at(
                            line,
                            format!("a map can hold at most {MAX_PROVINCES} provinces"),
                        ));
                    }

                    drafts.push(ProvinceDraft {
                        key: key.clone(),
                        name: tokens[2].clone(),
                        kind,
                        polygons: Vec::new(),
                    });
                    province_lines.push(line);
                    current = Some(drafts.len() - 1);
                }
                "polygon" => {
                    let Some((width, height)) = size else {
                        return Err(MapError::at(line, "size must come before polygons"));
                    };
                    let Some(index) = current else {
                        return Err(MapError::at(line, "polygon must follow a province"));
                    };

                    let coordinates = &tokens[1..];
                    if coordinates.len() < 6 || !coordinates.len().is_multiple_of(2) {
                        return Err(MapError::at(
                            line,
                            "polygon needs x y pairs for at least 3 points",
                        ));
                    }

                    let mut points = Vec::with_capacity(coordinates.len() / 2);
                    for [x_token, y_token] in coordinates.as_chunks::<2>().0 {
                        let x = parse_coordinate(x_token, line, "x")?;
                        let y = parse_coordinate(y_token, line, "y")?;

                        if x < 0 || y < 0 || x > width as i32 || y > height as i32 {
                            return Err(MapError::at(
                                line,
                                format!("point ({x}, {y}) is outside the {width}x{height} map"),
                            ));
                        }

                        points.push(Point::new(x, y));
                    }

                    if polygon_area2(&points) == 0 {
                        return Err(MapError::at(
                            line,
                            format!("polygon for province `{}` has zero area", drafts[index].key),
                        ));
                    }

                    drafts[index].polygons.push(points);
                }
                "link" => {
                    if tokens.len() != 3 {
                        return Err(MapError::at(line, "link needs KEY_A KEY_B"));
                    }
                    if tokens[1] == tokens[2] {
                        return Err(MapError::at(line, "link needs two different provinces"));
                    }
                    for key in &tokens[1..3] {
                        if !is_valid_key(key) {
                            return Err(MapError::at(
                                line,
                                format!("invalid province key `{key}` in link"),
                            ));
                        }
                    }
                    links.push((line, tokens[1].clone(), tokens[2].clone()));
                }
                directive => {
                    return Err(MapError::at(
                        line,
                        format!(
                            "unknown directive `{directive}` (expected map, size, province, polygon or link)"
                        ),
                    ));
                }
            }
        }

        let Some((width, height)) = size else {
            return Err(MapError::general("map needs a size WIDTH HEIGHT line"));
        };

        if let Some((index, draft)) = drafts
            .iter()
            .enumerate()
            .find(|(_, draft)| draft.polygons.is_empty())
        {
            return Err(MapError::at(
                province_lines[index],
                format!("province `{}` has no polygon", draft.key),
            ));
        }

        let mut map = Self::from_provinces(&name, width, height, drafts)?;
        map.add_links(links)?;
        Ok(map)
    }

    /// Add the two-way links declared by `link` lines.  Unknown keys and
    /// self-links are errors; a duplicate link is harmless.
    fn add_links(&mut self, links: Vec<(usize, String, String)>) -> Result<(), MapError> {
        for (line, left_key, right_key) in links {
            let left = self.id_of(&left_key).ok_or_else(|| {
                MapError::at(line, format!("link names unknown province `{left_key}`"))
            })?;
            let right = self.id_of(&right_key).ok_or_else(|| {
                MapError::at(line, format!("link names unknown province `{right_key}`"))
            })?;

            if left == right {
                return Err(MapError::at(line, "link needs two different provinces"));
            }

            let left_neighbours = &mut self.provinces[left.index()].neighbors;
            if !left_neighbours.contains(&right) {
                left_neighbours.push(right);
                left_neighbours.sort_unstable();
            }

            let right_neighbours = &mut self.provinces[right.index()].neighbors;
            if !right_neighbours.contains(&left) {
                right_neighbours.push(left);
                right_neighbours.sort_unstable();
            }
        }

        Ok(())
    }

    /// Build a map from provinces already in memory.  Shared edges are turned
    /// into the neighbour graph here; the input order becomes the province IDs.
    pub fn from_provinces(
        name: &str,
        width: u32,
        height: u32,
        drafts: Vec<ProvinceDraft>,
    ) -> Result<Self, MapError> {
        if width == 0 || height == 0 {
            return Err(MapError::general(
                "map width and height must be greater than zero",
            ));
        }
        if width > i32::MAX as u32 || height > i32::MAX as u32 {
            return Err(MapError::general(
                "map width and height must fit in a signed 32-bit integer",
            ));
        }
        if drafts.is_empty() {
            return Err(MapError::general("map needs at least one province"));
        }
        if drafts.len() > MAX_PROVINCES {
            return Err(MapError::general(format!(
                "a map can hold at most {MAX_PROVINCES} provinces"
            )));
        }

        let count = drafts.len();
        let mut keys: HashSet<String> = HashSet::with_capacity(count);
        let mut entries = Vec::with_capacity(count);
        let mut edge_owners: HashMap<(Point, Point), Vec<u16>> = HashMap::new();

        for (index, draft) in drafts.into_iter().enumerate() {
            if !is_valid_key(&draft.key) {
                return Err(MapError::general(format!(
                    "invalid province key `{}`",
                    draft.key
                )));
            }
            if !keys.insert(draft.key.clone()) {
                return Err(MapError::general(format!(
                    "duplicate province key `{}`",
                    draft.key
                )));
            }
            if draft.polygons.is_empty() {
                return Err(MapError::general(format!(
                    "province `{}` has no polygon",
                    draft.key
                )));
            }

            let mut bounds: Option<Bounds> = None;
            for (ring_index, polygon) in draft.polygons.iter().enumerate() {
                if polygon.len() < 3 {
                    return Err(MapError::general(format!(
                        "province `{}` polygon {} needs at least 3 points",
                        draft.key,
                        ring_index + 1
                    )));
                }
                if polygon_area2(polygon) == 0 {
                    return Err(MapError::general(format!(
                        "province `{}` polygon {} has zero area",
                        draft.key,
                        ring_index + 1
                    )));
                }

                for point in polygon {
                    if point.x < 0
                        || point.y < 0
                        || point.x > width as i32
                        || point.y > height as i32
                    {
                        return Err(MapError::general(format!(
                            "province `{}` has point ({}, {}) outside the {width}x{height} map",
                            draft.key, point.x, point.y
                        )));
                    }
                }

                let ring_bounds = Bounds::from_points(polygon).ok_or_else(|| {
                    MapError::general(format!("province `{}` has an empty polygon", draft.key))
                })?;
                match &mut bounds {
                    Some(all) => all.include(ring_bounds),
                    None => bounds = Some(ring_bounds),
                }

                for edge_index in 0..polygon.len() {
                    let a = polygon[edge_index];
                    let b = polygon[(edge_index + 1) % polygon.len()];
                    if a == b {
                        continue;
                    }
                    let edge = if a < b { (a, b) } else { (b, a) };
                    edge_owners.entry(edge).or_default().push(index as u16);
                }
            }

            entries.push((draft, bounds.expect("a province has at least one polygon")));
        }

        let mut neighbours: Vec<Vec<u16>> = vec![Vec::new(); count];
        for owners in edge_owners.values() {
            let mut owners = owners.clone();
            owners.sort_unstable();
            owners.dedup();
            if owners.len() < 2 {
                continue;
            }

            for left in 0..owners.len() {
                for right in (left + 1)..owners.len() {
                    neighbours[owners[left] as usize].push(owners[right]);
                    neighbours[owners[right] as usize].push(owners[left]);
                }
            }
        }

        let mut provinces = Vec::with_capacity(count);
        let mut index_by_key = HashMap::with_capacity(count);

        for (index, (draft, bounds)) in entries.into_iter().enumerate() {
            let mut province_neighbours = std::mem::take(&mut neighbours[index]);
            province_neighbours.sort_unstable();
            province_neighbours.dedup();
            province_neighbours.retain(|neighbour| *neighbour != index as u16);

            let id = ProvinceId(index as u16);
            index_by_key.insert(draft.key.clone(), id);
            provinces.push(Province {
                id,
                key: draft.key,
                name: draft.name,
                kind: draft.kind,
                polygons: draft.polygons,
                neighbors: province_neighbours.into_iter().map(ProvinceId).collect(),
                bounds,
            });
        }

        Ok(Self {
            name: name.to_owned(),
            width,
            height,
            provinces,
            index_by_key,
        })
    }

    pub fn name(&self) -> &str {
        &self.name
    }

    pub fn width(&self) -> u32 {
        self.width
    }

    pub fn height(&self) -> u32 {
        self.height
    }

    pub fn len(&self) -> usize {
        self.provinces.len()
    }

    pub fn is_empty(&self) -> bool {
        self.provinces.is_empty()
    }

    pub fn provinces(&self) -> &[Province] {
        &self.provinces
    }

    pub fn province(&self, id: ProvinceId) -> Option<&Province> {
        self.provinces.get(id.index())
    }

    pub fn province_by_key(&self, key: &str) -> Option<&Province> {
        self.id_of(key).and_then(|id| self.province(id))
    }

    pub fn id_of(&self, key: &str) -> Option<ProvinceId> {
        self.index_by_key.get(key).copied()
    }
}

fn parse_dimension(token: &str, line: usize, label: &str) -> Result<u32, MapError> {
    let value = token.parse::<u32>().map_err(|_| {
        MapError::at(
            line,
            format!("{label} `{token}` is not a positive whole number"),
        )
    })?;

    if value == 0 {
        return Err(MapError::at(
            line,
            format!("{label} must be greater than zero"),
        ));
    }
    if value > i32::MAX as u32 {
        return Err(MapError::at(
            line,
            format!("{label} must fit in a signed 32-bit integer"),
        ));
    }

    Ok(value)
}

fn parse_coordinate(token: &str, line: usize, axis: &str) -> Result<i32, MapError> {
    token.parse::<i32>().map_err(|_| {
        MapError::at(
            line,
            format!("{axis} coordinate `{token}` is not a whole number"),
        )
    })
}

/// Twice the signed area of a ring, using 128-bit arithmetic so extreme
/// coordinates cannot overflow.
fn polygon_area2(points: &[Point]) -> i128 {
    let mut area = 0i128;
    for index in 0..points.len() {
        let a = points[index];
        let b = points[(index + 1) % points.len()];
        area += a.x as i128 * b.y as i128 - b.x as i128 * a.y as i128;
    }
    area
}

/// Split a line into words, with `"quoted strings"`, backslash escapes and
/// `#` comments.  A quoted token can contain spaces.
fn tokenize(line: &str) -> Result<Vec<String>, String> {
    let mut tokens = Vec::new();
    let mut chars = line.chars().peekable();

    while let Some(&character) = chars.peek() {
        if character.is_whitespace() {
            chars.next();
            continue;
        }
        if character == '#' {
            break;
        }

        if character == '"' {
            chars.next();
            let mut token = String::new();
            let mut closed = false;

            while let Some(next) = chars.next() {
                match next {
                    '"' => {
                        closed = true;
                        break;
                    }
                    '\\' => match chars.next() {
                        Some('"') => token.push('"'),
                        Some('\\') => token.push('\\'),
                        Some('n') => token.push('\n'),
                        Some('t') => token.push('\t'),
                        Some(other) => {
                            token.push('\\');
                            token.push(other);
                        }
                        None => return Err("unterminated escape in string".to_owned()),
                    },
                    other => token.push(other),
                }
            }

            if !closed {
                return Err("unterminated quoted string".to_owned());
            }
            if let Some(&next) = chars.peek()
                && !next.is_whitespace()
                && next != '#'
            {
                return Err("expected whitespace after a quoted string".to_owned());
            }

            tokens.push(token);
        } else {
            let mut token = String::new();
            while let Some(&next) = chars.peek() {
                if next.is_whitespace() || next == '#' {
                    break;
                }
                if next == '"' {
                    return Err("unexpected quote inside a bare word".to_owned());
                }
                token.push(next);
                chars.next();
            }
            tokens.push(token);
        }
    }

    Ok(tokens)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn square(key: &str, min_x: i32, min_y: i32, max_x: i32, max_y: i32) -> ProvinceDraft {
        ProvinceDraft::new(
            key,
            key,
            ProvinceKind::Land,
            vec![vec![
                Point::new(min_x, min_y),
                Point::new(max_x, min_y),
                Point::new(max_x, max_y),
                Point::new(min_x, max_y),
            ]],
        )
    }

    #[test]
    fn parses_a_two_by_two_map_and_derives_edge_neighbours() {
        let source = r#"
            # a tiny map
            map "Tiny"
            size 200 100
            province a "Alpha" land
            polygon 0 0 100 0 100 50 0 50
            province b "Beta" land
            polygon 100 0 200 0 200 50 100 50
            province c "Gamma" land
            polygon 0 50 100 50 100 100 0 100
            province d "Delta" land
            polygon 100 50 200 50 200 100 100 100
        "#;

        let map = Map::parse(source).unwrap();
        assert_eq!(map.len(), 4);

        let id = |key| map.id_of(key).unwrap();
        assert_eq!(
            map.province(id("a")).unwrap().neighbors,
            vec![id("b"), id("c")]
        );
        assert_eq!(
            map.province(id("b")).unwrap().neighbors,
            vec![id("a"), id("d")]
        );
        assert_eq!(map.province(id("a")).unwrap().bounds.max_x, 100);
        assert!(!map.province(id("a")).unwrap().neighbors.contains(&id("d")));
    }

    #[test]
    fn parses_quoted_names_comments_and_multiple_rings() {
        let source = r#"
            map "The \"Amber\" Coast" # trailing comment
            size 100 100
            province isle "Isle" land
            polygon 10 10 30 10 30 30 10 30
            polygon 50 50 70 50 70 70 50 70
            province sea "Sea" sea
            polygon 0 0 100 0 100 100 0 100
            # The island rings share no edge with the sea; link it by hand.
            link isle sea
        "#;

        let map = Map::parse(source).unwrap();
        assert_eq!(map.name(), "The \"Amber\" Coast");
        let isle = map.province_by_key("isle").unwrap();
        let sea = map.id_of("sea").unwrap();
        assert_eq!(isle.polygons.len(), 2);
        assert_eq!(isle.neighbors, vec![sea]);
        assert_eq!(map.province(sea).unwrap().neighbors, vec![isle.id]);
    }

    #[test]
    fn links_add_two_way_connections_and_reject_bad_targets() {
        let source = r#"
            size 100 100
            link a b
            province a "A" land
            polygon 0 0 100 0 100 100 0 100
            province b "B" land
            polygon 10 10 20 10 20 20 10 20
        "#;

        let map = Map::parse(source).unwrap();
        let a = map.id_of("a").unwrap();
        let b = map.id_of("b").unwrap();
        assert_eq!(map.province(a).unwrap().neighbors, vec![b]);
        assert_eq!(map.province(b).unwrap().neighbors, vec![a]);

        for (source, expected) in [
            (
                "size 100 100\nlink a b\nprovince a \"A\" land\npolygon 0 0 10 0 10 10 0 10\n",
                "unknown province `b`",
            ),
            ("size 100 100\nlink a a\n", "two different provinces"),
            ("size 100 100\nlink a b c\n", "link needs KEY_A KEY_B"),
        ] {
            let error = Map::parse(source).unwrap_err();
            assert!(error.line.is_some(), "{error}");
            assert!(error.to_string().contains(expected), "{error}");
        }
    }

    #[test]
    fn rejects_bad_input_with_a_line_number() {
        let cases = [
            (
                "size 100 100\nprovince a \"A\" land\npolygon 0 0 50 0\n",
                "at least 3 points",
            ),
            (
                "size 100 100\nprovince a \"A\" land\npolygon 0 0 101 0 0 50\n",
                "outside",
            ),
            (
                "size 100 100\nprovince a \"A\" land\npolygon 0 0 50 0 0 50\nprovince a \"Again\" land\npolygon 50 0 100 0 50 50\n",
                "duplicate",
            ),
            ("province a \"A\" land\n", "size must come before provinces"),
            (
                "size 100 100\npolygon 0 0 1 0 0 1\n",
                "must follow a province",
            ),
            (
                "size 100 100\nprovince a \"A\" land\npolygon 0 0 5 5 10 10\n",
                "zero area",
            ),
        ];

        for (source, expected) in cases {
            let error = Map::parse(source).unwrap_err();
            assert!(error.line.is_some(), "{error}");
            assert!(error.to_string().contains(expected), "{error}");
        }

        let error = Map::parse("size 100 100\nprovince a \"A\" land\n").unwrap_err();
        assert_eq!(error.line, Some(2));
        assert!(error.to_string().contains("no polygon"), "{error}");
    }

    #[test]
    fn validates_keys() {
        assert!(is_valid_key("noord_holland-2"));
        assert!(!is_valid_key(""));
        assert!(!is_valid_key("two words"));
        assert!(!is_valid_key("café"));
        assert!(!is_valid_key(&"a".repeat(65)));
    }

    #[test]
    fn parses_five_thousand_provinces() {
        let columns = 100;
        let rows = 50;
        let mut drafts = Vec::with_capacity(columns * rows);

        for row in 0..rows {
            for column in 0..columns {
                drafts.push(square(
                    &format!("p{row:02}_{column:02}"),
                    (column * 16) as i32,
                    (row * 16) as i32,
                    ((column + 1) * 16) as i32,
                    ((row + 1) * 16) as i32,
                ));
            }
        }

        let map =
            Map::from_provinces("Grid", (columns * 16) as u32, (rows * 16) as u32, drafts).unwrap();
        assert_eq!(map.len(), 5_000);
        // An interior cell has exactly four edge neighbours.
        let interior = map.id_of("p25_50").unwrap();
        assert_eq!(map.province(interior).unwrap().neighbors.len(), 4);
    }
}
