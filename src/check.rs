// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Map checking: gaps, overlaps, connectivity, missing neighbours and rule
//! keys.
//!
//! [`Map::check`] inspects a loaded map without changing it.  Geometry is
//! sampled on a deterministic grid at one sample per map unit when the map
//! fits in [`MAX_CHECK_SAMPLES`] cells, and at a scaled resolution otherwise.
//! That catches uncovered gaps, overlapping land provinces, a sea province
//! declared after land that covers it, land provinces that touch without
//! becoming neighbours, and provinces outside the main neighbour component.
//!
//! Overlap rules follow the map's paint order.  An earlier sea zone under a
//! later land province is the normal base-sea pattern and is not an overlap.
//! Two land provinces that overlap, two sea provinces that overlap, or a sea
//! province declared after land that covers it are reported.
//!
//! [`Scenario::check`] adds a rules probe.  It runs `setup` and one tick in a
//! throwaway campaign while engine callbacks record rejected province and
//! realm keys, so keys that break the rules script are reported without
//! touching a real save.  Keys used only by later ticks or by unused code are
//! not seen.

use std::collections::{BTreeSet, HashSet};
use std::fmt;

use crate::campaign::Campaign;
use crate::map::{EMPTY_PROVINCE_ID, Map, Point, Province, ProvinceKind};
use crate::scenario::{Scenario, step_tick};
pub use crate::script::KeyProblem;
use crate::script::{ScriptEngine, end_key_capture, start_key_capture};

/// Largest geometry sampling grid used by [`Map::check`].
pub const MAX_CHECK_SAMPLES: usize = 4_000_000;

/// One problem found by the map checker.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CheckIssue {
    /// An uncovered area inside the map bounds.  Coordinates are map units;
    /// on a scaled grid the rectangle is the approximate sampled gap.
    Gap {
        x: i32,
        y: i32,
        width: u32,
        height: u32,
    },
    /// Two provinces overlap in paint order in a way the map does not allow.
    Overlap { first: String, second: String },
    /// A province is outside the largest neighbour component.
    Unreachable { province: String },
    /// Two land provinces touch along a border or overlap but are not
    /// neighbours in the topology graph.
    MissingNeighbour { first: String, second: String },
    /// A rules callback was given a province or realm key that it rejected.
    RuleKey {
        callback: String,
        key: String,
        problem: KeyProblem,
    },
    /// The rules file failed to load or run during the checker probe.
    RuleScript { message: String },
}

impl fmt::Display for CheckIssue {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Gap {
                x,
                y,
                width,
                height,
            } => write!(formatter, "gap at ({x}, {y}) with size {width}x{height}"),
            Self::Overlap { first, second } => {
                write!(
                    formatter,
                    "overlap: provinces `{first}` and `{second}` overlap"
                )
            }
            Self::Unreachable { province } => write!(
                formatter,
                "unreachable province: `{province}` is not in the main neighbour component"
            ),
            Self::MissingNeighbour { first, second } => write!(
                formatter,
                "missing neighbours: `{first}` and `{second}` touch but are not neighbours"
            ),
            Self::RuleKey {
                callback,
                key,
                problem,
            } => match problem {
                KeyProblem::InvalidProvince => write!(
                    formatter,
                    "rule key: callback `{callback}` uses invalid province key `{key}`"
                ),
                KeyProblem::UnknownProvince => write!(
                    formatter,
                    "rule key: callback `{callback}` uses unknown province key `{key}`"
                ),
                KeyProblem::InvalidRealm => write!(
                    formatter,
                    "rule key: callback `{callback}` uses invalid realm key `{key}`"
                ),
            },
            Self::RuleScript { message } => write!(formatter, "rule script failed: {message}"),
        }
    }
}

/// The result of checking a map or a scenario.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct CheckReport {
    /// Problems in deterministic order.  An empty list means the map is
    /// clean.
    pub issues: Vec<CheckIssue>,
}

impl CheckReport {
    /// True when the checker found no issues.
    pub fn is_ok(&self) -> bool {
        self.issues.is_empty()
    }
}

impl fmt::Display for CheckReport {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.issues.is_empty() {
            return formatter.write_str("check: ok");
        }
        for (index, issue) in self.issues.iter().enumerate() {
            if index > 0 {
                formatter.write_str("\n")?;
            }
            write!(formatter, "{issue}")?;
        }
        Ok(())
    }
}

/// Check a map without changing it; see [`Map::check`].
pub fn check_map(map: &Map) -> CheckReport {
    map.check()
}

impl Map {
    /// Check the map for gaps, overlaps, unreachable provinces and missing
    /// neighbours.  The map stays unchanged.  Geometry uses a deterministic
    /// sample grid of at most [`MAX_CHECK_SAMPLES`] cells; maps larger than
    /// that are sampled at a reduced resolution.
    pub fn check(&self) -> CheckReport {
        check_geometry(self)
    }
}

impl Scenario {
    /// Check the scenario's map and probe its `rules.scm` for rejected keys.
    ///
    /// The map checks are the same as [`Map::check`].  The rules probe creates
    /// a throwaway campaign, loads the rules, calls `setup`, sets the clock to
    /// 1, dispatches any tick-1 events and calls `tick` at tick 1.  Every
    /// province or realm key rejected by an engine callback is reported as a
    /// [`CheckIssue::RuleKey`].  A rules failure is reported as
    /// [`CheckIssue::RuleScript`].  No real campaign, save or log is changed.
    pub fn check(&self) -> CheckReport {
        let mut report = self.map().check();
        let mut campaign = Campaign::new(self.map().clone());
        let engine = match ScriptEngine::new() {
            Ok(engine) => engine,
            Err(error) => {
                report.issues.push(CheckIssue::RuleScript {
                    message: format!("could not start the rules engine: {error}"),
                });
                return report;
            }
        };

        start_key_capture();
        let mut script_error = None;
        if let Err(error) = engine.load_scenario(&mut campaign, self.rules_path()) {
            script_error = Some(error.to_string());
        } else if let Err(error) = step_tick(&engine, &mut campaign, 1) {
            script_error = Some(error.to_string());
        }
        let captured = end_key_capture();

        let mut seen: HashSet<(String, String, KeyProblem)> = HashSet::new();
        for (callback, key, problem) in captured {
            if seen.insert((callback.to_owned(), key.clone(), problem)) {
                report.issues.push(CheckIssue::RuleKey {
                    callback: callback.to_owned(),
                    key,
                    problem,
                });
            }
        }
        if let Some(message) = script_error {
            report.issues.push(CheckIssue::RuleScript { message });
        }
        report
    }
}

/// A deterministic sampling grid over the map rectangle.
#[derive(Debug, Clone, Copy)]
struct SampleGrid {
    width: usize,
    height: usize,
    scale_x: f64,
    scale_y: f64,
}

impl SampleGrid {
    fn for_map(map: &Map) -> Self {
        let map_width = map.width() as u64;
        let map_height = map.height() as u64;
        let samples = map_width * map_height;
        if samples <= MAX_CHECK_SAMPLES as u64 {
            return Self {
                width: map.width() as usize,
                height: map.height() as usize,
                scale_x: 1.0,
                scale_y: 1.0,
            };
        }

        let ratio = (MAX_CHECK_SAMPLES as f64 / samples as f64).sqrt();
        let mut width =
            ((map_width as f64 * ratio).floor() as u64).clamp(1, MAX_CHECK_SAMPLES as u64) as usize;
        let mut height = ((map_height as f64 * ratio).floor() as u64)
            .clamp(1, MAX_CHECK_SAMPLES as u64) as usize;
        while width.saturating_mul(height) > MAX_CHECK_SAMPLES {
            if width >= height && width > 1 {
                width -= 1;
            } else if height > 1 {
                height -= 1;
            } else {
                break;
            }
        }

        Self {
            width,
            height,
            scale_x: map.width() as f64 / width as f64,
            scale_y: map.height() as f64 / height as f64,
        }
    }
}

const NO_OWNER_LINK: u32 = u32::MAX;

#[derive(Clone, Copy)]
struct ExtraOwner {
    province: u16,
    next: u32,
}

/// The owners of each sample cell in one layer.  `first` stores the common
/// single-owner case without per-cell allocation; `extras` is a linked list
/// of additional owners on cells where provinces overlap.
struct CellOwners {
    first: Vec<u16>,
    extra_head: Vec<u32>,
    extras: Vec<ExtraOwner>,
}

impl CellOwners {
    fn new(cells: usize) -> Self {
        Self {
            first: vec![EMPTY_PROVINCE_ID; cells],
            extra_head: vec![NO_OWNER_LINK; cells],
            extras: Vec::new(),
        }
    }

    fn is_empty(&self, cell: usize) -> bool {
        self.first[cell] == EMPTY_PROVINCE_ID
    }

    fn collect(&self, cell: usize, owners: &mut Vec<u16>) {
        owners.clear();
        let first = self.first[cell];
        if first == EMPTY_PROVINCE_ID {
            return;
        }
        owners.push(first);
        let mut link = self.extra_head[cell];
        while link != NO_OWNER_LINK {
            let extra = self.extras[link as usize];
            owners.push(extra.province);
            link = extra.next;
        }
    }

    /// Add `province` after every earlier owner in this layer and record an
    /// overlap with each one.  A province that visits the same cell twice is
    /// not added twice.
    fn add(&mut self, cell: usize, province: u16, overlaps: &mut BTreeSet<(usize, usize)>) {
        let first = self.first[cell];
        if first == EMPTY_PROVINCE_ID {
            self.first[cell] = province;
            return;
        }
        if first == province {
            return;
        }
        overlaps.insert(ordered(first as usize, province as usize));
        let mut link = self.extra_head[cell];
        while link != NO_OWNER_LINK {
            let extra = self.extras[link as usize];
            if extra.province == province {
                return;
            }
            overlaps.insert(ordered(extra.province as usize, province as usize));
            link = extra.next;
        }
        let next = self.extra_head[cell];
        self.extras.push(ExtraOwner { province, next });
        debug_assert!(self.extras.len() <= u32::MAX as usize);
        self.extra_head[cell] = (self.extras.len() - 1) as u32;
    }

    /// Record overlaps between `province` and every owner of this layer in the
    /// cell, without adding `province`.
    fn note_overlaps(&self, cell: usize, province: u16, overlaps: &mut BTreeSet<(usize, usize)>) {
        let first = self.first[cell];
        if first == EMPTY_PROVINCE_ID {
            return;
        }
        if first != province {
            overlaps.insert(ordered(first as usize, province as usize));
        }
        let mut link = self.extra_head[cell];
        while link != NO_OWNER_LINK {
            let extra = self.extras[link as usize];
            if extra.province != province {
                overlaps.insert(ordered(extra.province as usize, province as usize));
            }
            link = extra.next;
        }
    }
}

fn check_geometry(map: &Map) -> CheckReport {
    let grid = SampleGrid::for_map(map);
    let cell_count = grid.width * grid.height;
    let mut sea_owners = CellOwners::new(cell_count);
    let mut land_owners = CellOwners::new(cell_count);
    let mut overlap_pairs: BTreeSet<(usize, usize)> = BTreeSet::new();
    let provinces = map.provinces();

    for (index, province) in provinces.iter().enumerate() {
        debug_assert!(index < u16::MAX as usize);
        let province_id = index as u16;
        let province_kind = province.kind;
        visit_province_cells(province, &grid, |cell| match province_kind {
            ProvinceKind::Land => {
                land_owners.add(cell, province_id, &mut overlap_pairs);
            }
            ProvinceKind::Sea => {
                // Earlier sea under later land is the normal base-sea pattern.
                // A sea province declared after land paints over every land
                // owner in the cell, so report it against all of them.
                land_owners.note_overlaps(cell, province_id, &mut overlap_pairs);
                sea_owners.add(cell, province_id, &mut overlap_pairs);
            }
        });
    }

    let mut report = CheckReport::default();

    for &(first, second) in &overlap_pairs {
        report.issues.push(CheckIssue::Overlap {
            first: provinces[first].key.clone(),
            second: provinces[second].key.clone(),
        });
    }

    let mut neighbour_pairs: HashSet<(u16, u16)> = HashSet::new();
    for province in provinces {
        for neighbour in &province.neighbors {
            neighbour_pairs.insert(ordered(province.id.0, neighbour.0));
        }
    }

    let mut missing_candidates: BTreeSet<(usize, usize)> = BTreeSet::new();
    let mut owners_here = Vec::new();
    let mut owners_there = Vec::new();
    for row in 0..grid.height {
        for column in 0..grid.width {
            let cell = row * grid.width + column;
            land_owners.collect(cell, &mut owners_here);
            if owners_here.is_empty() {
                continue;
            }
            if column + 1 < grid.width {
                land_owners.collect(cell + 1, &mut owners_there);
                note_missing_pairs(
                    &owners_here,
                    &owners_there,
                    &overlap_pairs,
                    &neighbour_pairs,
                    &mut missing_candidates,
                );
            }
            if row + 1 < grid.height {
                land_owners.collect(cell + grid.width, &mut owners_there);
                note_missing_pairs(
                    &owners_here,
                    &owners_there,
                    &overlap_pairs,
                    &neighbour_pairs,
                    &mut missing_candidates,
                );
            }
        }
    }
    for (first, second) in missing_candidates {
        // On a scaled grid two samples can be adjacent across a gap narrower
        // than one sample.  Only report a pair when its borders actually share
        // a segment of positive length.
        if !provinces_share_border(&provinces[first], &provinces[second]) {
            continue;
        }
        report.issues.push(CheckIssue::MissingNeighbour {
            first: provinces[first].key.clone(),
            second: provinces[second].key.clone(),
        });
    }

    for province in unreachable_provinces(map) {
        report.issues.push(CheckIssue::Unreachable {
            province: provinces[province].key.clone(),
        });
    }

    for (min_column, max_column, min_row, max_row) in
        gap_components(&grid, &sea_owners, &land_owners)
    {
        let x = grid_to_map_floor(min_column, grid.width, map.width());
        let y = grid_to_map_floor(min_row, grid.height, map.height());
        let right = grid_to_map_ceil(max_column + 1, grid.width, map.width());
        let bottom = grid_to_map_ceil(max_row + 1, grid.height, map.height());
        report.issues.push(CheckIssue::Gap {
            x,
            y,
            width: right.saturating_sub(x as u32),
            height: bottom.saturating_sub(y as u32),
        });
    }

    report
}

fn ordered<T: Ord>(first: T, second: T) -> (T, T) {
    if first <= second {
        (first, second)
    } else {
        (second, first)
    }
}

fn note_missing_neighbour(
    first: u16,
    second: u16,
    overlap_pairs: &BTreeSet<(usize, usize)>,
    neighbour_pairs: &HashSet<(u16, u16)>,
    missing_pairs: &mut BTreeSet<(usize, usize)>,
) {
    if first == EMPTY_PROVINCE_ID || second == EMPTY_PROVINCE_ID || first == second {
        return;
    }
    let pair = ordered(first as usize, second as usize);
    if overlap_pairs.contains(&pair) || neighbour_pairs.contains(&ordered(first, second)) {
        return;
    }
    missing_pairs.insert(pair);
}

fn note_missing_pairs(
    first_owners: &[u16],
    second_owners: &[u16],
    overlap_pairs: &BTreeSet<(usize, usize)>,
    neighbour_pairs: &HashSet<(u16, u16)>,
    missing_pairs: &mut BTreeSet<(usize, usize)>,
) {
    for &first in first_owners {
        for &second in second_owners {
            note_missing_neighbour(first, second, overlap_pairs, neighbour_pairs, missing_pairs);
        }
    }
}

/// True when two provinces have polygon or hole edges that are collinear and
/// overlap by a segment of positive length.  A single shared corner is not a
/// neighbour border.
fn provinces_share_border(first: &Province, second: &Province) -> bool {
    if first.bounds.max_x < second.bounds.min_x
        || second.bounds.max_x < first.bounds.min_x
        || first.bounds.max_y < second.bounds.min_y
        || second.bounds.max_y < first.bounds.min_y
    {
        return false;
    }
    for left_ring in province_rings(first) {
        if left_ring.len() < 2 {
            continue;
        }
        for right_ring in province_rings(second) {
            if right_ring.len() < 2 {
                continue;
            }
            for (a, b) in ring_edges(left_ring) {
                if a == b {
                    continue;
                }
                for (c, d) in ring_edges(right_ring) {
                    if c == d {
                        continue;
                    }
                    if collinear_segments_overlap(a, b, c, d) {
                        return true;
                    }
                }
            }
        }
    }
    false
}

fn province_rings(province: &Province) -> impl Iterator<Item = &[Point]> + '_ {
    province
        .polygons
        .iter()
        .map(Vec::as_slice)
        .chain(province.holes.iter().map(|hole| hole.ring.as_slice()))
}

fn ring_edges(ring: &[Point]) -> impl Iterator<Item = (Point, Point)> + '_ {
    (0..ring.len()).map(move |index| (ring[index], ring[(index + 1) % ring.len()]))
}

fn border_orientation(a: Point, b: Point, c: Point) -> i128 {
    (b.x as i128 - a.x as i128) * (c.y as i128 - a.y as i128)
        - (b.y as i128 - a.y as i128) * (c.x as i128 - a.x as i128)
}

fn collinear_segments_overlap(a: Point, b: Point, c: Point, d: Point) -> bool {
    if border_orientation(a, b, c) != 0 || border_orientation(a, b, d) != 0 {
        return false;
    }
    if a.x != b.x {
        let left_min = a.x.min(b.x);
        let left_max = a.x.max(b.x);
        let right_min = c.x.min(d.x);
        let right_max = c.x.max(d.x);
        left_max > right_min && right_max > left_min
    } else {
        let left_min = a.y.min(b.y);
        let left_max = a.y.max(b.y);
        let right_min = c.y.min(d.y);
        let right_max = c.y.max(d.y);
        left_max > right_min && right_max > left_min
    }
}

/// Visit every grid cell whose centre lies inside `province`, using the same
/// even-odd scanline rule as the software renderer, including hole rings.
fn visit_province_cells(province: &Province, grid: &SampleGrid, mut visit: impl FnMut(usize)) {
    let mut crossings: Vec<f64> = Vec::with_capacity(16);
    for (outer_index, polygon) in province.polygons.iter().enumerate() {
        if polygon.len() < 3 {
            continue;
        }
        let mut rings: Vec<&[Point]> = Vec::with_capacity(1 + province.holes.len());
        rings.push(polygon.as_slice());
        for hole in &province.holes {
            if hole.outer == outer_index && hole.ring.len() >= 3 {
                rings.push(hole.ring.as_slice());
            }
        }

        let min_y = polygon.iter().map(|point| point.y).min().unwrap_or(0);
        let max_y = polygon.iter().map(|point| point.y).max().unwrap_or(0);
        let first_row = (((min_y as f64) / grid.scale_y - 0.5).floor() as i64)
            .clamp(0, grid.height as i64) as usize;
        let last_row = (((max_y as f64) / grid.scale_y - 0.5).ceil() as i64)
            .clamp(0, grid.height as i64) as usize;

        for row in first_row..last_row {
            let sample_y = (row as f64 + 0.5) * grid.scale_y;
            crossings.clear();
            for ring in &rings {
                for index in 0..ring.len() {
                    let a = ring[index];
                    let b = ring[(index + 1) % ring.len()];
                    let ay = a.y as f64;
                    let by = b.y as f64;
                    let crosses =
                        (ay <= sample_y && sample_y < by) || (by <= sample_y && sample_y < ay);
                    if crosses {
                        let t = (sample_y - ay) / (by - ay);
                        crossings.push(a.x as f64 + t * (b.x as f64 - a.x as f64));
                    }
                }
            }
            crossings.sort_by(|left, right| left.total_cmp(right));
            let row_base = row * grid.width;
            for [left, right] in crossings.as_chunks::<2>().0 {
                if right <= left {
                    continue;
                }
                let start =
                    ((left / grid.scale_x - 0.5).ceil()).clamp(0.0, grid.width as f64) as usize;
                let end =
                    ((right / grid.scale_x - 0.5).ceil()).clamp(0.0, grid.width as f64) as usize;
                for column in start..end {
                    visit(row_base + column);
                }
            }
        }
    }
}

/// Connected components of uncovered sample cells, as inclusive grid
/// coordinates `(min_column, max_column, min_row, max_row)` in scan order.
fn gap_components(
    grid: &SampleGrid,
    sea_owners: &CellOwners,
    land_owners: &CellOwners,
) -> Vec<(usize, usize, usize, usize)> {
    let mut visited = vec![false; grid.width * grid.height];
    let mut components = Vec::new();
    let mut stack: Vec<(usize, usize)> = Vec::new();

    for row in 0..grid.height {
        for column in 0..grid.width {
            let cell = row * grid.width + column;
            if visited[cell] || !sea_owners.is_empty(cell) || !land_owners.is_empty(cell) {
                continue;
            }
            visited[cell] = true;
            stack.clear();
            stack.push((column, row));
            let (mut min_column, mut max_column) = (column, column);
            let (mut min_row, mut max_row) = (row, row);
            while let Some((current_column, current_row)) = stack.pop() {
                min_column = min_column.min(current_column);
                max_column = max_column.max(current_column);
                min_row = min_row.min(current_row);
                max_row = max_row.max(current_row);
                let neighbours = [
                    (
                        current_column.wrapping_sub(1),
                        current_row,
                        current_column > 0,
                    ),
                    (
                        current_column + 1,
                        current_row,
                        current_column + 1 < grid.width,
                    ),
                    (current_column, current_row.wrapping_sub(1), current_row > 0),
                    (
                        current_column,
                        current_row + 1,
                        current_row + 1 < grid.height,
                    ),
                ];
                for (next_column, next_row, in_bounds) in neighbours {
                    if !in_bounds {
                        continue;
                    }
                    let next_cell = next_row * grid.width + next_column;
                    if !visited[next_cell]
                        && sea_owners.is_empty(next_cell)
                        && land_owners.is_empty(next_cell)
                    {
                        visited[next_cell] = true;
                        stack.push((next_column, next_row));
                    }
                }
            }
            components.push((min_column, max_column, min_row, max_row));
        }
    }
    components
}

fn grid_to_map_floor(index: usize, grid_length: usize, map_length: u32) -> i32 {
    ((index as u64 * map_length as u64) / grid_length as u64) as i32
}

fn grid_to_map_ceil(index: usize, grid_length: usize, map_length: u32) -> u32 {
    ((index as u64 * map_length as u64).div_ceil(grid_length as u64)) as u32
}

/// Provinces outside the largest neighbour component.  Ties between equally
/// large components go to the component with the earliest province.
fn unreachable_provinces(map: &Map) -> Vec<usize> {
    let count = map.len();
    let provinces = map.provinces();
    let mut visited = vec![false; count];
    let mut main_component: Vec<usize> = Vec::new();

    for start in 0..count {
        if visited[start] {
            continue;
        }
        let mut members = Vec::new();
        let mut stack = vec![start];
        visited[start] = true;
        while let Some(index) = stack.pop() {
            members.push(index);
            for neighbour in &provinces[index].neighbors {
                let neighbour = neighbour.index();
                if neighbour < count && !visited[neighbour] {
                    visited[neighbour] = true;
                    stack.push(neighbour);
                }
            }
        }
        members.sort_unstable();
        if members.len() > main_component.len() {
            main_component = members;
        }
    }

    let in_main: HashSet<usize> = main_component.into_iter().collect();
    (0..count)
        .filter(|index| !in_main.contains(index))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::map::{Map, Point, ProvinceDraft, ProvinceKind};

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

    fn sea(key: &str, min_x: i32, min_y: i32, max_x: i32, max_y: i32) -> ProvinceDraft {
        ProvinceDraft::new(
            key,
            key,
            ProvinceKind::Sea,
            vec![vec![
                Point::new(min_x, min_y),
                Point::new(max_x, min_y),
                Point::new(max_x, max_y),
                Point::new(min_x, max_y),
            ]],
        )
    }

    #[test]
    fn clean_map_has_no_issues() {
        let map = Map::from_provinces(
            "Clean",
            100,
            50,
            vec![
                sea("water", 0, 0, 100, 50),
                square("west", 0, 0, 50, 50),
                square("east", 50, 0, 100, 50),
            ],
        )
        .unwrap();
        let report = map.check();
        assert!(report.is_ok(), "{report}");
    }

    #[test]
    fn reports_gaps_with_map_coordinates() {
        let map = Map::from_provinces(
            "Gap",
            100,
            50,
            vec![square("west", 0, 0, 50, 50), square("east", 60, 0, 100, 50)],
        )
        .unwrap();
        let report = map.check();
        assert!(
            report.issues.contains(&CheckIssue::Gap {
                x: 50,
                y: 0,
                width: 10,
                height: 50,
            }),
            "{report}"
        );
    }

    #[test]
    fn reports_land_overlap_but_allows_sea_under_land() {
        let allowed = Map::parse(
            "'(map (size 100 50)\n  (province water (name \"Water\") (kind sea) (polygon 0 0 100 0 100 50 0 50))\n  (province land (name \"Land\") (kind land) (polygon 10 10 60 10 60 40 10 40))\n  (link water land))",
        )
        .unwrap();
        assert!(allowed.check().is_ok(), "{}", allowed.check());

        let overlapping = Map::from_provinces(
            "Overlap",
            100,
            50,
            vec![
                square("first", 0, 0, 60, 50),
                square("second", 40, 0, 100, 50),
            ],
        )
        .unwrap();
        let report = overlapping.check();
        assert!(
            report.issues.contains(&CheckIssue::Overlap {
                first: "first".to_owned(),
                second: "second".to_owned(),
            }),
            "{report}"
        );
    }

    #[test]
    fn reports_sea_painted_over_land_as_overlap() {
        let map = Map::from_provinces(
            "Order",
            100,
            50,
            vec![square("land", 0, 0, 100, 50), sea("flood", 0, 0, 100, 50)],
        )
        .unwrap();
        let report = map.check();
        assert!(
            report.issues.contains(&CheckIssue::Overlap {
                first: "land".to_owned(),
                second: "flood".to_owned(),
            }),
            "{report}"
        );
    }

    #[test]
    fn reports_unreachable_provinces_and_missing_neighbours() {
        let mut touch = square("touch", 100, 0, 150, 50);
        // Split the shared edge with an extra collinear vertex so beta and
        // touch are geometrically adjacent without a complete shared edge.
        touch.polygons = vec![vec![
            Point::new(100, 0),
            Point::new(150, 0),
            Point::new(150, 50),
            Point::new(100, 50),
            Point::new(100, 25),
        ]];
        let map = Map::from_provinces(
            "Broken",
            200,
            50,
            vec![
                square("alpha", 0, 0, 50, 50),
                square("beta", 50, 0, 100, 50),
                touch,
                square("island", 170, 0, 200, 50),
            ],
        )
        .unwrap();
        let report = map.check();
        assert!(
            report.issues.contains(&CheckIssue::MissingNeighbour {
                first: "beta".to_owned(),
                second: "touch".to_owned(),
            }),
            "{report}"
        );
        assert!(
            report.issues.contains(&CheckIssue::Unreachable {
                province: "island".to_owned(),
            }),
            "{report}"
        );
    }

    #[test]
    fn split_edges_report_missing_neighbours() {
        let mut top = square("top", 0, 0, 50, 50);
        top.polygons = vec![vec![
            Point::new(0, 0),
            Point::new(50, 0),
            Point::new(50, 50),
            Point::new(25, 50),
            Point::new(0, 50),
        ]];
        let bottom = square("bottom", 0, 50, 50, 100);
        let map = Map::from_provinces("Split", 50, 100, vec![top, bottom]).unwrap();
        // The extra collinear vertex means no complete shared edge, so the
        // provinces touch without becoming neighbours.
        let report = map.check();
        assert!(
            report.issues.contains(&CheckIssue::MissingNeighbour {
                first: "top".to_owned(),
                second: "bottom".to_owned(),
            }),
            "{report}"
        );
    }

    #[test]
    fn reports_every_pair_in_a_three_way_overlap() {
        let map = Map::from_provinces(
            "Triple",
            100,
            50,
            vec![
                square("a", 0, 0, 60, 50),
                square("b", 40, 0, 100, 50),
                square("c", 45, 0, 50, 50),
            ],
        )
        .unwrap();
        let report = map.check();
        for (first, second) in [("a", "b"), ("a", "c"), ("b", "c")] {
            assert!(
                report.issues.contains(&CheckIssue::Overlap {
                    first: first.to_owned(),
                    second: second.to_owned(),
                }),
                "missing overlap {first}/{second}: {report}"
            );
        }
        assert_eq!(
            report
                .issues
                .iter()
                .filter(|issue| matches!(issue, CheckIssue::Overlap { .. }))
                .count(),
            3,
            "{report}"
        );
    }

    #[test]
    fn reports_sea_sea_overlap() {
        let map = Map::from_provinces(
            "Sea overlap",
            100,
            50,
            vec![sea("first", 0, 0, 60, 50), sea("second", 40, 0, 100, 50)],
        )
        .unwrap();
        let report = map.check();
        assert!(
            report.issues.contains(&CheckIssue::Overlap {
                first: "first".to_owned(),
                second: "second".to_owned(),
            }),
            "{report}"
        );
    }

    #[test]
    fn scaled_grid_does_not_invent_missing_neighbours_across_a_gap() {
        let map = Map::from_provinces(
            "Large gap",
            4000,
            2000,
            vec![
                square("left", 0, 0, 100, 2000),
                square("right", 101, 0, 4000, 2000),
            ],
        )
        .unwrap();
        let report = map.check();
        assert!(
            !report
                .issues
                .iter()
                .any(|issue| matches!(issue, CheckIssue::MissingNeighbour { .. })),
            "{report}"
        );
    }

    #[test]
    fn scaled_grid_still_reports_real_overlaps_and_gaps() {
        let overlapping = Map::from_provinces(
            "Large overlap",
            4000,
            2000,
            vec![
                square("a", 0, 0, 2100, 2000),
                square("b", 1900, 0, 4000, 2000),
            ],
        )
        .unwrap();
        let report = overlapping.check();
        assert!(
            report.issues.contains(&CheckIssue::Overlap {
                first: "a".to_owned(),
                second: "b".to_owned(),
            }),
            "{report}"
        );

        let gapped = Map::from_provinces(
            "Large gap",
            4000,
            2000,
            vec![
                square("left", 0, 0, 1500, 2000),
                square("right", 2500, 0, 4000, 2000),
            ],
        )
        .unwrap();
        let report = gapped.check();
        assert!(
            report
                .issues
                .iter()
                .any(|issue| matches!(issue, CheckIssue::Gap { .. })),
            "{report}"
        );
    }
}
