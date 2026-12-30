// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Even-odd scanline filling shared by the map checker and the software
//! renderer.
//!
//! Both sample a regular grid: the checker over map units and the renderer
//! over frame pixels.  A polygon is an outer ring minus the holes cut from it.
//! The outer ring and its holes contribute crossings to the same list, so
//! even-odd pairs leave the hole area untouched.  Edges are half-open in `y`,
//! so a scanline through a vertex counts that vertex once.  Cell `(column,
//! row)` is inside the fill when its centre
//! `((column + 0.5) * scale_x, (row + 0.5) * scale_y)` is inside.

use crate::map::{Point, ProvinceHole};

/// A regular sampling grid in continuous coordinates.
#[derive(Debug, Clone, Copy)]
pub(crate) struct ScanGrid {
    pub(crate) width: usize,
    pub(crate) height: usize,
    pub(crate) scale_x: f64,
    pub(crate) scale_y: f64,
}

/// Visit each horizontal run of grid cells whose centres lie inside `outer`
/// minus the holes that cut it.
///
/// `transform` converts map points to the grid's continuous coordinates.
/// Each run is passed as `(row, start_column, end_column)` with
/// `start_column < end_column`, in ascending row and column order.  Every
/// run lies inside the grid.
pub(crate) fn visit_polygon_spans(
    outer: &[Point],
    holes: &[ProvinceHole],
    outer_index: usize,
    grid: ScanGrid,
    transform: impl Fn(Point) -> (f64, f64),
    mut visit: impl FnMut(usize, usize, usize),
) {
    if outer.len() < 3 {
        return;
    }

    let mut rings: Vec<Vec<(f64, f64)>> = Vec::with_capacity(1 + holes.len());
    rings.push(outer.iter().copied().map(&transform).collect());
    for hole in holes {
        if hole.outer == outer_index && hole.ring.len() >= 3 {
            rings.push(hole.ring.iter().copied().map(&transform).collect());
        }
    }

    let mut min_y = f64::INFINITY;
    let mut max_y = f64::NEG_INFINITY;
    for ring in &rings {
        for &(_, y) in ring {
            min_y = min_y.min(y);
            max_y = max_y.max(y);
        }
    }

    let first_row =
        ((min_y / grid.scale_y - 0.5).floor() as i64).clamp(0, grid.height as i64) as usize;
    let last_row =
        ((max_y / grid.scale_y - 0.5).ceil() as i64).clamp(0, grid.height as i64) as usize;
    let mut crossings: Vec<f64> = Vec::with_capacity(8);

    for row in first_row..last_row {
        let sample_y = (row as f64 + 0.5) * grid.scale_y;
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
            if right <= left {
                continue;
            }
            let start = ((left / grid.scale_x - 0.5).ceil()).clamp(0.0, grid.width as f64) as usize;
            let end = ((right / grid.scale_x - 0.5).ceil()).clamp(0.0, grid.width as f64) as usize;

            if start < end {
                visit(row, start, end);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn square(min_x: i32, min_y: i32, max_x: i32, max_y: i32) -> Vec<Point> {
        vec![
            Point::new(min_x, min_y),
            Point::new(max_x, min_y),
            Point::new(max_x, max_y),
            Point::new(min_x, max_y),
        ]
    }

    fn collect_spans(
        outer: &[Point],
        holes: &[ProvinceHole],
        grid: ScanGrid,
    ) -> Vec<(usize, usize, usize)> {
        let mut spans = Vec::new();
        visit_polygon_spans(
            outer,
            holes,
            0,
            grid,
            |point| (point.x as f64, point.y as f64),
            |row, start, end| spans.push((row, start, end)),
        );
        spans
    }

    #[test]
    fn cuts_holes_out_with_even_odd_spans() {
        let grid = ScanGrid {
            width: 10,
            height: 10,
            scale_x: 1.0,
            scale_y: 1.0,
        };
        let outer = square(0, 0, 10, 10);
        let holes = vec![ProvinceHole {
            outer: 0,
            ring: square(4, 4, 6, 6),
        }];
        let spans = collect_spans(&outer, &holes, grid);
        let expected: Vec<(usize, usize, usize)> = (0..10)
            .flat_map(|row| {
                if row == 4 || row == 5 {
                    vec![(row, 0, 4), (row, 6, 10)]
                } else {
                    vec![(row, 0, 10)]
                }
            })
            .collect();
        assert_eq!(spans, expected);
    }

    #[test]
    fn half_open_rule_includes_the_top_edge_row_and_excludes_the_bottom() {
        let grid = ScanGrid {
            width: 10,
            height: 10,
            scale_x: 1.0,
            scale_y: 1.0,
        };
        // Map y = 1..19 becomes scanline y = 0.5..9.5, so pixel-centre
        // scanlines pass exactly through the top and bottom edges.
        let outer = square(0, 1, 10, 19);
        let mut spans = Vec::new();
        visit_polygon_spans(
            &outer,
            &[],
            0,
            grid,
            |point| (point.x as f64, point.y as f64 * 0.5),
            |row, start, end| spans.push((row, start, end)),
        );
        let expected: Vec<(usize, usize, usize)> = (0..9).map(|row| (row, 0, 10)).collect();
        assert_eq!(spans, expected);
    }
}
