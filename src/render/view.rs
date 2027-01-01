// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Camera transform from map units to window pixels.
//!
//! [`Camera`] is the presentation-side view over a map: it fits the whole map
//! into a frame, pans within the map and zooms around a screen point.  It does
//! not know about provinces or rendering; the software renderer and a future
//! GPU backend use the same transform, and picking inverts it.

use crate::map::Point;

/// Maximum zoom relative to the fit scale.
pub const MAX_ZOOM: f64 = 32.0;

/// Transform from integer map units to continuous frame pixels.
///
/// A camera remembers the map and frame sizes it was made for, so pan, zoom
/// and resize need only the input that changed.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Camera {
    map_width: u32,
    map_height: u32,
    frame_width: u32,
    frame_height: u32,
    scale: f64,
    offset_x: f64,
    offset_y: f64,
}

impl Camera {
    /// Fit the whole `map_width` x `map_height` map inside the frame and
    /// centre it.  The scale is uniform; spare space is letterbox.
    pub fn fit(map_width: u32, map_height: u32, frame_width: u32, frame_height: u32) -> Self {
        let map_width = map_width.max(1);
        let map_height = map_height.max(1);
        let frame_width = frame_width.max(1);
        let frame_height = frame_height.max(1);
        let scale = (f64::from(frame_width) / f64::from(map_width))
            .min(f64::from(frame_height) / f64::from(map_height));
        let scaled_width = f64::from(map_width) * scale;
        let scaled_height = f64::from(map_height) * scale;

        Self {
            map_width,
            map_height,
            frame_width,
            frame_height,
            scale,
            offset_x: (f64::from(frame_width) - scaled_width) / 2.0,
            offset_y: (f64::from(frame_height) - scaled_height) / 2.0,
        }
    }

    /// Frame pixels per map unit.
    pub fn scale(self) -> f64 {
        self.scale
    }

    /// Offset of the map origin in frame pixels.
    pub fn offset(self) -> (f64, f64) {
        (self.offset_x, self.offset_y)
    }

    /// The map and frame sizes this camera was made for.
    pub fn sizes(self) -> (u32, u32, u32, u32) {
        (
            self.map_width,
            self.map_height,
            self.frame_width,
            self.frame_height,
        )
    }

    /// Transform a map point to continuous frame coordinates.
    pub fn map_to_frame(self, point: Point) -> (f64, f64) {
        (
            self.offset_x + f64::from(point.x) * self.scale,
            self.offset_y + f64::from(point.y) * self.scale,
        )
    }

    /// Transform continuous frame coordinates back to map units.
    pub fn frame_to_map(self, x: f64, y: f64) -> (f64, f64) {
        (
            (x - self.offset_x) / self.scale,
            (y - self.offset_y) / self.scale,
        )
    }

    /// Pan by `dx`, `dy` frame pixels, clamped so the map stays in view.
    pub fn pan(self, dx: f64, dy: f64) -> Self {
        let next = Self {
            offset_x: self.offset_x + dx,
            offset_y: self.offset_y + dy,
            ..self
        };
        next.clamped()
    }

    /// Zoom by `factor` around the frame point `(x, y)`, keeping the map
    /// point under that cursor fixed.  The scale is clamped between the fit
    /// scale and [`MAX_ZOOM`] times the fit scale.
    pub fn zoom_at(self, x: f64, y: f64, factor: f64) -> Self {
        self.zoom_at_limited(x, y, factor, MAX_ZOOM)
    }

    /// [`Camera::zoom_at`] with an explicit deepest zoom: `max_zoom` is the
    /// most the scale may multiply the fit scale, never less than 1.
    pub fn zoom_at_limited(self, x: f64, y: f64, factor: f64, max_zoom: f64) -> Self {
        let fit = Self::fit(
            self.map_width,
            self.map_height,
            self.frame_width,
            self.frame_height,
        );
        let max_zoom = if max_zoom.is_finite() {
            max_zoom.max(1.0)
        } else {
            MAX_ZOOM
        };
        let (map_x, map_y) = self.frame_to_map(x, y);
        let scale = (self.scale * factor).clamp(fit.scale, fit.scale * max_zoom);
        let next = Self {
            scale,
            offset_x: x - map_x * scale,
            offset_y: y - map_y * scale,
            ..self
        };
        next.clamped()
    }

    /// Keep the map point at the centre of the frame and the zoom relative to
    /// the fit scale when the window changes size.
    pub fn resize(self, new_width: u32, new_height: u32) -> Self {
        let new_width = new_width.max(1);
        let new_height = new_height.max(1);
        let old_fit = Self::fit(
            self.map_width,
            self.map_height,
            self.frame_width,
            self.frame_height,
        );
        let new_fit = Self::fit(self.map_width, self.map_height, new_width, new_height);
        let zoom = (self.scale / old_fit.scale).clamp(1.0, MAX_ZOOM);
        let (map_x, map_y) = self.frame_to_map(
            f64::from(self.frame_width) / 2.0,
            f64::from(self.frame_height) / 2.0,
        );
        let scale = new_fit.scale * zoom;
        let next = Self {
            frame_width: new_width,
            frame_height: new_height,
            scale,
            offset_x: f64::from(new_width) / 2.0 - map_x * scale,
            offset_y: f64::from(new_height) / 2.0 - map_y * scale,
            ..self
        };
        next.clamped()
    }

    /// True when the camera is showing the whole map at fit scale.
    pub fn is_fit(self) -> bool {
        let fit = Self::fit(
            self.map_width,
            self.map_height,
            self.frame_width,
            self.frame_height,
        );
        (self.scale - fit.scale).abs() < f64::EPSILON
            && (self.offset_x - fit.offset_x).abs() < 1e-6
            && (self.offset_y - fit.offset_y).abs() < 1e-6
    }

    fn clamped(mut self) -> Self {
        let width = f64::from(self.frame_width);
        let height = f64::from(self.frame_height);
        let scaled_width = f64::from(self.map_width) * self.scale;
        let scaled_height = f64::from(self.map_height) * self.scale;

        if scaled_width <= width {
            self.offset_x = (width - scaled_width) / 2.0;
        } else {
            self.offset_x = self.offset_x.clamp(width - scaled_width, 0.0);
        }
        if scaled_height <= height {
            self.offset_y = (height - scaled_height) / 2.0;
        } else {
            self.offset_y = self.offset_y.clamp(height - scaled_height, 0.0);
        }
        self
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fit_centres_and_letterboxes_the_map() {
        let camera = Camera::fit(200, 100, 100, 100);
        assert_eq!(camera.scale(), 0.5);
        assert_eq!(camera.offset(), (0.0, 25.0));
        assert!(camera.is_fit());
        assert_eq!(camera.map_to_frame(Point::new(200, 100)), (100.0, 75.0));
        assert_eq!(camera.frame_to_map(100.0, 75.0), (200.0, 100.0));
    }

    #[test]
    fn zoom_keeps_the_cursor_on_the_same_map_point() {
        let camera = Camera::fit(200, 100, 100, 100);
        let before = camera.frame_to_map(25.0, 50.0);
        let zoomed = camera.zoom_at(25.0, 50.0, 2.0);
        assert!((zoomed.scale() - 1.0).abs() < 1e-9);
        let after = zoomed.frame_to_map(25.0, 50.0);
        assert!((before.0 - after.0).abs() < 1e-6);
        assert!((before.1 - after.1).abs() < 1e-6);
    }

    #[test]
    fn pan_and_zoom_are_clamped_to_the_map() {
        let camera = Camera::fit(200, 100, 100, 100);
        assert!(camera.pan(50.0, 0.0).is_fit());

        let zoomed = camera.zoom_at(50.0, 50.0, 4.0);
        let panned = zoomed.pan(1000.0, 1000.0);
        assert_eq!(panned.offset(), (0.0, 0.0));
        let back = panned.pan(-1000.0, -1000.0);
        assert_eq!(back.offset(), (-300.0, -100.0));

        let tiny = camera.zoom_at(50.0, 50.0, 0.01);
        assert!(tiny.is_fit());
    }

    #[test]
    fn an_explicit_zoom_limit_caps_the_scale() {
        let camera = Camera::fit(200, 100, 100, 100);
        let capped = camera.zoom_at_limited(50.0, 50.0, 100.0, 4.0);
        let fit = Camera::fit(200, 100, 100, 100);
        assert!((capped.scale() / fit.scale() - 4.0).abs() < 1e-9);
        // A limit below the fit scale still lets the map fit, never less.
        let flat = camera.zoom_at_limited(50.0, 50.0, 100.0, 0.1);
        assert!((flat.scale() / fit.scale() - 1.0).abs() < 1e-9);
    }

    #[test]
    fn resize_preserves_the_centre_and_relative_zoom() {
        let camera = Camera::fit(200, 100, 100, 100);
        let zoomed = camera.zoom_at(50.0, 50.0, 2.0);
        let resized = zoomed.resize(200, 200);
        let fit = Camera::fit(200, 100, 200, 200);
        assert!((resized.scale() / fit.scale() - 2.0).abs() < 1e-9);
    }
}
