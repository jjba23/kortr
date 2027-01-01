// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Pixel painting for the window overlay.
//!
//! The window draws its controls and its selected-province label onto the
//! finished software frame.  These are the primitives both use: blended
//! pixels, filled and outlined rectangles, lines and triangles.  Nothing here
//! knows about controls, themes or text.

use crate::campaign::Rgb;
use crate::render::Frame;

/// A rectangle in frame pixels.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Rect {
    pub x0: f32,
    pub y0: f32,
    pub x1: f32,
    pub y1: f32,
}

impl Rect {
    /// A rectangle from its corners, in any order.
    pub fn new(x0: f32, y0: f32, x1: f32, y1: f32) -> Self {
        Self { x0, y0, x1, y1 }
    }

    /// Whether the point `(x, y)` lies inside the rectangle.
    pub fn contains(self, x: f32, y: f32) -> bool {
        x >= self.x0 && x <= self.x1 && y >= self.y0 && y <= self.y1
    }

    /// The middle of the rectangle.
    pub fn center(self) -> (f32, f32) {
        ((self.x0 + self.x1) / 2.0, (self.y0 + self.y1) / 2.0)
    }

    /// The shorter side of the rectangle.
    pub fn size(self) -> f32 {
        (self.x1 - self.x0).min(self.y1 - self.y0)
    }

    /// The same rectangle moved by `dx`, `dy`.
    pub fn shifted(self, dx: f32, dy: f32) -> Self {
        Self {
            x0: self.x0 + dx,
            y0: self.y0 + dy,
            x1: self.x1 + dx,
            y1: self.y1 + dy,
        }
    }
}

/// Blend `color` into the frame at `(x, y)`, ignoring pixels outside it.
pub(crate) fn set_pixel(frame: &mut Frame, x: i32, y: i32, color: Rgb, alpha: f32) {
    if x < 0 || y < 0 || x as u32 >= frame.width || y as u32 >= frame.height {
        return;
    }
    let index = y as usize * frame.width as usize + x as usize;
    let Some(pixel) = frame.pixels.get_mut(index) else {
        return;
    };
    let blend = |from: u8, to: u8| -> u8 {
        (f32::from(from) * (1.0 - alpha) + f32::from(to) * alpha)
            .round()
            .clamp(0.0, 255.0) as u8
    };
    *pixel = Rgb::new(
        blend(pixel.r, color.r),
        blend(pixel.g, color.g),
        blend(pixel.b, color.b),
    );
}

/// Fill a rectangle with `color`, blended at `alpha`.
pub(crate) fn fill_rect(frame: &mut Frame, rect: Rect, color: Rgb, alpha: f32) {
    let x0 = rect.x0.floor() as i32;
    let y0 = rect.y0.floor() as i32;
    let x1 = rect.x1.ceil() as i32;
    let y1 = rect.y1.ceil() as i32;
    for y in y0..y1 {
        for x in x0..x1 {
            set_pixel(frame, x, y, color, alpha);
        }
    }
}

/// Outline a rectangle with `width` pixels of `color`.
pub(crate) fn stroke_rect(frame: &mut Frame, rect: Rect, color: Rgb, width: i32) {
    let x0 = rect.x0.floor() as i32;
    let y0 = rect.y0.floor() as i32;
    let x1 = rect.x1.ceil() as i32;
    let y1 = rect.y1.ceil() as i32;
    for w in 0..width {
        for x in x0 + w..=x1 - 1 - w {
            set_pixel(frame, x, y0 + w, color, 0.95);
            set_pixel(frame, x, y1 - 1 - w, color, 0.95);
        }
        for y in y0 + w..=y1 - 1 - w {
            set_pixel(frame, x0 + w, y, color, 0.95);
            set_pixel(frame, x1 - 1 - w, y, color, 0.95);
        }
    }
}

/// Draw a line of `width` pixels between two points.
pub(crate) fn stroke_line(frame: &mut Frame, a: (f32, f32), b: (f32, f32), color: Rgb, width: i32) {
    let steps = ((b.0 - a.0).abs().max((b.1 - a.1).abs())).ceil().max(1.0) as i32;
    let half = width / 2;
    for step in 0..=steps {
        let t = step as f32 / steps as f32;
        let x = (a.0 + (b.0 - a.0) * t).round() as i32;
        let y = (a.1 + (b.1 - a.1) * t).round() as i32;
        for dy in -half..=half {
            for dx in -half..=half {
                set_pixel(frame, x + dx, y + dy, color, 0.95);
            }
        }
    }
}

/// Fill the triangle made by three points with `color`.
pub(crate) fn fill_triangle(
    frame: &mut Frame,
    p0: (f32, f32),
    p1: (f32, f32),
    p2: (f32, f32),
    color: Rgb,
) {
    let min_x = p0.0.min(p1.0).min(p2.0).floor() as i32;
    let max_x = p0.0.max(p1.0).max(p2.0).ceil() as i32;
    let min_y = p0.1.min(p1.1).min(p2.1).floor() as i32;
    let max_y = p0.1.max(p1.1).max(p2.1).ceil() as i32;
    let edge = |a: (f32, f32), b: (f32, f32), p: (f32, f32)| -> f32 {
        (b.0 - a.0) * (p.1 - a.1) - (b.1 - a.1) * (p.0 - a.0)
    };
    let area = edge(p0, p1, p2);
    if area == 0.0 {
        return;
    }
    for y in min_y..=max_y {
        for x in min_x..=max_x {
            let p = (x as f32 + 0.5, y as f32 + 0.5);
            let e0 = edge(p0, p1, p);
            let e1 = edge(p1, p2, p);
            let e2 = edge(p2, p0, p);
            let inside = if area > 0.0 {
                e0 >= 0.0 && e1 >= 0.0 && e2 >= 0.0
            } else {
                e0 <= 0.0 && e1 <= 0.0 && e2 <= 0.0
            };
            if inside {
                set_pixel(frame, x, y, color, 0.98);
            }
        }
    }
}
