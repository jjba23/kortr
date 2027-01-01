// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! On-screen window controls.
//!
//! The window draws a small high-contrast control cluster over the map so pan,
//! zoom, fit, map-mode and tick actions are available with the mouse, and the
//! same controls can be focused with Tab and activated with Enter for keyboard
//! users.  The renderer stays map-only; this module paints buttons onto the
//! finished software frame and answers hit tests for the window.

use crate::campaign::Rgb;
use crate::render::Frame;

/// One on-screen control button.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Control {
    PanUp,
    PanLeft,
    Fit,
    PanRight,
    PanDown,
    ZoomIn,
    ZoomOut,
    Tick,
    Mode,
}

/// All controls in keyboard focus order.
pub const CONTROLS: [Control; 9] = [
    Control::PanUp,
    Control::PanLeft,
    Control::Fit,
    Control::PanRight,
    Control::PanDown,
    Control::ZoomIn,
    Control::ZoomOut,
    Control::Tick,
    Control::Mode,
];

impl Control {
    /// Short accessible label used in the window title.
    pub fn label(self) -> &'static str {
        match self {
            Self::PanUp => "Pan up",
            Self::PanLeft => "Pan left",
            Self::Fit => "Fit map",
            Self::PanRight => "Pan right",
            Self::PanDown => "Pan down",
            Self::ZoomIn => "Zoom in",
            Self::ZoomOut => "Zoom out",
            Self::Tick => "Advance tick",
            Self::Mode => "Next map mode",
        }
    }
}

/// A button rectangle in frame pixels.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ButtonRect {
    pub x0: f32,
    pub y0: f32,
    pub x1: f32,
    pub y1: f32,
}

impl ButtonRect {
    fn contains(self, x: f32, y: f32) -> bool {
        x >= self.x0 && x <= self.x1 && y >= self.y0 && y <= self.y1
    }

    fn center(self) -> (f32, f32) {
        ((self.x0 + self.x1) / 2.0, (self.y0 + self.y1) / 2.0)
    }

    fn size(self) -> f32 {
        (self.x1 - self.x0).min(self.y1 - self.y0)
    }
}

/// Button layout for a frame of a given size.
#[derive(Debug, Clone)]
pub struct ControlLayout {
    buttons: Vec<(Control, ButtonRect)>,
}

impl ControlLayout {
    /// Place the control cluster at the lower-left corner, sized from the
    /// frame height so the targets stay comfortable on small and large
    /// windows.
    pub fn new(width: u32, height: u32) -> Self {
        let width = width as f32;
        let height = height as f32;
        let size = (height / 16.0).clamp(36.0, 58.0);
        let gap = (size * 0.14).max(3.0);
        let margin = (size * 0.45).max(10.0);
        let x0 = margin;
        let y0 = (height - margin - 3.0 * size - 2.0 * gap).max(margin);
        let cell = |col: f32, row: f32| ButtonRect {
            x0: x0 + col * (size + gap),
            y0: y0 + row * (size + gap),
            x1: x0 + col * (size + gap) + size,
            y1: y0 + row * (size + gap) + size,
        };
        let zoom_x = x0 + 4.0 * (size + gap);
        let action_x = zoom_x + (size + gap);
        let mut buttons = vec![
            (Control::PanUp, cell(1.0, 0.0)),
            (Control::PanLeft, cell(0.0, 1.0)),
            (Control::Fit, cell(1.0, 1.0)),
            (Control::PanRight, cell(2.0, 1.0)),
            (Control::PanDown, cell(1.0, 2.0)),
            (
                Control::ZoomIn,
                ButtonRect {
                    x0: zoom_x,
                    y0,
                    x1: zoom_x + size,
                    y1: y0 + size,
                },
            ),
            (
                Control::ZoomOut,
                ButtonRect {
                    x0: zoom_x,
                    y0: y0 + size + gap,
                    x1: zoom_x + size,
                    y1: y0 + 2.0 * size + gap,
                },
            ),
            (
                Control::Tick,
                ButtonRect {
                    x0: action_x,
                    y0,
                    x1: action_x + size,
                    y1: y0 + size,
                },
            ),
            (
                Control::Mode,
                ButtonRect {
                    x0: action_x,
                    y0: y0 + size + gap,
                    x1: action_x + size,
                    y1: y0 + 2.0 * size + gap,
                },
            ),
        ];
        // Keep the whole cluster inside narrow frames.
        let max_x = buttons.iter().map(|(_, r)| r.x1).fold(0.0f32, f32::max);
        if max_x > width && width > 0.0 {
            let shift = (max_x - width + margin).max(0.0);
            for (_, rect) in &mut buttons {
                rect.x0 -= shift;
                rect.x1 -= shift;
            }
        }
        Self { buttons }
    }

    /// The control under a frame pixel, if any.
    pub fn hit(&self, x: f32, y: f32) -> Option<Control> {
        self.buttons
            .iter()
            .find_map(|(control, rect)| rect.contains(x, y).then_some(*control))
    }

    #[cfg(test)]
    fn rect(&self, control: Control) -> Option<ButtonRect> {
        self.buttons
            .iter()
            .find_map(|(candidate, rect)| (*candidate == control).then_some(*rect))
    }
}

/// Draw the control cluster over the finished frame.  `focused` gets a strong
/// yellow focus ring, `hovered` a lighter button face, and the tick button is
/// dimmed when there are no rules loaded (for example in a replay).
pub fn draw(
    frame: &mut Frame,
    layout: &ControlLayout,
    hovered: Option<Control>,
    focused: Option<Control>,
    tick_enabled: bool,
) {
    for (control, rect) in &layout.buttons {
        let enabled = tick_enabled || *control != Control::Tick;
        let face = if !enabled {
            Rgb::new(22, 26, 32)
        } else if hovered == Some(*control) || focused == Some(*control) {
            Rgb::new(54, 72, 92)
        } else {
            Rgb::new(24, 34, 46)
        };
        let border = if focused == Some(*control) {
            Rgb::new(255, 220, 90)
        } else if hovered == Some(*control) {
            Rgb::new(235, 244, 255)
        } else {
            Rgb::new(150, 168, 186)
        };
        let ink = if enabled {
            Rgb::new(238, 244, 250)
        } else {
            Rgb::new(86, 94, 104)
        };
        fill_rect(frame, *rect, face, 0.82);
        stroke_rect(
            frame,
            *rect,
            border,
            if focused == Some(*control) { 3 } else { 2 },
        );
        draw_icon(frame, *control, *rect, ink);
    }
}

fn draw_icon(frame: &mut Frame, control: Control, rect: ButtonRect, ink: Rgb) {
    let (cx, cy) = rect.center();
    let s = rect.size();
    let r = s * 0.22;
    match control {
        Control::PanUp => fill_triangle(
            frame,
            (cx, cy - r),
            (cx - r, cy + r * 0.8),
            (cx + r, cy + r * 0.8),
            ink,
        ),
        Control::PanDown => fill_triangle(
            frame,
            (cx, cy + r),
            (cx - r, cy - r * 0.8),
            (cx + r, cy - r * 0.8),
            ink,
        ),
        Control::PanLeft => fill_triangle(
            frame,
            (cx - r, cy),
            (cx + r * 0.8, cy - r),
            (cx + r * 0.8, cy + r),
            ink,
        ),
        Control::PanRight => fill_triangle(
            frame,
            (cx + r, cy),
            (cx - r * 0.8, cy - r),
            (cx - r * 0.8, cy + r),
            ink,
        ),
        Control::Fit => {
            let h = s * 0.28;
            stroke_line(frame, (cx - h, cy - h), (cx + h, cy - h), ink, 2);
            stroke_line(frame, (cx + h, cy - h), (cx + h, cy + h), ink, 2);
            stroke_line(frame, (cx + h, cy + h), (cx - h, cy + h), ink, 2);
            stroke_line(frame, (cx - h, cy + h), (cx - h, cy - h), ink, 2);
            stroke_line(frame, (cx - h * 0.45, cy), (cx + h * 0.45, cy), ink, 2);
        }
        Control::ZoomIn => {
            let h = s * 0.28;
            let w = (s * 0.09).max(2.0);
            fill_rect(
                frame,
                ButtonRect {
                    x0: cx - h,
                    y0: cy - w / 2.0,
                    x1: cx + h,
                    y1: cy + w / 2.0,
                },
                ink,
                1.0,
            );
            fill_rect(
                frame,
                ButtonRect {
                    x0: cx - w / 2.0,
                    y0: cy - h,
                    x1: cx + w / 2.0,
                    y1: cy + h,
                },
                ink,
                1.0,
            );
        }
        Control::ZoomOut => {
            let h = s * 0.28;
            let w = (s * 0.09).max(2.0);
            fill_rect(
                frame,
                ButtonRect {
                    x0: cx - h,
                    y0: cy - w / 2.0,
                    x1: cx + h,
                    y1: cy + w / 2.0,
                },
                ink,
                1.0,
            );
        }
        Control::Tick => fill_triangle(
            frame,
            (cx + r, cy),
            (cx - r * 0.75, cy - r),
            (cx - r * 0.75, cy + r),
            ink,
        ),
        Control::Mode => {
            let h = s * 0.26;
            let dot = (s * 0.12).max(3.0);
            for (index, dx) in [-h, 0.0, h].iter().enumerate() {
                let offset = match index {
                    0 => -h * 0.6,
                    2 => h * 0.6,
                    _ => 0.0,
                };
                fill_rect(
                    frame,
                    ButtonRect {
                        x0: cx + dx - dot / 2.0,
                        y0: cy + offset - dot / 2.0,
                        x1: cx + dx + dot / 2.0,
                        y1: cy + offset + dot / 2.0,
                    },
                    ink,
                    1.0,
                );
            }
        }
    }
}

fn set_pixel(frame: &mut Frame, x: i32, y: i32, color: Rgb, alpha: f32) {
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

fn fill_rect(frame: &mut Frame, rect: ButtonRect, color: Rgb, alpha: f32) {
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

fn stroke_rect(frame: &mut Frame, rect: ButtonRect, color: Rgb, width: i32) {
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

fn stroke_line(frame: &mut Frame, a: (f32, f32), b: (f32, f32), color: Rgb, width: i32) {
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

fn fill_triangle(frame: &mut Frame, p0: (f32, f32), p1: (f32, f32), p2: (f32, f32), color: Rgb) {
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::campaign::Campaign;
    use crate::map::{Map, Point, ProvinceDraft, ProvinceKind};
    use crate::render::MapMode;
    use crate::render::software::render_software;

    fn tiny_campaign() -> Campaign {
        let draft = ProvinceDraft::new(
            "a",
            "A",
            ProvinceKind::Land,
            vec![vec![
                Point::new(0, 0),
                Point::new(100, 0),
                Point::new(100, 100),
                Point::new(0, 100),
            ]],
        );
        Campaign::new(Map::from_provinces("Tiny", 100, 100, vec![draft]).unwrap())
    }

    #[test]
    fn buttons_are_hit_testable_and_stay_in_the_frame() {
        let layout = ControlLayout::new(320, 240);
        for control in CONTROLS {
            let rect = layout.rect(control).unwrap();
            assert!(rect.x0 >= 0.0 && rect.y0 >= 0.0);
            assert!(rect.x1 <= 320.0 && rect.y1 <= 240.0);
            let (cx, cy) = rect.center();
            assert_eq!(layout.hit(cx, cy), Some(control));
        }
        assert_eq!(layout.hit(319.0, 0.0), None);
    }

    #[test]
    fn draw_paints_buttons_over_the_frame() {
        let campaign = tiny_campaign();
        let mut frame = render_software(&campaign, 320, 240, MapMode::Terrain).unwrap();
        let before = frame.pixel(20, 200);
        let layout = ControlLayout::new(320, 240);
        draw(
            &mut frame,
            &layout,
            Some(Control::ZoomIn),
            Some(Control::Fit),
            true,
        );
        let rect = layout.rect(Control::Fit).unwrap();
        let (cx, cy) = rect.center();
        assert_ne!(frame.pixel(cx as u32, cy as u32), before);
        // The focused Fit button has a bright yellow border.
        assert_eq!(
            frame.pixel(rect.x0 as u32, rect.y0 as u32),
            Some(Rgb::new(255, 220, 90))
        );
    }
}
