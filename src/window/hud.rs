// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! On-screen window controls and the selected-province label.
//!
//! The window draws a small high-contrast control cluster over the map so pan,
//! zoom, fit, map-mode and tick actions are available with the mouse, and the
//! same controls can be focused with Tab and activated with Enter for keyboard
//! users.  Where the cluster sits, how big it is and what colour it takes come
//! from the window configuration, and the name of the selected province is
//! drawn in a corner as a quiet label.  The renderer stays map-only; this
//! module paints onto the finished software frame and answers hit tests for
//! the window.

use super::config::{LabelSettings, LayoutSettings, Theme};
use super::paint::{Rect, fill_rect, fill_triangle, stroke_line, stroke_rect};
use super::text;
use crate::render::Frame;

/// Which corner of the frame an overlay is anchored to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Corner {
    BottomLeft,
    BottomRight,
    TopLeft,
    TopRight,
}

impl Corner {
    /// Read a corner name from a config file.
    pub fn parse(text: &str) -> Option<Self> {
        match text {
            "bottom-left" => Some(Self::BottomLeft),
            "bottom-right" => Some(Self::BottomRight),
            "top-left" => Some(Self::TopLeft),
            "top-right" => Some(Self::TopRight),
            _ => None,
        }
    }
}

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

/// Button layout for a frame of a given size.
#[derive(Debug, Clone)]
pub struct ControlLayout {
    buttons: Vec<(Control, Rect)>,
}

/// The cluster is six columns wide: the arrow pad, a gap, and the zoom and
/// action pairs.
const CLUSTER_COLUMNS: f32 = 6.0;
/// The cluster is three rows tall.
const CLUSTER_ROWS: f32 = 3.0;

impl ControlLayout {
    /// Place the control cluster in the corner the settings ask for, sized
    /// from the frame height so the targets stay comfortable on small and
    /// large windows.  A hidden cluster has no buttons, so it is neither drawn
    /// nor hit tested.
    pub fn new(width: u32, height: u32, settings: &LayoutSettings) -> Self {
        if !settings.visible {
            return Self {
                buttons: Vec::new(),
            };
        }
        let width = width as f32;
        let height = height as f32;
        let base = (height / 16.0).clamp(36.0, 58.0);
        let size = (base * settings.scale).max(12.0);
        let gap = settings.gap.unwrap_or((size * 0.14).max(3.0));
        let margin = settings.margin.unwrap_or((size * 0.45).max(10.0));
        let cluster_width = CLUSTER_COLUMNS * size + (CLUSTER_COLUMNS - 1.0) * gap;
        let cluster_height = CLUSTER_ROWS * size + (CLUSTER_ROWS - 1.0) * gap;
        let (origin_x, origin_y) = match settings.corner {
            Corner::BottomLeft => (margin, height - margin - cluster_height),
            Corner::BottomRight => (
                width - margin - cluster_width,
                height - margin - cluster_height,
            ),
            Corner::TopLeft => (margin, margin),
            Corner::TopRight => (width - margin - cluster_width, margin),
        };
        // Keep the whole cluster inside the frame, however small it is.
        let x0 = origin_x.clamp(0.0, (width - cluster_width).max(0.0));
        let y0 = origin_y.clamp(0.0, (height - cluster_height).max(0.0));
        let cell = |column: f32, row: f32| {
            Rect::new(
                x0 + column * (size + gap),
                y0 + row * (size + gap),
                x0 + column * (size + gap) + size,
                y0 + row * (size + gap) + size,
            )
        };
        let buttons = vec![
            (Control::PanUp, cell(1.0, 0.0)),
            (Control::PanLeft, cell(0.0, 1.0)),
            (Control::Fit, cell(1.0, 1.0)),
            (Control::PanRight, cell(2.0, 1.0)),
            (Control::PanDown, cell(1.0, 2.0)),
            (Control::ZoomIn, cell(4.0, 0.0)),
            (Control::ZoomOut, cell(4.0, 1.0)),
            (Control::Tick, cell(5.0, 0.0)),
            (Control::Mode, cell(5.0, 1.0)),
        ];
        Self { buttons }
    }

    /// The control under a frame pixel, if any.
    pub fn hit(&self, x: f32, y: f32) -> Option<Control> {
        self.buttons
            .iter()
            .find_map(|(control, rect)| rect.contains(x, y).then_some(*control))
    }

    /// How many buttons the layout holds: zero when the cluster is hidden.
    pub fn len(&self) -> usize {
        self.buttons.len()
    }

    /// Whether the layout has no buttons.
    pub fn is_empty(&self) -> bool {
        self.buttons.is_empty()
    }

    #[cfg(test)]
    fn rect(&self, control: Control) -> Option<Rect> {
        self.buttons
            .iter()
            .find_map(|(candidate, rect)| (*candidate == control).then_some(*rect))
    }
}

/// Draw the control cluster over the finished frame.  `focused` gets a strong
/// focus ring, `hovered` a lighter button face, and the tick button is dimmed
/// when there are no rules loaded (for example in a replay).
pub fn draw(
    frame: &mut Frame,
    layout: &ControlLayout,
    hovered: Option<Control>,
    focused: Option<Control>,
    tick_enabled: bool,
    theme: &Theme,
) {
    for (control, rect) in &layout.buttons {
        let enabled = tick_enabled || *control != Control::Tick;
        let active = hovered == Some(*control) || focused == Some(*control);
        let face = if !enabled {
            theme.face_disabled
        } else if focused == Some(*control) {
            theme.face_focus
        } else if active {
            theme.face_hover
        } else {
            theme.face
        };
        let border = if focused == Some(*control) {
            theme.focus
        } else if hovered == Some(*control) {
            theme.border_hover
        } else {
            theme.border
        };
        let ink = if enabled {
            theme.ink
        } else {
            theme.ink_disabled
        };
        fill_rect(frame, *rect, face, theme.opacity);
        stroke_rect(
            frame,
            *rect,
            border,
            if focused == Some(*control) { 3 } else { 2 },
        );
        draw_icon(frame, *control, *rect, ink);
    }
}

/// Draw the selected province's name in the corner the settings ask for, over
/// a soft backdrop so it stays readable without shouting.
pub fn draw_label(frame: &mut Frame, text: &str, settings: &LabelSettings, theme: &Theme) {
    if !settings.show || text.is_empty() || !text::drawable(text) {
        return;
    }
    let scale = settings.scale.clamp(1, 4);
    let text_width = text::text_width(text, scale);
    let text_height = text::line_height(scale);
    let padding = 4 * scale;
    let width = (text_width + 2 * padding) as f32;
    let height = (text_height + 2 * padding) as f32;
    let frame_width = frame.width as f32;
    let frame_height = frame.height as f32;
    let margin = settings.margin;
    let (corner_x, corner_y) = match settings.corner {
        Corner::BottomLeft => (margin, frame_height - margin - height),
        Corner::BottomRight => (frame_width - margin - width, frame_height - margin - height),
        Corner::TopLeft => (margin, margin),
        Corner::TopRight => (frame_width - margin - width, margin),
    };
    let x0 = corner_x.clamp(0.0, (frame_width - width).max(0.0)) as i32;
    let y0 = corner_y.clamp(0.0, (frame_height - height).max(0.0)) as i32;
    let box_rect = Rect::new(x0 as f32, y0 as f32, x0 as f32 + width, y0 as f32 + height);
    fill_rect(frame, box_rect, theme.label_backdrop, theme.label_opacity);
    text::draw_text(
        frame,
        x0 + padding,
        y0 + padding,
        text,
        scale,
        theme.label_ink,
        1.0,
    );
}

fn draw_icon(frame: &mut Frame, control: Control, rect: Rect, ink: crate::campaign::Rgb) {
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
                Rect::new(cx - h, cy - w / 2.0, cx + h, cy + w / 2.0),
                ink,
                1.0,
            );
            fill_rect(
                frame,
                Rect::new(cx - w / 2.0, cy - h, cx + w / 2.0, cy + h),
                ink,
                1.0,
            );
        }
        Control::ZoomOut => {
            let h = s * 0.28;
            let w = (s * 0.09).max(2.0);
            fill_rect(
                frame,
                Rect::new(cx - h, cy - w / 2.0, cx + h, cy + w / 2.0),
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
                    Rect::new(
                        cx + dx - dot / 2.0,
                        cy + offset - dot / 2.0,
                        cx + dx + dot / 2.0,
                        cy + offset + dot / 2.0,
                    ),
                    ink,
                    1.0,
                );
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::campaign::{Campaign, Rgb};
    use crate::map::{Map, Point, ProvinceDraft, ProvinceKind};
    use crate::render::MapMode;
    use crate::render::software::render_software;
    use crate::window::config::{LabelDetail, Theme};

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
        let layout = ControlLayout::new(320, 240, &LayoutSettings::default());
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
    fn the_cluster_follows_the_configured_corner_and_size() {
        let settings = |corner, scale, margin, gap| LayoutSettings {
            visible: true,
            corner,
            scale,
            margin,
            gap,
        };
        let bottom_left = ControlLayout::new(
            640,
            480,
            &settings(Corner::BottomLeft, 1.0, Some(20.0), Some(6.0)),
        );
        let bottom_right = ControlLayout::new(
            640,
            480,
            &settings(Corner::BottomRight, 1.0, Some(20.0), Some(6.0)),
        );
        let top_left = ControlLayout::new(
            640,
            480,
            &settings(Corner::TopLeft, 1.0, Some(20.0), Some(6.0)),
        );
        let top_right = ControlLayout::new(
            640,
            480,
            &settings(Corner::TopRight, 1.0, Some(20.0), Some(6.0)),
        );
        let pan_left = |layout: &ControlLayout| layout.rect(Control::PanLeft).unwrap();
        assert_eq!(pan_left(&bottom_left).x0, 20.0);
        assert!(pan_left(&bottom_left).y1 < 480.0);
        assert!(pan_left(&bottom_right).x0 > pan_left(&bottom_left).x0);
        assert_eq!(pan_left(&top_right).y0, 20.0 + 36.0 + 6.0);
        assert_eq!(pan_left(&top_right).x0, pan_left(&bottom_right).x0);
        let pan_up = |layout: &ControlLayout| layout.rect(Control::PanUp).unwrap();
        assert_eq!(pan_up(&top_right).y0, 20.0);
        assert_eq!(pan_up(&top_left).y0, 20.0);
        let cluster_shift = -(pan_up(&bottom_left).y0 - 20.0);
        assert_eq!(
            pan_up(&top_left),
            pan_up(&bottom_left).shifted(0.0, cluster_shift)
        );
        assert_eq!(
            pan_left(&top_left),
            pan_left(&bottom_left).shifted(0.0, cluster_shift)
        );
        // The widest part of the cluster ends one margin from the right edge.
        let mode = |layout: &ControlLayout| layout.rect(Control::Mode).unwrap();
        assert_eq!(mode(&bottom_right).x1, 640.0 - 20.0);
        assert_eq!(mode(&top_right).x1, 640.0 - 20.0);
        // Every button stays inside the frame for each corner.
        for layout in [&bottom_left, &bottom_right, &top_left, &top_right] {
            for control in CONTROLS {
                let rect = layout.rect(control).unwrap();
                assert!(rect.x0 >= 0.0 && rect.y0 >= 0.0, "{rect:?}");
                assert!(rect.x1 <= 640.0 && rect.y1 <= 480.0, "{rect:?}");
            }
        }
        // A larger scale makes bigger buttons.
        let big = ControlLayout::new(
            640,
            480,
            &settings(Corner::BottomLeft, 1.5, Some(20.0), Some(6.0)),
        );
        assert!(pan_left(&big).size() > pan_left(&bottom_left).size());
        // A hidden cluster has no buttons and takes no hits.
        let hidden = ControlLayout::new(
            640,
            480,
            &LayoutSettings {
                visible: false,
                ..LayoutSettings::default()
            },
        );
        assert!(hidden.is_empty());
        assert_eq!(hidden.len(), 0);
        assert_eq!(hidden.hit(30.0, 450.0), None);
        // Tiny frames keep the cluster on screen rather than off the edge.
        let tiny = ControlLayout::new(90, 60, &LayoutSettings::default());
        for control in CONTROLS {
            let rect = tiny.rect(control).unwrap();
            assert!(rect.x0 >= 0.0 && rect.y0 >= 0.0, "{rect:?}");
        }
    }

    #[test]
    fn draw_paints_buttons_over_the_frame() {
        let campaign = tiny_campaign();
        let mut frame = render_software(&campaign, 320, 240, MapMode::Terrain).unwrap();
        let before = frame.pixel(20, 200);
        let layout = ControlLayout::new(320, 240, &LayoutSettings::default());
        let theme = Theme::default();
        draw(
            &mut frame,
            &layout,
            Some(Control::ZoomIn),
            Some(Control::Fit),
            true,
            &theme,
        );
        let rect = layout.rect(Control::Fit).unwrap();
        let (cx, cy) = rect.center();
        assert_ne!(frame.pixel(cx as u32, cy as u32), before);
        // The focused Fit button has the theme's focus border.
        assert_eq!(
            frame.pixel(rect.x0 as u32, rect.y0 as u32),
            Some(theme.focus)
        );
    }

    #[test]
    fn the_theme_recolours_the_cluster() {
        let campaign = tiny_campaign();
        let layout = ControlLayout::new(320, 240, &LayoutSettings::default());
        let mut frame = render_software(&campaign, 320, 240, MapMode::Terrain).unwrap();
        let theme = Theme {
            face: Rgb::new(200, 10, 10),
            opacity: 1.0,
            ..Theme::default()
        };
        draw(&mut frame, &layout, None, None, true, &theme);
        let rect = layout.rect(Control::PanUp).unwrap();
        // A pixel just inside the border is the opaque face colour.
        let inside = frame
            .pixel((rect.x0 + 4.0) as u32, (rect.y0 + 4.0) as u32)
            .unwrap();
        assert_eq!(inside, Rgb::new(200, 10, 10));
    }

    #[test]
    fn the_label_draws_the_name_in_its_corner_and_can_be_hidden() {
        let campaign = tiny_campaign();
        let mut frame = render_software(&campaign, 320, 240, MapMode::Political).unwrap();
        let theme = Theme {
            label_ink: Rgb::new(255, 255, 255),
            label_backdrop: Rgb::new(0, 0, 0),
            label_opacity: 1.0,
            ..Theme::default()
        };
        let settings = LabelSettings::default();
        let before = frame.clone();
        draw_label(&mut frame, "Fryslân", &settings, &theme);
        assert_ne!(
            frame.pixels(),
            before.pixels(),
            "the label should paint something"
        );
        // The label sits in the bottom-right corner: the bottom-left controls
        // area and the top of the frame are untouched.
        assert_eq!(frame.pixel(4, 4), before.pixel(4, 4));
        let ink = frame
            .pixels()
            .iter()
            .filter(|pixel| **pixel == Rgb::new(255, 255, 255))
            .count();
        assert!(
            ink > 20,
            "expected the name to be drawn, found {ink} ink pixels"
        );

        // Hidden labels and names the font cannot draw leave the frame alone.
        let mut hidden = before.clone();
        draw_label(
            &mut hidden,
            "Fryslân",
            &LabelSettings {
                show: false,
                ..settings
            },
            &theme,
        );
        assert_eq!(hidden.pixels(), before.pixels());
        let mut other_script = before.clone();
        draw_label(&mut other_script, "Київ", &settings, &theme);
        assert_eq!(other_script.pixels(), before.pixels());

        // The detail setting is applied by the window, which passes the text.
        assert_eq!(LabelDetail::Name, LabelSettings::default().detail);
    }
}
