// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Window controls, camera and theme configuration.
//!
//! The interactive window's movement, camera, on-screen controls and colours
//! are policy, so they live in a readable text file rather than in the code.
//! [`WindowConfig`] holds the key bindings, the camera steps, the control
//! layout, the selected-province label and the theme; [`WindowConfig::parse`]
//! reads the `kortr-window 1` format with line-numbered errors, and
//! [`WindowConfig::default`] is the behaviour the window ships with.
//!
//! A window config can come from `window.conf` beside the scenario's maps or
//! from `--window-config FILE` on the command line.

use std::fmt;
use std::path::Path;

use winit::keyboard::KeyCode;

use super::hud::Corner;
use crate::campaign::Rgb;
use crate::render::MapMode;
use crate::save::tokenize;

/// The config format written by this build.
pub const CONFIG_VERSION: u32 = 1;
/// The name of a window config inside a scenario directory.
pub const CONFIG_FILE_NAME: &str = "window.conf";

/// Why a window config could not be read or understood.
#[derive(Debug)]
pub struct ConfigError {
    line: Option<usize>,
    message: String,
}

impl ConfigError {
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

impl fmt::Display for ConfigError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.line {
            Some(line) => write!(formatter, "window config line {line}: {}", self.message),
            None => write!(formatter, "window config: {}", self.message),
        }
    }
}

impl std::error::Error for ConfigError {}

/// What a key, mouse gesture or on-screen control does.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Action {
    PanUp,
    PanLeft,
    PanRight,
    PanDown,
    ZoomIn,
    ZoomOut,
    Fit,
    NextMode,
    Mode(MapMode),
    Tick,
    ClearFocus,
    FocusNext,
    FocusPrevious,
    Activate,
    Quit,
}

impl Action {
    /// The action's name in the config file and in messages.
    pub fn name(self) -> &'static str {
        match self {
            Self::PanUp => "pan-up",
            Self::PanLeft => "pan-left",
            Self::PanRight => "pan-right",
            Self::PanDown => "pan-down",
            Self::ZoomIn => "zoom-in",
            Self::ZoomOut => "zoom-out",
            Self::Fit => "fit",
            Self::NextMode => "next-mode",
            Self::Mode(MapMode::Political) => "mode-political",
            Self::Mode(MapMode::Terrain) => "mode-terrain",
            Self::Mode(MapMode::Culture) => "mode-culture",
            Self::Mode(MapMode::Religion) => "mode-religion",
            Self::Mode(MapMode::Country) => "mode-country",
            Self::Tick => "tick",
            Self::ClearFocus => "clear-focus",
            Self::FocusNext => "focus-next",
            Self::FocusPrevious => "focus-previous",
            Self::Activate => "activate",
            Self::Quit => "quit",
        }
    }

    fn parse(name: &str) -> Option<Self> {
        let action = match name {
            "pan-up" => Self::PanUp,
            "pan-left" => Self::PanLeft,
            "pan-right" => Self::PanRight,
            "pan-down" => Self::PanDown,
            "zoom-in" => Self::ZoomIn,
            "zoom-out" => Self::ZoomOut,
            "fit" => Self::Fit,
            "next-mode" => Self::NextMode,
            "mode-political" => Self::Mode(MapMode::Political),
            "mode-terrain" => Self::Mode(MapMode::Terrain),
            "mode-culture" => Self::Mode(MapMode::Culture),
            "mode-religion" => Self::Mode(MapMode::Religion),
            "mode-country" => Self::Mode(MapMode::Country),
            "tick" => Self::Tick,
            "clear-focus" => Self::ClearFocus,
            "focus-next" => Self::FocusNext,
            "focus-previous" => Self::FocusPrevious,
            "activate" => Self::Activate,
            "quit" => Self::Quit,
            _ => return None,
        };
        Some(action)
    }

    /// Whether the action needs something to act on right now.  A key bound to
    /// both `activate` and `tick` activates the focused control when there is
    /// one and advances the clock when there is not.
    fn applicable(self, has_focus: bool) -> bool {
        match self {
            Self::Activate | Self::ClearFocus => has_focus,
            _ => true,
        }
    }
}

/// Every action the config file can bind, in documentation order.
pub const ACTIONS: [Action; 19] = [
    Action::PanUp,
    Action::PanLeft,
    Action::PanDown,
    Action::PanRight,
    Action::ZoomIn,
    Action::ZoomOut,
    Action::Fit,
    Action::NextMode,
    Action::Mode(MapMode::Political),
    Action::Mode(MapMode::Terrain),
    Action::Mode(MapMode::Culture),
    Action::Mode(MapMode::Religion),
    Action::Mode(MapMode::Country),
    Action::Tick,
    Action::ClearFocus,
    Action::FocusNext,
    Action::FocusPrevious,
    Action::Activate,
    Action::Quit,
];

/// One key binding: the action a physical key performs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Binding {
    pub action: Action,
    pub key: KeyCode,
    /// Whether the binding needs Shift held.  A plain binding of the same key
    /// also answers Shift unless a `Shift+` binding exists.
    pub shift: bool,
}

/// Which mouse button pans, selects or does nothing.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MouseButtonSetting {
    Left,
    Middle,
    Right,
    None,
}

impl MouseButtonSetting {
    fn parse(value: &str) -> Option<Self> {
        match value {
            "left" => Some(Self::Left),
            "middle" => Some(Self::Middle),
            "right" => Some(Self::Right),
            "none" => Some(Self::None),
            _ => None,
        }
    }
}

/// Camera and movement settings.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct CameraSettings {
    /// Frame pixels moved by one pan key press or pan button.
    pub pan_step: f64,
    /// Factor one zoom-in step multiplies the scale by.
    pub zoom_in: f64,
    /// Factor one zoom-out step multiplies the scale by.
    pub zoom_out: f64,
    /// Factor one wheel line multiplies the scale by.
    pub wheel_step: f64,
    /// Maximum zoom relative to the fit scale.
    pub zoom_limit: f64,
    /// Whether dragging with the drag button pans the map.
    pub drag_pan: bool,
    /// Whether the wheel zooms.
    pub wheel_zoom: bool,
    /// The button that drags the map.
    pub drag_button: MouseButtonSetting,
    /// The button that selects a province.
    pub select_button: MouseButtonSetting,
    /// Drag distance in pixels below which a press selects instead of panning.
    pub select_threshold: f64,
}

impl Default for CameraSettings {
    fn default() -> Self {
        Self {
            pan_step: 48.0,
            zoom_in: 1.25,
            zoom_out: 0.8,
            wheel_step: 1.15,
            zoom_limit: crate::render::view::MAX_ZOOM,
            drag_pan: true,
            wheel_zoom: true,
            drag_button: MouseButtonSetting::Left,
            select_button: MouseButtonSetting::Left,
            select_threshold: 4.0,
        }
    }
}

/// On-screen control cluster settings.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct LayoutSettings {
    /// Whether the control cluster is drawn and hit tested.
    pub visible: bool,
    /// Which corner of the frame holds the cluster.
    pub corner: Corner,
    /// Multiplier for the button size.
    pub scale: f32,
    /// Gap from the frame edge in pixels, or `None` for the automatic one.
    pub margin: Option<f32>,
    /// Gap between buttons in pixels, or `None` for the automatic one.
    pub gap: Option<f32>,
}

impl Default for LayoutSettings {
    fn default() -> Self {
        Self {
            visible: true,
            corner: Corner::BottomLeft,
            scale: 1.0,
            margin: None,
            gap: None,
        }
    }
}

/// What the selected-province label shows.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LabelDetail {
    /// The province's name only.
    Name,
    /// The province's stable key only.
    Key,
    /// The name followed by the key in parentheses.
    Both,
}

impl LabelDetail {
    fn parse(value: &str) -> Option<Self> {
        match value {
            "name" => Some(Self::Name),
            "key" => Some(Self::Key),
            "both" => Some(Self::Both),
            _ => None,
        }
    }
}

/// Selected-province label settings.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct LabelSettings {
    /// Whether the label is drawn at all.
    pub show: bool,
    /// Which corner of the frame holds the label.
    pub corner: Corner,
    /// Pixels per font dot, from 1 to 4.
    pub scale: i32,
    /// Gap from the frame edge in pixels.
    pub margin: f32,
    /// What the label says about the selected province.
    pub detail: LabelDetail,
}

impl Default for LabelSettings {
    fn default() -> Self {
        Self {
            show: true,
            corner: Corner::BottomRight,
            scale: 1,
            margin: 16.0,
            detail: LabelDetail::Name,
        }
    }
}

/// Colours and opacity of the overlay.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Theme {
    pub face: Rgb,
    pub face_hover: Rgb,
    pub face_focus: Rgb,
    pub face_disabled: Rgb,
    pub border: Rgb,
    pub border_hover: Rgb,
    pub focus: Rgb,
    pub ink: Rgb,
    pub ink_disabled: Rgb,
    pub label_ink: Rgb,
    pub label_backdrop: Rgb,
    /// Opacity of the button faces, from 0 to 1.
    pub opacity: f32,
    /// Opacity of the label backdrop, from 0 to 1.
    pub label_opacity: f32,
}

impl Default for Theme {
    fn default() -> Self {
        Self {
            face: Rgb::new(24, 34, 46),
            face_hover: Rgb::new(54, 72, 92),
            face_focus: Rgb::new(54, 72, 92),
            face_disabled: Rgb::new(22, 26, 32),
            border: Rgb::new(150, 168, 186),
            border_hover: Rgb::new(235, 244, 255),
            focus: Rgb::new(255, 220, 90),
            ink: Rgb::new(238, 244, 250),
            ink_disabled: Rgb::new(86, 94, 104),
            label_ink: Rgb::new(200, 210, 222),
            label_backdrop: Rgb::new(16, 20, 27),
            opacity: 0.82,
            label_opacity: 0.55,
        }
    }
}

/// Everything a window reads from its configuration.
#[derive(Debug, Clone, PartialEq)]
pub struct WindowConfig {
    pub bindings: Vec<Binding>,
    pub camera: CameraSettings,
    pub layout: LayoutSettings,
    pub label: LabelSettings,
    pub theme: Theme,
}

impl Default for WindowConfig {
    fn default() -> Self {
        let mut bindings = Vec::new();
        let mut bind = |action: Action, keys: &[KeyName]| {
            for key in keys {
                bindings.push(Binding {
                    action,
                    key: key.code,
                    shift: key.shift,
                });
            }
        };
        bind(Action::PanUp, &[key("ArrowUp"), key("W")]);
        bind(Action::PanLeft, &[key("ArrowLeft"), key("A")]);
        bind(Action::PanDown, &[key("ArrowDown"), key("S")]);
        bind(Action::PanRight, &[key("ArrowRight"), key("D")]);
        bind(Action::ZoomIn, &[key("Equal"), key("NumpadAdd")]);
        bind(Action::ZoomOut, &[key("Minus"), key("NumpadSubtract")]);
        bind(Action::Fit, &[key("F"), key("Home")]);
        bind(Action::NextMode, &[key("M")]);
        bind(Action::Mode(MapMode::Political), &[key("Digit1")]);
        bind(Action::Mode(MapMode::Terrain), &[key("Digit2")]);
        bind(Action::Mode(MapMode::Culture), &[key("Digit3")]);
        bind(Action::Mode(MapMode::Religion), &[key("Digit4")]);
        bind(Action::Mode(MapMode::Country), &[key("Digit5")]);
        bind(Action::FocusNext, &[key("Tab")]);
        bind(Action::FocusPrevious, &[key("Shift+Tab")]);
        bind(
            Action::Activate,
            &[key("Enter"), key("NumpadEnter"), key("Space")],
        );
        bind(Action::Tick, &[key("Space")]);
        bind(Action::ClearFocus, &[key("Escape")]);
        bind(Action::Quit, &[key("Escape"), key("Q")]);
        Self {
            bindings,
            camera: CameraSettings::default(),
            layout: LayoutSettings::default(),
            label: LabelSettings::default(),
            theme: Theme::default(),
        }
    }
}

/// A key with the optional Shift modifier written as `Shift+KEY`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct KeyName {
    code: KeyCode,
    shift: bool,
}

fn key(name: &str) -> KeyName {
    parse_key(name).unwrap_or_else(|| panic!("default binding `{name}` is not a key"))
}

impl WindowConfig {
    /// Read a `kortr-window 1` document.
    pub fn parse(source: &str) -> Result<Self, ConfigError> {
        let mut config = Self::default();
        let mut bound: Vec<Action> = Vec::new();
        let mut header_seen = false;

        for (index, raw_line) in source.lines().enumerate() {
            let line = index + 1;
            let tokens = tokenize(raw_line).map_err(|message| ConfigError::at(line, message))?;
            let Some(first) = tokens.first() else {
                continue;
            };
            if !header_seen {
                if first != "kortr-window" {
                    return Err(ConfigError::at(
                        line,
                        format!(
                            "window config must start with `kortr-window {CONFIG_VERSION}`, found `{first}`"
                        ),
                    ));
                }
                if tokens.len() != 2 {
                    return Err(ConfigError::at(line, "kortr-window needs a version number"));
                }
                let version = tokens[1].parse::<u32>().map_err(|_| {
                    ConfigError::at(line, format!("`{}` is not a version number", tokens[1]))
                })?;
                if version != CONFIG_VERSION {
                    return Err(ConfigError::at(
                        line,
                        format!(
                            "unsupported window config version {version} (this build reads version {CONFIG_VERSION})"
                        ),
                    ));
                }
                header_seen = true;
                continue;
            }
            if first == "kortr-window" {
                return Err(ConfigError::at(line, "kortr-window may appear only once"));
            }
            let value = |position: usize, label: &str| -> Result<&str, ConfigError> {
                tokens
                    .get(position)
                    .map(String::as_str)
                    .ok_or_else(|| ConfigError::at(line, format!("`{first}` needs a {label}")))
            };
            match first.as_str() {
                "bind" => {
                    if tokens.len() < 3 {
                        return Err(ConfigError::at(
                            line,
                            "bind needs an action and at least one key",
                        ));
                    }
                    let action = Action::parse(&tokens[1]).ok_or_else(|| {
                        ConfigError::at(line, format!("unknown action `{}`", tokens[1]))
                    })?;
                    // The first `bind` for an action replaces its default keys;
                    // later ones add to them.
                    if !bound.contains(&action) {
                        bound.push(action);
                        config.bindings.retain(|binding| binding.action != action);
                    }
                    for name in &tokens[2..] {
                        let key = parse_key(name).ok_or_else(|| {
                            ConfigError::at(line, format!("unknown key `{name}`"))
                        })?;
                        config.bindings.push(Binding {
                            action,
                            key: key.code,
                            shift: key.shift,
                        });
                    }
                }
                "camera" => {
                    let name = value(1, "setting")?;
                    let setting = value(2, "value")?;
                    let number = |label: &str| -> Result<f64, ConfigError> {
                        let parsed = setting.parse::<f64>().map_err(|_| {
                            ConfigError::at(
                                line,
                                format!("`{label}` needs a number, found `{setting}`"),
                            )
                        })?;
                        if !parsed.is_finite() {
                            return Err(ConfigError::at(
                                line,
                                format!("`{label}` must be a finite number"),
                            ));
                        }
                        Ok(parsed)
                    };
                    let positive = |label: &str| -> Result<f64, ConfigError> {
                        let parsed = number(label)?;
                        if parsed <= 0.0 {
                            return Err(ConfigError::at(
                                line,
                                format!("`{label}` must be greater than zero"),
                            ));
                        }
                        Ok(parsed)
                    };
                    match name {
                        "pan-step" => config.camera.pan_step = positive(name)?,
                        "zoom-in" => config.camera.zoom_in = positive(name)?,
                        "zoom-out" => config.camera.zoom_out = positive(name)?,
                        "wheel-step" => config.camera.wheel_step = positive(name)?,
                        "zoom-limit" => {
                            let limit = positive(name)?;
                            if limit < 1.0 {
                                return Err(ConfigError::at(
                                    line,
                                    "`zoom-limit` cannot be below 1 (no zoom beyond the fit)",
                                ));
                            }
                            config.camera.zoom_limit = limit;
                        }
                        "drag-pan" => config.camera.drag_pan = parse_on_off(setting, line)?,
                        "wheel-zoom" => config.camera.wheel_zoom = parse_on_off(setting, line)?,
                        "drag-button" => {
                            config.camera.drag_button = MouseButtonSetting::parse(setting)
                                .ok_or_else(|| {
                                    ConfigError::at(
                                        line,
                                        format!(
                                            "unknown mouse button `{setting}` (use left, middle, right or none)"
                                        ),
                                    )
                                })?
                        }
                        "select-button" => {
                            config.camera.select_button = MouseButtonSetting::parse(setting)
                                .ok_or_else(|| {
                                    ConfigError::at(
                                        line,
                                        format!(
                                            "unknown mouse button `{setting}` (use left, middle, right or none)"
                                        ),
                                    )
                                })?
                        }
                        "select-threshold" => {
                            let threshold = number(name)?;
                            if threshold < 0.0 {
                                return Err(ConfigError::at(
                                    line,
                                    "`select-threshold` cannot be negative",
                                ));
                            }
                            config.camera.select_threshold = threshold;
                        }
                        other => {
                            return Err(ConfigError::at(
                                line,
                                format!(
                                    "unknown camera setting `{other}` (expected pan-step, zoom-in, zoom-out, wheel-step, zoom-limit, drag-pan, wheel-zoom, drag-button, select-button or select-threshold)"
                                ),
                            ));
                        }
                    }
                }
                "layout" => {
                    let name = value(1, "setting")?;
                    let setting = value(2, "value")?;
                    match name {
                        "visible" => config.layout.visible = parse_on_off(setting, line)?,
                        "corner" => config.layout.corner = parse_corner(setting, line)?,
                        "scale" => config.layout.scale = parse_scale(setting, line)?,
                        "margin" => config.layout.margin = Some(parse_pixels(setting, line, name)?),
                        "gap" => config.layout.gap = Some(parse_pixels(setting, line, name)?),
                        other => {
                            return Err(ConfigError::at(
                                line,
                                format!(
                                    "unknown layout setting `{other}` (expected visible, corner, scale, margin or gap)"
                                ),
                            ));
                        }
                    }
                }
                "label" => {
                    let name = value(1, "setting")?;
                    let setting = value(2, "value")?;
                    match name {
                        "show" => config.label.show = parse_on_off(setting, line)?,
                        "corner" => config.label.corner = parse_corner(setting, line)?,
                        "scale" => {
                            let scale = setting.parse::<i32>().map_err(|_| {
                                ConfigError::at(
                                    line,
                                    format!("`scale` needs a whole number, found `{setting}`"),
                                )
                            })?;
                            if !(1..=4).contains(&scale) {
                                return Err(ConfigError::at(line, "`scale` must be 1 to 4"));
                            }
                            config.label.scale = scale;
                        }
                        "margin" => config.label.margin = parse_pixels(setting, line, name)?,
                        "detail" => {
                            config.label.detail = LabelDetail::parse(setting).ok_or_else(|| {
                                ConfigError::at(
                                    line,
                                    format!(
                                        "unknown label detail `{setting}` (use name, key or both)"
                                    ),
                                )
                            })?
                        }
                        other => {
                            return Err(ConfigError::at(
                                line,
                                format!(
                                    "unknown label setting `{other}` (expected show, corner, scale, margin or detail)"
                                ),
                            ));
                        }
                    }
                }
                "theme" => {
                    let name = value(1, "setting")?;
                    // `#` starts a comment, so a bare colour is cut off: name
                    // the quoting rule instead of just saying the value is
                    // missing.
                    let setting = tokens.get(2).map(String::as_str).ok_or_else(|| {
                        ConfigError::at(
                            line,
                            format!(
                                "`theme {name}` needs a value; quote a colour (\"#rrggbb\") because `#` starts a comment"
                            ),
                        )
                    })?;
                    let colour = |label: &str| -> Result<Rgb, ConfigError> {
                        Rgb::from_hex(setting).ok_or_else(|| {
                            ConfigError::at(
                                line,
                                format!("`{label}` needs a colour like #rrggbb, found `{setting}`"),
                            )
                        })
                    };
                    match name {
                        "face" => config.theme.face = colour(name)?,
                        "face-hover" => config.theme.face_hover = colour(name)?,
                        "face-focus" => config.theme.face_focus = colour(name)?,
                        "face-disabled" => config.theme.face_disabled = colour(name)?,
                        "border" => config.theme.border = colour(name)?,
                        "border-hover" => config.theme.border_hover = colour(name)?,
                        "focus" => config.theme.focus = colour(name)?,
                        "ink" => config.theme.ink = colour(name)?,
                        "ink-disabled" => config.theme.ink_disabled = colour(name)?,
                        "label-ink" => config.theme.label_ink = colour(name)?,
                        "label-backdrop" => config.theme.label_backdrop = colour(name)?,
                        "opacity" => config.theme.opacity = parse_opacity(setting, line, name)?,
                        "label-opacity" => {
                            config.theme.label_opacity = parse_opacity(setting, line, name)?
                        }
                        other => {
                            return Err(ConfigError::at(
                                line,
                                format!(
                                    "unknown theme setting `{other}` (expected face, face-hover, face-focus, face-disabled, border, border-hover, focus, ink, ink-disabled, opacity, label-ink, label-backdrop or label-opacity)"
                                ),
                            ));
                        }
                    }
                }
                other => {
                    return Err(ConfigError::at(
                        line,
                        format!("unknown window config form `{other}`"),
                    ));
                }
            }
        }

        if !header_seen {
            return Err(ConfigError::general(format!(
                "window config must start with `kortr-window {CONFIG_VERSION}`"
            )));
        }
        Ok(config)
    }

    /// Read a window config from `path`, naming the file in any error.
    pub fn from_file(path: &Path) -> Result<Self, ConfigError> {
        let source = std::fs::read_to_string(path).map_err(|error| {
            ConfigError::general(format!("could not read {}: {error}", path.display()))
        })?;
        Self::parse(&source)
            .map_err(|error| ConfigError::general(format!("{}: {error}", path.display())))
    }

    /// The action a key press performs, given whether a control has focus.
    /// Bindings are tried in declaration order, and actions that need
    /// something to act on are skipped when nothing is focused.
    pub fn resolve(&self, key: KeyCode, shift: bool, has_focus: bool) -> Option<Action> {
        let mut exact = None;
        let mut loose = None;
        for binding in &self.bindings {
            if binding.key != key || !binding.action.applicable(has_focus) {
                continue;
            }
            if binding.shift == shift {
                exact.get_or_insert(binding.action);
            } else if !binding.shift && shift {
                loose.get_or_insert(binding.action);
            }
        }
        exact.or(loose)
    }
}

fn parse_on_off(value: &str, line: usize) -> Result<bool, ConfigError> {
    match value {
        "on" => Ok(true),
        "off" => Ok(false),
        other => Err(ConfigError::at(
            line,
            format!("expected on or off, found `{other}`"),
        )),
    }
}

fn parse_corner(value: &str, line: usize) -> Result<Corner, ConfigError> {
    Corner::parse(value).ok_or_else(|| {
        ConfigError::at(
            line,
            format!(
                "unknown corner `{value}` (use bottom-left, bottom-right, top-left or top-right)"
            ),
        )
    })
}

fn parse_scale(value: &str, line: usize) -> Result<f32, ConfigError> {
    let scale = value
        .parse::<f32>()
        .map_err(|_| ConfigError::at(line, format!("expected a number, found `{value}`")))?;
    if !scale.is_finite() || scale <= 0.0 || scale > 8.0 {
        return Err(ConfigError::at(
            line,
            format!("`scale` must be greater than zero and at most 8, found `{value}`"),
        ));
    }
    Ok(scale)
}

fn parse_pixels(value: &str, line: usize, label: &str) -> Result<f32, ConfigError> {
    let pixels = value
        .parse::<f32>()
        .map_err(|_| ConfigError::at(line, format!("`{label}` needs a number, found `{value}`")))?;
    if !pixels.is_finite() || !(0.0..=4096.0).contains(&pixels) {
        return Err(ConfigError::at(
            line,
            format!("`{label}` must be between 0 and 4096 pixels, found `{value}`"),
        ));
    }
    Ok(pixels)
}

fn parse_opacity(value: &str, line: usize, label: &str) -> Result<f32, ConfigError> {
    let opacity = value
        .parse::<f32>()
        .map_err(|_| ConfigError::at(line, format!("`{label}` needs a number, found `{value}`")))?;
    if !opacity.is_finite() || !(0.0..=1.0).contains(&opacity) {
        return Err(ConfigError::at(
            line,
            format!("`{label}` must be between 0 and 1, found `{value}`"),
        ));
    }
    Ok(opacity)
}

/// Keys by name: single letters and digits, then the named keys.
fn parse_key(name: &str) -> Option<KeyName> {
    let (shift, rest) = match name
        .strip_prefix("Shift+")
        .or_else(|| name.strip_prefix("shift+"))
    {
        Some(rest) => (true, rest),
        None => (false, name),
    };
    let lower = rest.to_ascii_lowercase();
    if lower.len() == 1 {
        let letter = lower.chars().next()?;
        if letter.is_ascii_alphabetic() {
            let offset = (letter as u8) - b'a';
            return Some(KeyName {
                code: LETTER_KEYS[offset as usize],
                shift,
            });
        }
        if letter.is_ascii_digit() {
            let offset = (letter as u8) - b'0';
            return Some(KeyName {
                code: DIGIT_KEYS[offset as usize],
                shift,
            });
        }
    }
    NAMED_KEYS.iter().find_map(|(candidate, code)| {
        (*candidate == lower).then_some(KeyName { code: *code, shift })
    })
}

const LETTER_KEYS: [KeyCode; 26] = [
    KeyCode::KeyA,
    KeyCode::KeyB,
    KeyCode::KeyC,
    KeyCode::KeyD,
    KeyCode::KeyE,
    KeyCode::KeyF,
    KeyCode::KeyG,
    KeyCode::KeyH,
    KeyCode::KeyI,
    KeyCode::KeyJ,
    KeyCode::KeyK,
    KeyCode::KeyL,
    KeyCode::KeyM,
    KeyCode::KeyN,
    KeyCode::KeyO,
    KeyCode::KeyP,
    KeyCode::KeyQ,
    KeyCode::KeyR,
    KeyCode::KeyS,
    KeyCode::KeyT,
    KeyCode::KeyU,
    KeyCode::KeyV,
    KeyCode::KeyW,
    KeyCode::KeyX,
    KeyCode::KeyY,
    KeyCode::KeyZ,
];

const DIGIT_KEYS: [KeyCode; 10] = [
    KeyCode::Digit0,
    KeyCode::Digit1,
    KeyCode::Digit2,
    KeyCode::Digit3,
    KeyCode::Digit4,
    KeyCode::Digit5,
    KeyCode::Digit6,
    KeyCode::Digit7,
    KeyCode::Digit8,
    KeyCode::Digit9,
];

/// Named keys, with the aliases people expect to type.
const NAMED_KEYS: &[(&str, KeyCode)] = &[
    ("arrowup", KeyCode::ArrowUp),
    ("up", KeyCode::ArrowUp),
    ("arrowdown", KeyCode::ArrowDown),
    ("down", KeyCode::ArrowDown),
    ("arrowleft", KeyCode::ArrowLeft),
    ("left", KeyCode::ArrowLeft),
    ("arrowright", KeyCode::ArrowRight),
    ("right", KeyCode::ArrowRight),
    ("space", KeyCode::Space),
    ("enter", KeyCode::Enter),
    ("return", KeyCode::Enter),
    ("numpadenter", KeyCode::NumpadEnter),
    ("tab", KeyCode::Tab),
    ("escape", KeyCode::Escape),
    ("esc", KeyCode::Escape),
    ("backspace", KeyCode::Backspace),
    ("delete", KeyCode::Delete),
    ("del", KeyCode::Delete),
    ("insert", KeyCode::Insert),
    ("ins", KeyCode::Insert),
    ("home", KeyCode::Home),
    ("end", KeyCode::End),
    ("pageup", KeyCode::PageUp),
    ("pagedown", KeyCode::PageDown),
    ("equal", KeyCode::Equal),
    ("plus", KeyCode::Equal),
    ("minus", KeyCode::Minus),
    ("numpadadd", KeyCode::NumpadAdd),
    ("numpadsubtract", KeyCode::NumpadSubtract),
    ("comma", KeyCode::Comma),
    ("period", KeyCode::Period),
    ("dot", KeyCode::Period),
    ("semicolon", KeyCode::Semicolon),
    ("quote", KeyCode::Quote),
    ("backquote", KeyCode::Backquote),
    ("slash", KeyCode::Slash),
    ("backslash", KeyCode::Backslash),
    ("bracketleft", KeyCode::BracketLeft),
    ("bracketright", KeyCode::BracketRight),
    ("f1", KeyCode::F1),
    ("f2", KeyCode::F2),
    ("f3", KeyCode::F3),
    ("f4", KeyCode::F4),
    ("f5", KeyCode::F5),
    ("f6", KeyCode::F6),
    ("f7", KeyCode::F7),
    ("f8", KeyCode::F8),
    ("f9", KeyCode::F9),
    ("f10", KeyCode::F10),
    ("f11", KeyCode::F11),
    ("f12", KeyCode::F12),
    ("digit0", KeyCode::Digit0),
    ("digit1", KeyCode::Digit1),
    ("digit2", KeyCode::Digit2),
    ("digit3", KeyCode::Digit3),
    ("digit4", KeyCode::Digit4),
    ("digit5", KeyCode::Digit5),
    ("digit6", KeyCode::Digit6),
    ("digit7", KeyCode::Digit7),
    ("digit8", KeyCode::Digit8),
    ("digit9", KeyCode::Digit9),
    ("numpad0", KeyCode::Numpad0),
    ("numpad1", KeyCode::Numpad1),
    ("numpad2", KeyCode::Numpad2),
    ("numpad3", KeyCode::Numpad3),
    ("numpad4", KeyCode::Numpad4),
    ("numpad5", KeyCode::Numpad5),
    ("numpad6", KeyCode::Numpad6),
    ("numpad7", KeyCode::Numpad7),
    ("numpad8", KeyCode::Numpad8),
    ("numpad9", KeyCode::Numpad9),
];

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn defaults_drive_the_documented_controls() {
        let config = WindowConfig::default();
        assert_eq!(config.camera.pan_step, 48.0);
        assert_eq!(config.camera.zoom_in, 1.25);
        assert_eq!(config.camera.zoom_out, 0.8);
        assert_eq!(config.camera.wheel_step, 1.15);
        assert_eq!(config.camera.zoom_limit, 32.0);
        assert!(config.camera.drag_pan && config.camera.wheel_zoom);
        assert_eq!(config.camera.drag_button, MouseButtonSetting::Left);
        assert_eq!(config.camera.select_button, MouseButtonSetting::Left);
        assert_eq!(config.theme.face, Rgb::new(24, 34, 46));
        assert_eq!(config.theme.focus, Rgb::new(255, 220, 90));
        assert_eq!(config.layout.corner, Corner::BottomLeft);
        assert_eq!(config.label.corner, Corner::BottomRight);
        assert!(config.layout.visible && config.label.show);

        // Arrows and WASD pan, +/- zoom, F fits, 1-5 pick modes, M cycles.
        assert_eq!(
            config.resolve(KeyCode::ArrowLeft, false, false),
            Some(Action::PanLeft)
        );
        assert_eq!(
            config.resolve(KeyCode::KeyD, false, false),
            Some(Action::PanRight)
        );
        assert_eq!(
            config.resolve(KeyCode::Equal, true, false),
            Some(Action::ZoomIn),
            "a plain binding also answers Shift"
        );
        assert_eq!(
            config.resolve(KeyCode::KeyF, false, false),
            Some(Action::Fit)
        );
        assert_eq!(
            config.resolve(KeyCode::Digit4, false, false),
            Some(Action::Mode(MapMode::Religion))
        );
        assert_eq!(
            config.resolve(KeyCode::KeyM, false, false),
            Some(Action::NextMode)
        );
        // Space activates a focused control and ticks otherwise; Escape clears
        // focus before it quits; Q always quits.
        assert_eq!(
            config.resolve(KeyCode::Space, false, false),
            Some(Action::Tick)
        );
        assert_eq!(
            config.resolve(KeyCode::Space, false, true),
            Some(Action::Activate)
        );
        assert_eq!(
            config.resolve(KeyCode::Escape, false, false),
            Some(Action::Quit)
        );
        assert_eq!(
            config.resolve(KeyCode::Escape, false, true),
            Some(Action::ClearFocus)
        );
        assert_eq!(
            config.resolve(KeyCode::KeyQ, false, true),
            Some(Action::Quit)
        );
        // Tab and Shift+Tab move focus in opposite directions.
        assert_eq!(
            config.resolve(KeyCode::Tab, false, true),
            Some(Action::FocusNext)
        );
        assert_eq!(
            config.resolve(KeyCode::Tab, true, true),
            Some(Action::FocusPrevious)
        );
        assert_eq!(config.resolve(KeyCode::KeyZ, false, false), None);
    }

    #[test]
    fn reads_every_setting_from_a_file() {
        let source = "\
kortr-window 1
# bindings replace the action's defaults the first time they appear
bind pan-up K
bind pan-up Up Shift+Up
bind zoom-in Z
bind mode-country C
bind tick N
camera pan-step 96
camera zoom-in 2
camera zoom-out 0.5
camera wheel-step 1.5
camera zoom-limit 8
camera drag-pan off
camera wheel-zoom off
camera drag-button middle
camera select-button right
camera select-threshold 12
layout visible off
layout corner top-right
layout scale 1.5
layout margin 24
layout gap 6
label show off
label corner top-left
label scale 3
label margin 8
label detail both
theme face \"#010203\"
theme face-hover \"#040506\"
theme face-focus \"#070809\"
theme face-disabled \"#0a0b0c\"
theme border \"#0d0e0f\"
theme border-hover \"#101112\"
theme focus \"#131415\"
theme ink \"#161718\"
theme ink-disabled \"#191a1b\"
theme label-ink \"#1c1d1e\"
theme label-backdrop \"#1f2021\"
theme opacity 0.5
theme label-opacity 0.25
";
        let config = WindowConfig::parse(source).unwrap();
        assert_eq!(config.camera.pan_step, 96.0);
        assert_eq!(config.camera.zoom_limit, 8.0);
        assert!(!config.camera.drag_pan && !config.camera.wheel_zoom);
        assert_eq!(config.camera.drag_button, MouseButtonSetting::Middle);
        assert_eq!(config.camera.select_button, MouseButtonSetting::Right);
        assert_eq!(config.camera.select_threshold, 12.0);
        assert!(!config.layout.visible);
        assert_eq!(config.layout.corner, Corner::TopRight);
        assert_eq!(config.layout.scale, 1.5);
        assert_eq!(config.layout.margin, Some(24.0));
        assert_eq!(config.layout.gap, Some(6.0));
        assert!(!config.label.show);
        assert_eq!(config.label.corner, Corner::TopLeft);
        assert_eq!(config.label.scale, 3);
        assert_eq!(config.label.margin, 8.0);
        assert_eq!(config.label.detail, LabelDetail::Both);
        assert_eq!(config.theme.face, Rgb::new(1, 2, 3));
        assert_eq!(config.theme.label_backdrop, Rgb::new(0x1f, 0x20, 0x21));
        assert_eq!(config.theme.opacity, 0.5);
        assert_eq!(config.theme.label_opacity, 0.25);

        // The first `bind` replaced the default keys; the second added to them,
        // so W no longer pans up but K, Up and Shift+Up do.
        assert_eq!(config.resolve(KeyCode::KeyW, false, false), None);
        assert_eq!(
            config.resolve(KeyCode::KeyK, false, false),
            Some(Action::PanUp)
        );
        assert_eq!(
            config.resolve(KeyCode::ArrowUp, true, false),
            Some(Action::PanUp)
        );
        assert_eq!(
            config.resolve(KeyCode::KeyC, false, false),
            Some(Action::Mode(MapMode::Country))
        );
        assert_eq!(config.resolve(KeyCode::Space, false, false), None);
        assert_eq!(
            config.resolve(KeyCode::KeyN, false, false),
            Some(Action::Tick)
        );
    }

    #[test]
    fn the_demo_window_conf_matches_the_defaults() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/demo");
        let config = WindowConfig::from_file(&path.join(CONFIG_FILE_NAME)).unwrap();
        assert_eq!(config, WindowConfig::default());
    }

    #[test]
    fn reports_bad_configs_with_line_numbers() {
        let cases: [(&str, &str); 16] = [
            ("", "must start with"),
            ("bind pan-up W", "must start with"),
            ("kortr-window 2\n", "unsupported window config version 2"),
            ("kortr-window 1\nkortr-window 1\n", "may appear only once"),
            (
                "kortr-window 1\njump 4\n",
                "unknown window config form `jump`",
            ),
            ("kortr-window 1\nbind fly W\n", "unknown action `fly`"),
            ("kortr-window 1\nbind pan-up Nope\n", "unknown key `Nope`"),
            (
                "kortr-window 1\nbind pan-up\n",
                "needs an action and at least one key",
            ),
            ("kortr-window 1\ncamera pan-step fast\n", "needs a number"),
            ("kortr-window 1\ncamera pan-step 0\n", "greater than zero"),
            (
                "kortr-window 1\ncamera zoom-limit 0.5\n",
                "cannot be below 1",
            ),
            (
                "kortr-window 1\ncamera drag-pan yes\n",
                "expected on or off",
            ),
            (
                "kortr-window 1\ncamera drag-button sideways\n",
                "unknown mouse button",
            ),
            ("kortr-window 1\ncamera speed 4\n", "unknown camera setting"),
            ("kortr-window 1\nlayout corner middle\n", "unknown corner"),
            (
                "kortr-window 1\ntheme face blue\n",
                "needs a colour like #rrggbb",
            ),
        ];
        for (source, expected) in cases {
            let error = WindowConfig::parse(source).unwrap_err().to_string();
            assert!(
                error.contains(expected),
                "expected `{expected}` in `{error}` for {source:?}"
            );
        }
        let error = WindowConfig::parse("kortr-window 1\ntheme opacity 2\n")
            .unwrap_err()
            .to_string();
        assert!(error.contains("window config line 2"), "{error}");
        assert!(error.contains("between 0 and 1"), "{error}");
        let error = WindowConfig::parse("kortr-window 1\nlabel scale 9\n")
            .unwrap_err()
            .to_string();
        assert!(error.contains("1 to 4"), "{error}");
        let error = WindowConfig::parse("kortr-window 1\nlabel detail full\n")
            .unwrap_err()
            .to_string();
        assert!(error.contains("unknown label detail"), "{error}");
        let error = WindowConfig::parse("kortr-window 1\nlayout scale 0\n")
            .unwrap_err()
            .to_string();
        assert!(error.contains("greater than zero"), "{error}");
        let error = WindowConfig::parse("kortr-window 1\ntheme opacity\n")
            .unwrap_err()
            .to_string();
        assert!(error.contains("needs a value"), "{error}");
        let error = WindowConfig::from_file(Path::new("/nonexistent/window.conf"))
            .unwrap_err()
            .to_string();
        assert!(error.contains("could not read"), "{error}");
    }

    #[test]
    fn shift_bindings_win_over_plain_ones() {
        let source = "\
kortr-window 1
bind activate Shift+Enter
bind activate Enter
";
        let config = WindowConfig::parse(source).unwrap();
        // Shift+Enter is not bound: Enter alone activates whether or not Shift
        // is held, and Shift+Enter has an explicit binding that needs focus.
        assert_eq!(
            config.resolve(KeyCode::Enter, true, true),
            Some(Action::Activate)
        );
        assert_eq!(config.resolve(KeyCode::Enter, true, false), None);

        let source = "\
kortr-window 1
bind focus-previous F12
bind focus-next Tab
bind quit Shift+Tab
";
        let config = WindowConfig::parse(source).unwrap();
        assert_eq!(
            config.resolve(KeyCode::Tab, false, true),
            Some(Action::FocusNext)
        );
        assert_eq!(
            config.resolve(KeyCode::Tab, true, false),
            Some(Action::Quit)
        );
        assert_eq!(
            config.resolve(KeyCode::F12, false, true),
            Some(Action::FocusPrevious)
        );
    }
}
