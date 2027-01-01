// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! The interactive window.
//!
//! This first window milestone is a thin host around the software renderer:
//! winit creates a native Wayland or X11 window, softbuffer presents each
//! frame, and the camera and software view draw only what the window shows.
//! The campaign and its rules engine stay alive in a [`ScenarioSession`], so
//! the window can step ticks as well as pan, zoom, pick provinces and switch
//! map modes.  A future GPU backend replaces only the presentation step.
//!
//! Everything the user can tune — key bindings, pan and zoom steps, mouse
//! gestures, where the controls and the label sit, and the colours they use —
//! comes from a [`config::WindowConfig`], so the controls are configurable and
//! themeable without rebuilding.

use std::fmt;
use std::num::NonZeroU32;
use std::rc::Rc;

pub mod config;
pub mod hud;
pub mod paint;
pub mod text;

use winit::application::ApplicationHandler;
use winit::dpi::LogicalSize;
use winit::event::{ElementState, MouseButton, MouseScrollDelta, WindowEvent};
use winit::event_loop::{ActiveEventLoop, ControlFlow, EventLoop};
use winit::keyboard::{KeyCode, ModifiersState, PhysicalKey};
use winit::window::{CursorIcon, Window, WindowId};

use crate::map::ProvinceId;
use crate::render::software::{Highlights, render_software_view};
use crate::render::{Camera, Frame, MapMode};
use crate::scenario::ScenarioSession;

use config::{Action, LabelDetail, MouseButtonSetting, WindowConfig};
use hud::{CONTROLS, Control, ControlLayout};

/// Size of a new interactive window before the user resizes it, and the
/// controls and theme it uses.
#[derive(Debug, Clone, PartialEq)]
pub struct WindowOptions {
    pub width: u32,
    pub height: u32,
    pub config: WindowConfig,
}

impl Default for WindowOptions {
    fn default() -> Self {
        Self {
            width: 1280,
            height: 720,
            config: WindowConfig::default(),
        }
    }
}

/// Why the window could not be opened, drawn or presented.
#[derive(Debug)]
pub enum WindowError {
    EventLoop(String),
    CreateWindow(String),
    SoftBuffer(String),
    Frame(String),
}

impl fmt::Display for WindowError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::EventLoop(message) => write!(formatter, "could not start the window: {message}"),
            Self::CreateWindow(message) => {
                write!(formatter, "could not create a window: {message}")
            }
            Self::SoftBuffer(message) => {
                write!(
                    formatter,
                    "could not open the window framebuffer: {message}"
                )
            }
            Self::Frame(message) => {
                write!(formatter, "could not render the window frame: {message}")
            }
        }
    }
}

impl std::error::Error for WindowError {}

/// Open the interactive window for `session` and return when it closes.
///
/// With the default configuration arrows or WASD pan, `+`/`-` or the wheel
/// zoom around the cursor, `F` fits the map, `1`-`5` or `M` switch map modes,
/// `Space` advances one tick when rules are loaded, and `Q` or Escape closes
/// the window; left-drag pans and a click selects the province under the
/// cursor.  [`WindowOptions::config`] changes all of it: key bindings, pan and
/// zoom steps, mouse gestures, the control layout, the selected-province label
/// and the theme.
pub fn run_window(
    session: &mut ScenarioSession,
    options: WindowOptions,
) -> Result<(), WindowError> {
    let event_loop = EventLoop::new().map_err(|error| WindowError::EventLoop(error.to_string()))?;
    event_loop.set_control_flow(ControlFlow::Wait);

    let mut app = WindowApp {
        session,
        options,
        state: None,
        camera: None,
        frame: None,
        cursor: (0.0, 0.0),
        dragging: false,
        drag_last: (0.0, 0.0),
        drag_distance: 0.0,
        hovered: None,
        selected: None,
        pressed_control: None,
        select_pressed: false,
        hovered_control: None,
        focused_control: None,
        modifiers: ModifiersState::empty(),
        error: None,
    };
    let result = event_loop.run_app(&mut app);

    if let Some(error) = app.error {
        return Err(error);
    }
    result.map_err(|error| WindowError::EventLoop(error.to_string()))
}

struct WindowState {
    window: Rc<Window>,
    _context: softbuffer::Context<Rc<Window>>,
    surface: softbuffer::Surface<Rc<Window>, Rc<Window>>,
    width: u32,
    height: u32,
}

impl WindowState {
    fn resize_surface(&mut self) -> Result<(), WindowError> {
        let width = NonZeroU32::new(self.width.max(1)).expect("clamped width");
        let height = NonZeroU32::new(self.height.max(1)).expect("clamped height");
        self.surface
            .resize(width, height)
            .map_err(|error| WindowError::SoftBuffer(error.to_string()))
    }
}

struct WindowApp<'a> {
    session: &'a mut ScenarioSession,
    options: WindowOptions,
    state: Option<WindowState>,
    camera: Option<Camera>,
    frame: Option<Frame>,
    cursor: (f64, f64),
    dragging: bool,
    drag_last: (f64, f64),
    drag_distance: f64,
    hovered: Option<ProvinceId>,
    selected: Option<ProvinceId>,
    pressed_control: Option<(Control, MouseButton)>,
    select_pressed: bool,
    hovered_control: Option<Control>,
    focused_control: Option<Control>,
    modifiers: ModifiersState,
    error: Option<WindowError>,
}

impl WindowApp<'_> {
    fn map_size(&self) -> (u32, u32) {
        let map = self.session.campaign().map();
        (map.width(), map.height())
    }

    fn frame_size(&self) -> (u32, u32) {
        self.state
            .as_ref()
            .map(|state| (state.width, state.height))
            .unwrap_or((self.options.width, self.options.height))
    }

    fn fit_camera(&self) -> Camera {
        let (map_width, map_height) = self.map_size();
        let (width, height) = self.frame_size();
        Camera::fit(map_width, map_height, width, height)
    }

    fn ensure_camera(&mut self) -> Camera {
        let (map_width, map_height) = self.map_size();
        let (width, height) = self.frame_size();
        *self
            .camera
            .get_or_insert_with(|| Camera::fit(map_width, map_height, width, height))
    }

    fn request_redraw(&self) {
        if let Some(state) = &self.state {
            state.window.request_redraw();
        }
    }

    fn control_layout(&self) -> ControlLayout {
        let (width, height) = self.frame_size();
        ControlLayout::new(width, height, &self.options.config.layout)
    }

    fn update_cursor(&self) {
        if let Some(state) = &self.state {
            state.window.set_cursor(if self.hovered_control.is_some() {
                CursorIcon::Pointer
            } else {
                CursorIcon::Default
            });
        }
    }

    fn focus_control(&mut self, forward: bool) {
        let current = self
            .focused_control
            .and_then(|control| CONTROLS.iter().position(|candidate| *candidate == control));
        let next = match (current, forward) {
            (Some(index), true) => (index + 1) % CONTROLS.len(),
            (Some(index), false) => (index + CONTROLS.len() - 1) % CONTROLS.len(),
            (None, true) => 0,
            (None, false) => CONTROLS.len() - 1,
        };
        self.focused_control = Some(CONTROLS[next]);
        self.update_title();
        self.request_redraw();
    }

    fn activate(&mut self, control: Control) {
        let step = self.options.config.camera.pan_step;
        match control {
            Control::PanUp => self.pan_by(0.0, step),
            Control::PanLeft => self.pan_by(step, 0.0),
            Control::Fit => self.fit(),
            Control::PanRight => self.pan_by(-step, 0.0),
            Control::PanDown => self.pan_by(0.0, -step),
            Control::ZoomIn => self.zoom_center(self.options.config.camera.zoom_in),
            Control::ZoomOut => self.zoom_center(self.options.config.camera.zoom_out),
            Control::Tick => self.advance_tick(),
            Control::Mode => self.cycle_map_mode(),
        }
    }

    /// Perform a configured action on a key press.  The focused control takes
    /// `activate`; nothing focused leaves it alone.
    fn perform(&mut self, event_loop: &ActiveEventLoop, action: Action) {
        let step = self.options.config.camera.pan_step;
        match action {
            Action::PanUp => self.pan_by(0.0, step),
            Action::PanLeft => self.pan_by(step, 0.0),
            Action::PanRight => self.pan_by(-step, 0.0),
            Action::PanDown => self.pan_by(0.0, -step),
            Action::ZoomIn => self.zoom_center(self.options.config.camera.zoom_in),
            Action::ZoomOut => self.zoom_center(self.options.config.camera.zoom_out),
            Action::Fit => self.fit(),
            Action::NextMode => self.cycle_map_mode(),
            Action::Mode(mode) => self.set_map_mode(mode),
            Action::Tick => self.advance_tick(),
            Action::ClearFocus => {
                self.focused_control = None;
                self.update_title();
                self.request_redraw();
            }
            Action::FocusNext => self.focus_control(true),
            Action::FocusPrevious => self.focus_control(false),
            Action::Activate => {
                if let Some(control) = self.focused_control {
                    self.activate(control);
                }
            }
            Action::Quit => event_loop.exit(),
        }
    }

    fn update_title(&self) {
        let Some(state) = &self.state else {
            return;
        };
        let campaign = self.session.campaign();
        let map = campaign.map();
        let map_name = map.name_for(self.session.viewer());
        let mut title = format!(
            "Kortr - {} - tick {} - {}",
            map_name,
            campaign.tick(),
            self.session.map_mode()
        );
        if let Some(id) = self.selected
            && let Some(label) = self.province_label(id)
        {
            title.push_str(&format!(" - selected: {label}"));
        }
        if let Some(id) = self.hovered
            && Some(id) != self.selected
            && let Some(label) = self.province_label(id)
        {
            title.push_str(&format!(" - hover: {label}"));
        }
        if let Some(control) = self.focused_control {
            title.push_str(&format!(" - focus: {}", control.label()));
        } else if let Some(control) = self.hovered_control {
            title.push_str(&format!(" - control: {}", control.label()));
        }
        if !self.session.can_advance() {
            title.push_str(" - replay");
        }
        state.window.set_title(&title);
    }

    fn province_label(&self, id: ProvinceId) -> Option<String> {
        let map = self.session.campaign().map();
        let province = map.province(id)?;
        Some(format!(
            "{} ({})",
            province.name_for(self.session.viewer(), map.primary_language()),
            province.key
        ))
    }

    /// The text the on-screen label shows for the selected province, land or
    /// sea.  Names the built-in font cannot draw fall back to the map's
    /// primary language and then to the stable key, so the label never comes
    /// up empty.
    fn selection_label(&self) -> Option<String> {
        let map = self.session.campaign().map();
        let province = map.province(self.selected?)?;
        label_text(
            province,
            self.session.viewer(),
            map.primary_language(),
            self.options.config.label.detail,
        )
    }

    /// Whether a mouse button is the one the settings give `setting` to.
    fn button_matches(&self, button: MouseButton, setting: MouseButtonSetting) -> bool {
        matches!(
            (button, setting),
            (MouseButton::Left, MouseButtonSetting::Left)
                | (MouseButton::Middle, MouseButtonSetting::Middle)
                | (MouseButton::Right, MouseButtonSetting::Right)
        )
    }

    fn pick(&self, x: f64, y: f64) -> Option<ProvinceId> {
        let frame = self.frame.as_ref()?;
        if x < 0.0 || y < 0.0 || x >= f64::from(frame.width) || y >= f64::from(frame.height) {
            return None;
        }
        frame.province_at(x as u32, y as u32)
    }

    /// Select the province under the cursor (land or sea), unless the cursor
    /// is over an on-screen control.
    fn select_at_cursor(&mut self) {
        if self
            .control_layout()
            .hit(self.cursor.0 as f32, self.cursor.1 as f32)
            .is_some()
        {
            return;
        }
        self.selected = self.pick(self.cursor.0, self.cursor.1);
        self.update_title();
        self.request_redraw();
    }

    fn pan_by(&mut self, dx: f64, dy: f64) {
        let camera = self.ensure_camera();
        self.camera = Some(camera.pan(dx, dy));
        self.request_redraw();
    }

    fn zoom_at(&mut self, x: f64, y: f64, factor: f64) {
        let camera = self.ensure_camera();
        let limit = self.options.config.camera.zoom_limit;
        self.camera = Some(camera.zoom_at_limited(x, y, factor, limit));
        self.request_redraw();
    }

    fn zoom_center(&mut self, factor: f64) {
        let (width, height) = self.frame_size();
        self.zoom_at(f64::from(width) / 2.0, f64::from(height) / 2.0, factor);
    }

    fn fit(&mut self) {
        self.camera = Some(self.fit_camera());
        self.request_redraw();
    }

    fn cycle_map_mode(&mut self) {
        let modes = MapMode::ALL;
        let current = modes
            .iter()
            .position(|mode| *mode == self.session.map_mode())
            .unwrap_or_default();
        let next = modes[(current + 1) % modes.len()];
        self.session.set_map_mode(next);
        self.update_title();
        self.request_redraw();
    }

    fn set_map_mode(&mut self, mode: MapMode) {
        if self.session.map_mode() != mode {
            self.session.set_map_mode(mode);
            self.update_title();
            self.request_redraw();
        }
    }

    fn advance_tick(&mut self) {
        if !self.session.can_advance() {
            return;
        }
        match self.session.advance_tick() {
            Ok(_) => {
                self.update_title();
                self.request_redraw();
            }
            Err(error) => {
                eprintln!("kortr: {error}");
            }
        }
    }

    fn redraw(&mut self) -> Result<(), WindowError> {
        let (width, height) = self.frame_size();
        if width == 0 || height == 0 {
            return Ok(());
        }
        let camera = self.ensure_camera();
        let highlights = Highlights {
            hovered: self.hovered,
            selected: self.selected,
        };
        let mut frame = render_software_view(
            self.session.campaign(),
            width,
            height,
            self.session.map_mode(),
            camera,
            highlights,
        )
        .map_err(|error| WindowError::Frame(error.to_string()))?;
        let config = &self.options.config;
        let layout = ControlLayout::new(width, height, &config.layout);
        hud::draw(
            &mut frame,
            &layout,
            self.hovered_control,
            self.focused_control,
            self.session.can_advance(),
            &config.theme,
        );
        if let Some(text) = self.selection_label() {
            hud::draw_label(&mut frame, &text, &config.label, &config.theme);
        }

        let Some(state) = &mut self.state else {
            return Ok(());
        };
        state.resize_surface()?;
        let mut buffer = state
            .surface
            .buffer_mut()
            .map_err(|error| WindowError::SoftBuffer(error.to_string()))?;
        for (destination, pixel) in buffer.iter_mut().zip(frame.pixels()) {
            *destination =
                (u32::from(pixel.r) << 16) | (u32::from(pixel.g) << 8) | u32::from(pixel.b);
        }
        buffer
            .present()
            .map_err(|error| WindowError::SoftBuffer(error.to_string()))?;
        self.frame = Some(frame);
        self.update_title();
        Ok(())
    }

    fn handle_key(&mut self, event_loop: &ActiveEventLoop, code: KeyCode, repeat: bool) {
        let shift = self.modifiers.shift_key();
        let has_focus = self.focused_control.is_some();
        let Some(action) = self.options.config.resolve(code, shift, has_focus) else {
            return;
        };
        // Focus moves, activation and ticks happen once per press; pan and
        // zoom keep their key repeat so holding a key keeps the map moving.
        if repeat
            && matches!(
                action,
                Action::FocusNext | Action::FocusPrevious | Action::Activate | Action::Tick
            )
        {
            return;
        }
        self.perform(event_loop, action);
    }

    fn handle_window_event(&mut self, event_loop: &ActiveEventLoop, event: WindowEvent) {
        match event {
            WindowEvent::CloseRequested => event_loop.exit(),
            WindowEvent::Resized(size) => {
                if let Some(state) = &mut self.state {
                    state.width = size.width;
                    state.height = size.height;
                }
                let camera = self.ensure_camera();
                self.camera = Some(camera.resize(size.width.max(1), size.height.max(1)));
                self.request_redraw();
            }
            WindowEvent::RedrawRequested => {
                if let Err(error) = self.redraw() {
                    self.error = Some(error);
                    event_loop.exit();
                }
            }
            WindowEvent::CursorMoved { position, .. } => {
                let next = (position.x, position.y);
                if self.dragging {
                    let dx = next.0 - self.drag_last.0;
                    let dy = next.1 - self.drag_last.1;
                    self.drag_distance += dx.abs().max(dy.abs());
                    self.drag_last = next;
                    self.cursor = next;
                    self.pan_by(dx, dy);
                } else {
                    self.cursor = next;
                    let control = self.control_layout().hit(next.0 as f32, next.1 as f32);
                    let province = if control.is_none() {
                        self.pick(next.0, next.1)
                    } else {
                        None
                    };
                    if control != self.hovered_control || province != self.hovered {
                        self.hovered_control = control;
                        self.hovered = province;
                        self.update_cursor();
                        self.update_title();
                        self.request_redraw();
                    }
                }
            }
            WindowEvent::ModifiersChanged(modifiers) => {
                self.modifiers = modifiers.state();
            }
            WindowEvent::MouseInput { state, button, .. } => match state {
                ElementState::Pressed => {
                    let control = self
                        .control_layout()
                        .hit(self.cursor.0 as f32, self.cursor.1 as f32);
                    if let Some(control) = control {
                        self.pressed_control = Some((control, button));
                        self.focused_control = Some(control);
                        self.dragging = false;
                        self.select_pressed = false;
                        self.update_title();
                        self.request_redraw();
                    } else {
                        self.pressed_control = None;
                        self.focused_control = None;
                        self.hovered_control = None;
                        let camera = self.options.config.camera;
                        if camera.drag_pan && self.button_matches(button, camera.drag_button) {
                            self.dragging = true;
                            self.drag_last = self.cursor;
                            self.drag_distance = 0.0;
                        } else {
                            self.dragging = false;
                            self.select_pressed = self.button_matches(button, camera.select_button);
                        }
                        self.update_title();
                        self.request_redraw();
                    }
                }
                ElementState::Released => {
                    let camera = self.options.config.camera;
                    if let Some((control, pressed_with)) = self.pressed_control {
                        if pressed_with != button {
                            return;
                        }
                        self.pressed_control = None;
                        let layout = self.control_layout();
                        if layout.hit(self.cursor.0 as f32, self.cursor.1 as f32) == Some(control) {
                            self.activate(control);
                        }
                        self.hovered_control =
                            layout.hit(self.cursor.0 as f32, self.cursor.1 as f32);
                        self.update_cursor();
                        self.update_title();
                        self.request_redraw();
                    } else if self.dragging && self.button_matches(button, camera.drag_button) {
                        self.dragging = false;
                        // A press that barely moved is a pick, not a pan.
                        if self.button_matches(button, camera.select_button)
                            && self.drag_distance < camera.select_threshold
                        {
                            self.select_at_cursor();
                        }
                    } else if self.select_pressed
                        && self.button_matches(button, camera.select_button)
                    {
                        self.select_pressed = false;
                        self.select_at_cursor();
                    }
                }
            },
            WindowEvent::MouseWheel { delta, .. } => {
                if !self.options.config.camera.wheel_zoom {
                    return;
                }
                let lines = match delta {
                    MouseScrollDelta::LineDelta(_, y) => f64::from(y),
                    MouseScrollDelta::PixelDelta(position) => position.y / 120.0,
                };
                if lines != 0.0 {
                    let step = self.options.config.camera.wheel_step;
                    self.zoom_at(self.cursor.0, self.cursor.1, step.powf(lines));
                }
            }
            WindowEvent::KeyboardInput { event, .. } => {
                if event.state == ElementState::Pressed
                    && let PhysicalKey::Code(code) = event.physical_key
                {
                    self.handle_key(event_loop, code, event.repeat);
                }
            }
            _ => {}
        }
    }
}

/// The text the on-screen label shows for a selected province, land or sea.
///
/// The name is the viewer's localized name.  Names the built-in font cannot
/// draw (Greek, Cyrillic) fall back to the map's primary language and then to
/// the stable key, so the label never comes up blank or with missing letters.
fn label_text(
    province: &crate::map::Province,
    viewer: &crate::Viewer,
    primary: Option<&str>,
    detail: LabelDetail,
) -> Option<String> {
    let viewer_name = province.name_for(viewer, primary).to_owned();
    let default_name = province
        .name_for(&crate::Viewer::default(), primary)
        .to_owned();
    let name = if text::drawable(&viewer_name) {
        viewer_name
    } else if text::drawable(&default_name) {
        default_name
    } else {
        province.key.clone()
    };
    let text = match detail {
        LabelDetail::Name => name,
        LabelDetail::Key => province.key.clone(),
        LabelDetail::Both if name == province.key => province.key.clone(),
        LabelDetail::Both => format!("{name} ({})", province.key),
    };
    Some(text).filter(|text| text::drawable(text))
}

impl ApplicationHandler for WindowApp<'_> {
    fn resumed(&mut self, event_loop: &ActiveEventLoop) {
        if self.state.is_some() {
            return;
        }
        let title = format!("Kortr - {}", self.session.campaign().map().name());
        let attributes = Window::default_attributes()
            .with_title(title)
            .with_inner_size(LogicalSize::new(
                f64::from(self.options.width.max(1)),
                f64::from(self.options.height.max(1)),
            ))
            .with_min_inner_size(LogicalSize::new(320.0, 240.0));
        let window = match event_loop.create_window(attributes) {
            Ok(window) => Rc::new(window),
            Err(error) => {
                self.error = Some(WindowError::CreateWindow(error.to_string()));
                event_loop.exit();
                return;
            }
        };
        let context = match softbuffer::Context::new(window.clone()) {
            Ok(context) => context,
            Err(error) => {
                self.error = Some(WindowError::SoftBuffer(error.to_string()));
                event_loop.exit();
                return;
            }
        };
        let surface = match softbuffer::Surface::new(&context, window.clone()) {
            Ok(surface) => surface,
            Err(error) => {
                self.error = Some(WindowError::SoftBuffer(error.to_string()));
                event_loop.exit();
                return;
            }
        };
        let size = window.inner_size();
        let width = size.width.max(1);
        let height = size.height.max(1);
        self.state = Some(WindowState {
            window,
            _context: context,
            surface,
            width,
            height,
        });
        self.camera = Some(Camera::fit(
            self.map_size().0,
            self.map_size().1,
            width,
            height,
        ));
        self.update_title();
        self.request_redraw();
    }

    fn window_event(
        &mut self,
        event_loop: &ActiveEventLoop,
        window_id: WindowId,
        event: WindowEvent,
    ) {
        if self
            .state
            .as_ref()
            .is_some_and(|state| state.window.id() != window_id)
        {
            return;
        }
        self.handle_window_event(event_loop, event);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::map::{Map, Point, ProvinceDraft, ProvinceKind};

    fn square(key: &str, name: &str, min_x: i32) -> ProvinceDraft {
        ProvinceDraft::new(
            key,
            name,
            ProvinceKind::Land,
            vec![vec![
                Point::new(min_x, 0),
                Point::new(min_x + 100, 0),
                Point::new(min_x + 100, 100),
                Point::new(min_x, 100),
            ]],
        )
    }

    fn three_provinces() -> Map {
        let drafts = vec![
            square("friesland", "Friesland", 0)
                .with_own_language("fy")
                .with_name("fy", "Fryslân")
                .with_name("nl", "Friesland"),
            square("north_sea", "The North Sea", 100),
            square("kyiv", "Kyiv", 200).with_name("uk", "Київ"),
        ];
        Map::from_provinces_with_names("Labels", 300, 100, Some("en"), Vec::new(), drafts).unwrap()
    }

    #[test]
    fn the_label_shows_the_viewers_name_and_falls_back_when_it_cannot_be_drawn() {
        let map = three_provinces();
        let province = |key: &str| map.province_by_key(key).unwrap().clone();
        let primary = map.primary_language();
        let frisian = crate::Viewer::new(["fy"]);
        let primary_viewer = crate::Viewer::new(["en"]);

        // The viewer's own language is drawn when the font has it.
        assert_eq!(
            label_text(&province("friesland"), &frisian, primary, LabelDetail::Name),
            Some("Fryslân".to_owned())
        );
        assert_eq!(
            label_text(&province("friesland"), &frisian, primary, LabelDetail::Key),
            Some("friesland".to_owned())
        );
        assert_eq!(
            label_text(&province("friesland"), &frisian, primary, LabelDetail::Both),
            Some("Fryslân (friesland)".to_owned())
        );
        assert_eq!(
            label_text(
                &province("friesland"),
                &primary_viewer,
                primary,
                LabelDetail::Name
            ),
            Some("Friesland".to_owned())
        );
        // A sea zone is a province like any other.
        assert_eq!(
            label_text(&province("north_sea"), &frisian, primary, LabelDetail::Name),
            Some("The North Sea".to_owned())
        );
        // Cyrillic cannot be drawn, so the primary-language name stands in.
        let ukrainian = crate::Viewer::new(["uk"]);
        assert_eq!(
            province("kyiv").name_for(&ukrainian, primary),
            "Київ",
            "the viewer should see the Ukrainian name"
        );
        assert_eq!(
            label_text(&province("kyiv"), &ukrainian, primary, LabelDetail::Name),
            Some("Kyiv".to_owned())
        );
    }

    #[test]
    fn a_label_never_comes_back_with_letters_the_font_lacks() {
        let map = three_provinces();
        for province in map.provinces() {
            for detail in [LabelDetail::Name, LabelDetail::Key, LabelDetail::Both] {
                let text = label_text(
                    province,
                    &crate::Viewer::new(["uk"]),
                    map.primary_language(),
                    detail,
                )
                .unwrap();
                assert!(text::drawable(&text), "{text:?} is not drawable");
            }
        }
    }
}
