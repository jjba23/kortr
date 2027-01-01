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

use std::fmt;
use std::num::NonZeroU32;
use std::rc::Rc;

mod hud;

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

use hud::{CONTROLS, Control, ControlLayout};

/// Size of a new interactive window before the user resizes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WindowOptions {
    pub width: u32,
    pub height: u32,
}

impl Default for WindowOptions {
    fn default() -> Self {
        Self {
            width: 1280,
            height: 720,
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
/// Keyboard controls: arrows or WASD pan, `+`/`-` or the wheel zoom around
/// the cursor, `F` fits the map, `1`-`5` or `M` switch map modes, `Space`
/// advances one tick when rules are loaded, and `Q` or Escape closes the
/// window.  Left-drag pans; a click selects the province under the cursor.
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
    pressed_control: Option<Control>,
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
        ControlLayout::new(width, height)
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
        match control {
            Control::PanUp => self.pan_by(0.0, 48.0),
            Control::PanLeft => self.pan_by(48.0, 0.0),
            Control::Fit => self.fit(),
            Control::PanRight => self.pan_by(-48.0, 0.0),
            Control::PanDown => self.pan_by(0.0, -48.0),
            Control::ZoomIn => self.zoom_center(1.25),
            Control::ZoomOut => self.zoom_center(0.8),
            Control::Tick => self.advance_tick(),
            Control::Mode => self.cycle_map_mode(),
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

    fn pick(&self, x: f64, y: f64) -> Option<ProvinceId> {
        let frame = self.frame.as_ref()?;
        if x < 0.0 || y < 0.0 || x >= f64::from(frame.width) || y >= f64::from(frame.height) {
            return None;
        }
        frame.province_at(x as u32, y as u32)
    }

    fn pan_by(&mut self, dx: f64, dy: f64) {
        let camera = self.ensure_camera();
        self.camera = Some(camera.pan(dx, dy));
        self.request_redraw();
    }

    fn zoom_at(&mut self, x: f64, y: f64, factor: f64) {
        let camera = self.ensure_camera();
        self.camera = Some(camera.zoom_at(x, y, factor));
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
        let layout = ControlLayout::new(width, height);
        hud::draw(
            &mut frame,
            &layout,
            self.hovered_control,
            self.focused_control,
            self.session.can_advance(),
        );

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
        match code {
            KeyCode::Escape => {
                if self.focused_control.is_some() {
                    self.focused_control = None;
                    self.update_title();
                    self.request_redraw();
                } else {
                    event_loop.exit();
                }
            }
            KeyCode::KeyQ => event_loop.exit(),
            KeyCode::Tab => {
                if !repeat {
                    self.focus_control(!shift);
                }
            }
            KeyCode::Enter | KeyCode::NumpadEnter => {
                if let Some(control) = self.focused_control {
                    self.activate(control);
                }
            }
            KeyCode::ArrowLeft | KeyCode::KeyA => self.pan_by(48.0, 0.0),
            KeyCode::ArrowRight | KeyCode::KeyD => self.pan_by(-48.0, 0.0),
            KeyCode::ArrowUp | KeyCode::KeyW => self.pan_by(0.0, 48.0),
            KeyCode::ArrowDown | KeyCode::KeyS => self.pan_by(0.0, -48.0),
            KeyCode::Equal | KeyCode::NumpadAdd => self.zoom_center(1.25),
            KeyCode::Minus | KeyCode::NumpadSubtract => self.zoom_center(0.8),
            KeyCode::KeyF | KeyCode::Home => self.fit(),
            KeyCode::KeyM => self.cycle_map_mode(),
            KeyCode::Digit1 => self.set_map_mode(MapMode::Political),
            KeyCode::Digit2 => self.set_map_mode(MapMode::Terrain),
            KeyCode::Digit3 => self.set_map_mode(MapMode::Culture),
            KeyCode::Digit4 => self.set_map_mode(MapMode::Religion),
            KeyCode::Digit5 => self.set_map_mode(MapMode::Country),
            KeyCode::Space if !repeat => {
                if let Some(control) = self.focused_control {
                    self.activate(control);
                } else {
                    self.advance_tick();
                }
            }
            _ => {}
        }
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
            WindowEvent::MouseInput {
                state,
                button: MouseButton::Left,
                ..
            } => match state {
                ElementState::Pressed => {
                    let control = self
                        .control_layout()
                        .hit(self.cursor.0 as f32, self.cursor.1 as f32);
                    if let Some(control) = control {
                        self.pressed_control = Some(control);
                        self.focused_control = Some(control);
                        self.dragging = false;
                        self.update_title();
                        self.request_redraw();
                    } else {
                        self.pressed_control = None;
                        self.focused_control = None;
                        self.hovered_control = None;
                        self.dragging = true;
                        self.drag_last = self.cursor;
                        self.drag_distance = 0.0;
                        self.update_title();
                        self.request_redraw();
                    }
                }
                ElementState::Released => {
                    if let Some(control) = self.pressed_control.take() {
                        let layout = self.control_layout();
                        if layout.hit(self.cursor.0 as f32, self.cursor.1 as f32) == Some(control) {
                            self.activate(control);
                        }
                        self.hovered_control =
                            layout.hit(self.cursor.0 as f32, self.cursor.1 as f32);
                        self.update_cursor();
                        self.update_title();
                        self.request_redraw();
                    } else {
                        self.dragging = false;
                        if self.drag_distance < 4.0 {
                            let control = self
                                .control_layout()
                                .hit(self.cursor.0 as f32, self.cursor.1 as f32);
                            if control.is_none() {
                                self.selected = self.pick(self.cursor.0, self.cursor.1);
                                self.update_title();
                                self.request_redraw();
                            }
                        }
                    }
                }
            },
            WindowEvent::MouseWheel { delta, .. } => {
                let lines = match delta {
                    MouseScrollDelta::LineDelta(_, y) => f64::from(y),
                    MouseScrollDelta::PixelDelta(position) => position.y / 120.0,
                };
                if lines != 0.0 {
                    self.zoom_at(self.cursor.0, self.cursor.1, 1.15f64.powf(lines));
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
