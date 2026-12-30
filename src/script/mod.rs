// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! GNU Guile Scheme rules and sandboxed map programs in-process.
//!
//! Rust starts one Guile runtime, defines the `(kortr engine)` module and the
//! `(kortr map sandbox)` loader, and evaluates a scenario's `rules.scm`.  The
//! scenario exports `setup` (run once after loading) and optionally `tick`
//! (called once per campaign tick) and `event` (called for each scheduled
//! event that comes due before the tick hook, with the event's optional
//! payload as a second argument when present).  `map.scm` programs are evaluated in a
//! fresh `(ice-9 sandbox)` module with pure bindings only.  Rules see stable
//! province keys, not raw pointers and not array indices:
//!
//! ```scheme
//! (use-modules (kortr engine))
//!
//! (set-realm-color! "frisia" "#3f7fd1")
//! (set-province-owner! "groningen" "frisia")
//! (province-neighbors "groningen")   ; => ("friesland" "drenthe" ...)
//! (province-owner "groningen")       ; => "frisia"
//! ```
//!
//! Boundary rules:
//!
//! 1. One [`ScriptEngine`] per process, created on the main thread; it is
//!    deliberately neither `Send` nor `Sync`.
//! 2. Every Scheme call runs inside `scm_internal_catch`, so an exception in
//!    a rule becomes a Rust [`ScriptError`] instead of unwinding through the
//!    host.
//! 3. A callback borrows the active [`Campaign`] only through a thread-local
//!    pointer installed around the synchronous Scheme call.  Scheme never
//!    keeps a pointer after a call returns.
//! 4. Callbacks validate every argument before touching campaign state.
//!    Invalid keys return `#f`; they do not raise a Scheme exception.  The
//!    callbacks also catch Rust panics, so no panic crosses the C ABI.
//! 5. The colour, owner and geometry logic stays in Rust.  Scheme decides
//!    what the rules are; it does not run inside a pixel or neighbour loop.
//!
//! The C ABI callbacks live in the private `callbacks` module; this module
//! owns the runtime, exception handling and hook lookup.

mod callbacks;
mod sys;

use std::cell::Cell;
use std::ffi::{CStr, c_void};
use std::fmt;
use std::marker::PhantomData;
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::campaign::Campaign;
use crate::map::{Map, MapError};
use callbacks::{ActiveCampaign, ENGINE_MODULE, init_engine_module};
pub(crate) use callbacks::{end_key_capture, start_key_capture};

/// What is wrong with a province or realm key used by a rules callback.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum KeyProblem {
    /// The key does not have the 1-64 ASCII letters, digits, `_` or `-` shape.
    InvalidProvince,
    /// The key has a valid shape but names no province in the map.
    UnknownProvince,
    /// A realm key does not have the valid key shape.
    InvalidRealm,
}

const SCENARIO_MODULE: &CStr = c"kortr scenario";
const SCENARIO_MODULE_EXISTS: &str =
    "(not (eq? #f (resolve-module '(kortr scenario) #:ensure #f)))";
const MAP_SANDBOX_MODULE: &CStr = c"kortr map sandbox";
const MAP_SANDBOX_LOADER: &CStr = c"load-map-program";

/// Host code that evaluates `map.scm` inside a fresh `(ice-9 sandbox)`
/// module.  The sandbox exposes pure Guile bindings, SRFI-1 and
/// `(ice-9 match)` but removes clock/sleep bindings and never provides file,
/// network, process, time or random primitives.  Evaluation is bounded by a
/// two-second time limit and a 128 MB allocation limit.  The final value of
/// the program must be a `(map ...)` datum, serialized as UTF-8 Scheme text
/// for Rust's deterministic data reader and schema validator.
const MAP_SANDBOX_DEFINITION: &str = r#"
(use-modules (ice-9 sandbox))
(define (kortr-interface-bindings module)
  (cons module
        (module-map (lambda (name variable) name)
                    (resolve-interface module))))
(define (kortr-without-clock bindings)
  (let loop ((bindings bindings) (out '()))
    (if (null? bindings)
        (reverse out)
        (loop (cdr bindings)
              (if (equal? (car bindings) (car clock-bindings))
                  out
                  (cons (car bindings) out))))))
(define kortr-sandbox-bindings
  (append
    (kortr-without-clock all-pure-bindings)
    (list (kortr-interface-bindings '(srfi srfi-1))
          (kortr-interface-bindings '(ice-9 match)))))
(define (kortr-read-forms port)
  (let loop ((forms '()))
    (let ((form (read port)))
      (if (eof-object? form)
          (reverse forms)
          (loop (cons form forms))))))
(define (load-map-program source)
  (let* ((port (open-input-string source))
         (forms (kortr-read-forms port)))
    (when (null? forms)
      (error "map program has no forms"))
    (let* ((module (make-sandbox-module kortr-sandbox-bindings))
           (program (cons 'begin forms))
           (result (eval-in-sandbox program
                     #:module module
                     #:sever-module? #t
                     #:time-limit 2.0
                     #:allocation-limit 134217728)))
      (when (unspecified? result)
        (error "map program must end with a map datum"))
      (call-with-output-string
        (lambda (out) (write result out))))))
"#;

unsafe extern "C" fn init_map_sandbox_module(_data: *mut c_void) {
    let _ = sys::eval_utf8(MAP_SANDBOX_DEFINITION);
    sys::export(MAP_SANDBOX_LOADER);
}

fn map_sandbox_loader() -> sys::Scm {
    let variable = sys::public_variable(MAP_SANDBOX_MODULE, MAP_SANDBOX_LOADER);
    sys::variable_ref(variable)
}

/// Clear the persistent scenario module and its export interface before new
/// rules are evaluated.  Guile keeps a module once created, and clearing only
/// the module's own bindings leaves old public exports behind.  Clearing the
/// public interface as well means a hook that the new file does not export
/// (such as `tick` after reloading a setup-only rules file) is really absent.
const RESET_SCENARIO_MODULE: &str = r#"
(let ((module (resolve-module '(kortr scenario) #:ensure #f)))
  (when module
    (module-clear! module)
    (let ((interface (module-public-interface module)))
      (when interface
        (module-clear! interface)))))
"#;

static INITIALIZED: AtomicBool = AtomicBool::new(false);

/// The argument shape a scenario hook receives.
enum HookArgument<'a> {
    None,
    Tick(u32),
    Event {
        name: &'a str,
        payload: Option<&'a str>,
    },
}

/// One Scheme value kept reachable for the lifetime of the runtime.
struct Root(sys::Scm);

impl Root {
    fn new(value: sys::Scm) -> Self {
        sys::protect(value);
        Self(value)
    }
}

impl Drop for Root {
    fn drop(&mut self) {
        sys::unprotect(self.0);
    }
}

/// Errors from starting Guile, reading a rules file or evaluating Scheme.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ScriptError {
    Initialization(String),
    Io(String),
    Evaluation(String),
}

impl fmt::Display for ScriptError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Initialization(message) | Self::Io(message) | Self::Evaluation(message) => {
                formatter.write_str(message)
            }
        }
    }
}

impl std::error::Error for ScriptError {}

/// A handle to the one Guile runtime and the loaded scenario module.
///
/// Guile is global and thread-affine: the first [`ScriptEngine::new`] starts
/// it, and later calls return additional handles sharing the same runtime.
/// Use all handles on the thread that started Guile.  The handle is not
/// `Send` or `Sync` because libguile is global and thread-affine.
pub struct ScriptEngine {
    true_value: sys::Scm,
    false_value: sys::Scm,
    describe: Root,
    map_loader: Root,
    _thread_bound: PhantomData<*mut ()>,
}

struct BodyContext<'a> {
    body: &'a mut dyn FnMut() -> sys::Scm,
}

struct HandlerContext {
    failed: bool,
    false_value: sys::Scm,
    describe: sys::Scm,
    message: Cell<Option<String>>,
}

unsafe extern "C" fn catch_body(data: *mut libc::c_void) -> sys::Scm {
    // SAFETY: `data` is the `BodyContext` passed to `scm_internal_catch`
    // below, which outlives the call.
    let context = unsafe { &mut *data.cast::<BodyContext<'_>>() };
    (context.body)()
}

unsafe extern "C" fn catch_handler(
    data: *mut libc::c_void,
    _key: sys::Scm,
    args: sys::Scm,
) -> sys::Scm {
    // SAFETY: `data` is the `HandlerContext` passed to `scm_internal_catch`
    // below, which outlives the call.
    let context = unsafe { &mut *data.cast::<HandlerContext>() };
    context.failed = true;

    // `describe` turns the exception arguments into a readable string.
    let displayed = sys::call_1(context.describe, args);
    if let Some(message) = sys::text(displayed) {
        context.message.set(Some(message));
    }

    context.false_value
}

impl ScriptEngine {
    /// Start Guile (once per process), define the `(kortr engine)` and map
    /// sandbox modules, and return a handle.
    ///
    /// Later calls return additional handles that share the same runtime.
    pub fn new() -> Result<Self, ScriptError> {
        if !INITIALIZED.swap(true, Ordering::SeqCst) {
            sys::init();
            sys::define_module(ENGINE_MODULE, init_engine_module);
            sys::define_module(MAP_SANDBOX_MODULE, init_map_sandbox_module);
        }

        let true_value = sys::eval_utf8("#t");
        let false_value = sys::eval_utf8("#f");
        let nil_value = sys::eval_utf8("'()");
        callbacks::set_runtime_values(true_value, false_value, nil_value);

        let describe = Root::new(sys::eval_utf8(
            "(lambda (args) (with-output-to-string (lambda () (write args))))",
        ));
        let map_loader = Root::new(map_sandbox_loader());

        Ok(Self {
            true_value,
            false_value,
            describe,
            map_loader,
            _thread_bound: PhantomData,
        })
    }

    /// Evaluate a `map.scm` source as a sandboxed Scheme program and build a
    /// [`Map`].
    ///
    /// A source that is a single declarative `(map ...)` datum takes the
    /// deterministic Rust data parser and keeps 1-based line numbers on
    /// schema errors.  Any other source is evaluated in a fresh Guile
    /// `(ice-9 sandbox)` module with pure bindings, SRFI-1 and
    /// `(ice-9 match)`, without file, network, process or clock bindings,
    /// under time and allocation limits.  The program's final value must be
    /// a `(map ...)` datum; it is then validated by the same schema parser.
    pub fn load_map_source(&self, source: &str) -> Result<Map, MapError> {
        if let Some(result) = parse_static_map(source) {
            return result;
        }
        self.load_map_program(source)
    }

    fn load_map_program(&self, source: &str) -> Result<Map, MapError> {
        let serialized = self
            .catch(|| Ok(sys::call_1(self.map_loader.0, sys::from_utf8(source))))
            .map_err(|error| MapError::general(format!("map program failed: {error}")))?;
        let text = sys::text(serialized)
            .ok_or_else(|| MapError::general("map program did not return a datum"))?;
        let datum = crate::sexp::parse(&text).map_err(|error| {
            MapError::general(format!("map program returned invalid data: {error}"))
        })?;
        Map::parse_datum(datum).map_err(|error| {
            MapError::general(format!(
                "map program produced an invalid map: {}",
                error.message
            ))
        })
    }

    /// Read and evaluate a `map.scm` file as a sandboxed Scheme program.
    pub fn load_map_file(&self, path: &Path) -> Result<Map, MapError> {
        let source = std::fs::read_to_string(path).map_err(|error| {
            MapError::general(format!("could not read {}: {error}", path.display()))
        })?;
        self.load_map_source(&source)
    }

    /// Read a rules file, evaluate it, then call its exported `setup`.
    ///
    /// The file should define `(kortr scenario)` and export `setup` (and
    /// normally `tick`).  Every change to `campaign` happens through the
    /// `(kortr engine)` callbacks; if evaluation or `setup` raises an
    /// exception, the error is returned and later calls remain possible.
    ///
    /// Loading resets `(kortr scenario)` first, so hooks exported by an
    /// earlier rules file cannot survive into this one.  A setup-only file
    /// loaded after a file with `tick` therefore has no tick hook.  A file
    /// that does not define `(kortr scenario)` gets an explicit error rather
    /// than a raw Guile module-lookup exception.
    pub fn load_scenario(
        &self,
        campaign: &mut Campaign,
        rules_path: &Path,
    ) -> Result<(), ScriptError> {
        self.load_rules(campaign, rules_path)?;
        let _active = ActiveCampaign::enter(campaign);
        if !self.call_hook(SCENARIO_MODULE, c"setup", HookArgument::None)? {
            return Err(ScriptError::Evaluation(
                "scenario does not export a `setup` procedure".to_owned(),
            ));
        }
        Ok(())
    }

    /// Read and evaluate a rules file without calling `setup`.
    ///
    /// This is how a saved game resumes: the rules module and its `tick` hook
    /// are loaded, the campaign state comes from the save file, and `setup`
    /// must not overwrite it.  The module reset and missing-module check are
    /// the same as in [`ScriptEngine::load_scenario`].
    pub fn load_rules(
        &self,
        campaign: &mut Campaign,
        rules_path: &Path,
    ) -> Result<(), ScriptError> {
        let source = std::fs::read_to_string(rules_path).map_err(|error| {
            ScriptError::Io(format!("could not read {}: {error}", rules_path.display()))
        })?;

        let _active = ActiveCampaign::enter(campaign);
        self.eval_source(RESET_SCENARIO_MODULE)?;
        self.eval_source(&source)?;
        if !self.scenario_module_exists()? {
            return Err(ScriptError::Evaluation(
                "scenario does not define the (kortr scenario) module".to_owned(),
            ));
        }
        Ok(())
    }

    /// Call the scenario's optional `tick` procedure with the 1-based tick
    /// number.  A scenario without an exported `tick` simply does nothing.
    /// The caller sets the campaign clock before calling this (the scenario
    /// runner does).
    pub fn run_tick(&self, campaign: &mut Campaign, tick: u32) -> Result<(), ScriptError> {
        let _active = ActiveCampaign::enter(campaign);
        self.call_hook(SCENARIO_MODULE, c"tick", HookArgument::Tick(tick))?;
        Ok(())
    }

    /// Dispatch every event scheduled for `tick`, in firing order, to the
    /// scenario's exported `event` procedure.
    ///
    /// The event hook is called once per due event with its name as a string.
    /// When the event has a payload, the payload string is passed as a second
    /// argument; an event without a payload calls the hook with the name only,
    /// so existing one-argument handlers keep working.  Each event is removed
    /// from the queue only after its handler returns, so a missing `event`
    /// export leaves every due event pending and a handler that raises leaves
    /// its own event and the later ones pending while the events already
    /// delivered stay consumed.  A scenario with no due events needs no
    /// `event` export and is untouched.  When an event is due but the scenario
    /// exports no `event` procedure, this is an error that names the event and
    /// the tick.  The caller sets the campaign clock to `tick` before calling
    /// this, so an event handler can schedule new events for later ticks but
    /// not for the current one.
    pub fn dispatch_events(
        &self,
        campaign: &mut Campaign,
        tick: u32,
    ) -> Result<usize, ScriptError> {
        let due = campaign.due_scheduled_events(tick);
        if due.is_empty() {
            return Ok(0);
        }

        let mut delivered = 0;
        let _active = ActiveCampaign::enter(campaign);
        for event in &due {
            let name = event.name.as_str();
            let argument = HookArgument::Event {
                name,
                payload: event.payload.as_deref(),
            };
            let called = match self.call_hook(SCENARIO_MODULE, c"event", argument) {
                Ok(called) => called,
                Err(ScriptError::Evaluation(message)) if event.payload.is_some() => {
                    return Err(ScriptError::Evaluation(format!(
                        "{message} (event `{name}` has a payload, so the `event` hook must accept two arguments or a rest argument)"
                    )));
                }
                Err(error) => return Err(error),
            };
            if !called {
                return Err(ScriptError::Evaluation(format!(
                    "scenario scheduled event `{name}` for tick {tick}, but does not export an `event` procedure"
                )));
            }
            campaign.remove_event(tick, name);
            delivered += 1;
        }
        Ok(delivered)
    }

    fn eval_value(&self, source: &str) -> Result<sys::Scm, ScriptError> {
        self.catch(|| Ok(sys::eval_utf8(source)))
    }

    fn eval_source(&self, source: &str) -> Result<(), ScriptError> {
        self.eval_value(source).map(|_| ())
    }

    fn scenario_module_exists(&self) -> Result<bool, ScriptError> {
        Ok(self.eval_value(SCENARIO_MODULE_EXISTS)? != self.false_value)
    }

    /// Look up an exported hook and call it if it exists.  Answers `Ok(false)`
    /// when the module does not export the name, and `Ok(true)` when it does
    /// and the call returned.  A missing module, a non-procedure binding or an
    /// exception raised by the hook is an error.
    fn call_hook(
        &self,
        module: &CStr,
        name: &CStr,
        argument: HookArgument<'_>,
    ) -> Result<bool, ScriptError> {
        let mut called = false;

        self.catch(|| {
            // `scm_c_public_variable` gives the exported variable, or #f when
            // the name is not exported.  This is how the optional `tick` hook
            // is probed without turning "absent" into a Scheme exception.
            let variable = sys::public_variable(module, name);
            if variable == self.false_value {
                return Ok(self.false_value);
            }

            let procedure = sys::variable_ref(variable);
            if procedure == self.false_value {
                return Ok(self.false_value);
            }

            called = true;
            let value = match argument {
                HookArgument::Tick(tick) => sys::call_1(procedure, sys::from_uint32(tick)),
                HookArgument::Event {
                    name,
                    payload: Some(payload),
                } => sys::call_2(procedure, sys::from_utf8(name), sys::from_utf8(payload)),
                HookArgument::Event {
                    name,
                    payload: None,
                } => sys::call_1(procedure, sys::from_utf8(name)),
                HookArgument::None => sys::call_0(procedure),
            };
            Ok(value)
        })?;

        Ok(called)
    }

    /// Run `body` inside `scm_internal_catch`.  A Scheme exception comes back
    /// as [`ScriptError::Evaluation`] with the arguments written as Scheme.
    fn catch(
        &self,
        mut body: impl FnMut() -> Result<sys::Scm, ScriptError>,
    ) -> Result<sys::Scm, ScriptError> {
        let mut body_error = None;
        let mut body_function = || match body() {
            Ok(value) => value,
            Err(error) => {
                body_error = Some(error);
                self.false_value
            }
        };
        let mut body_context = BodyContext {
            body: &mut body_function,
        };
        let mut handler_context = HandlerContext {
            failed: false,
            false_value: self.false_value,
            describe: self.describe.0,
            message: Cell::new(None),
        };

        let value = sys::internal_catch(
            self.true_value,
            catch_body,
            (&mut body_context as *mut BodyContext<'_>).cast(),
            catch_handler,
            (&mut handler_context as *mut HandlerContext).cast(),
        );

        if let Some(error) = body_error {
            return Err(error);
        }

        if handler_context.failed {
            let detail = handler_context.message.take();
            let message = detail
                .filter(|detail| !detail.trim().is_empty())
                .map(|detail| format!("Scheme raised an exception: {detail}"))
                .unwrap_or_else(|| "Scheme raised an exception".to_owned());
            return Err(ScriptError::Evaluation(message));
        }

        Ok(value)
    }
}

/// Parse a declarative `(map ...)` datum with the Rust reader without starting
/// Guile; programs that are not a single static datum need the sandbox.
fn parse_static_map(source: &str) -> Option<Result<Map, MapError>> {
    let datum = crate::sexp::parse(source).ok()?;
    let is_static = datum
        .list()
        .and_then(|items| items.first())
        .and_then(|head| head.text())
        == Some("map");
    is_static.then(|| Map::parse_datum(datum))
}

/// Evaluate `map.scm` source in a sandboxed Scheme runtime, creating a
/// short-lived Guile handle if this process has not started Guile yet.  Static
/// quoted map data is parsed directly and does not start Guile.
pub(crate) fn evaluate_map_source(source: &str) -> Result<Map, MapError> {
    if let Some(result) = parse_static_map(source) {
        return result;
    }
    let engine = ScriptEngine::new().map_err(|error| {
        MapError::general(format!("could not start Guile for map evaluation: {error}"))
    })?;
    engine.load_map_program(source)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn static_map_sources_do_not_start_guile() {
        let map = evaluate_map_source(
            "'(map
  (size 10 10)
  (province a
    (name \"A\")
    (kind land)
    (polygon 0 0 10 0 10 10 0 10)))",
        )
        .expect("static map should parse");
        assert_eq!(map.len(), 1);
        assert!(!INITIALIZED.load(Ordering::SeqCst));
    }
}
