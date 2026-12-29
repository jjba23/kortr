// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! GNU Guile Scheme rules in-process.
//!
//! Rust starts one Guile runtime, defines the `(kortr engine)` module and
//! evaluates a scenario's `rules.scm`.  The scenario exports `setup` (run once
//! after loading) and optionally `tick` (called once per campaign tick).
//! Rules see stable province keys, not raw pointers and not array indices:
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
use std::ffi::CStr;
use std::fmt;
use std::marker::PhantomData;
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::campaign::Campaign;
use callbacks::{ActiveCampaign, ENGINE_MODULE, init_engine_module};

const SCENARIO_MODULE: &CStr = c"kortr scenario";
const SCENARIO_MODULE_EXISTS: &str =
    "(not (eq? #f (resolve-module '(kortr scenario) #:ensure #f)))";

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
/// Create it once, on the thread that will run the game loop.  The handle is
/// not `Send` or `Sync` because libguile is global and thread-affine.
pub struct ScriptEngine {
    true_value: sys::Scm,
    false_value: sys::Scm,
    describe: Root,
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
    /// Start Guile (once per process) and define the `(kortr engine)` module.
    pub fn new() -> Result<Self, ScriptError> {
        if INITIALIZED.swap(true, Ordering::SeqCst) {
            return Err(ScriptError::Initialization(
                "Guile was already initialized in this process".to_owned(),
            ));
        }

        sys::init();
        sys::define_module(ENGINE_MODULE, init_engine_module);

        let true_value = sys::eval_utf8("#t");
        let false_value = sys::eval_utf8("#f");
        let nil_value = sys::eval_utf8("'()");
        callbacks::set_runtime_values(true_value, false_value, nil_value);

        let describe = Root::new(sys::eval_utf8(
            "(lambda (args) (with-output-to-string (lambda () (write args))))",
        ));

        Ok(Self {
            true_value,
            false_value,
            describe,
            _thread_bound: PhantomData,
        })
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
        if !self.call_hook(SCENARIO_MODULE, c"setup", None)? {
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
    pub fn run_tick(&self, campaign: &mut Campaign, tick: u32) -> Result<(), ScriptError> {
        let _active = ActiveCampaign::enter(campaign);
        self.call_hook(SCENARIO_MODULE, c"tick", Some(tick))?;
        Ok(())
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
        argument: Option<u32>,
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
                Some(tick) => sys::call_1(procedure, sys::from_uint32(tick)),
                None => sys::call_0(procedure),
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
