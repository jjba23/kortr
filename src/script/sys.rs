// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! The complete audited libguile boundary.
//!
//! Every declaration here is a promise about Guile 3.0's C ABI.  `SCM` is an
//! opaque pointer in this build, so it never crosses into safe code as an
//! integer.  The callbacks and the catch helpers in `script/mod.rs` are the
//! only users of this module.
//!
//! Guile is global and thread-affine.  `script/mod.rs` starts it once, on the
//! thread that creates the [`crate::script::ScriptEngine`], and never moves a
//! handle to another thread.

use std::ffi::CStr;
use std::slice;

use libc::{c_char, c_int, c_void, size_t};

/// One Guile `SCM` value.
#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq)]
pub struct Scm(*mut c_void);

impl Scm {
    /// A null pointer for initialising thread-local storage; never a Scheme
    /// value.  The runtime fills this in with `#t`, `#f` and `'()` after it
    /// starts.
    pub const NULL: Self = Self(std::ptr::null_mut());
}

pub type CatchBody = unsafe extern "C" fn(*mut c_void) -> Scm;
pub type CatchHandler = unsafe extern "C" fn(*mut c_void, Scm, Scm) -> Scm;
pub type ModuleInit = unsafe extern "C" fn(*mut c_void);

mod raw {
    use super::{CatchBody, CatchHandler, ModuleInit, Scm, c_char, c_int, c_void, size_t};

    unsafe extern "C" {
        pub fn scm_init_guile();
        pub fn scm_internal_catch(
            tag: Scm,
            body: CatchBody,
            body_data: *mut c_void,
            handler: CatchHandler,
            handler_data: *mut c_void,
        ) -> Scm;
        pub fn scm_eval_string(text: Scm) -> Scm;
        pub fn scm_c_define_module(
            name: *const c_char,
            init: Option<ModuleInit>,
            data: *mut c_void,
        ) -> Scm;
        pub fn scm_c_export(name: *const c_char, ...);
        pub fn scm_c_define_gsubr(
            name: *const c_char,
            required: c_int,
            optional: c_int,
            rest: c_int,
            function: *mut c_void,
        ) -> Scm;
        pub fn scm_c_public_variable(module: *const c_char, name: *const c_char) -> Scm;
        pub fn scm_variable_ref(variable: Scm) -> Scm;
        pub fn scm_call_0(procedure: Scm) -> Scm;
        pub fn scm_call_1(procedure: Scm, argument: Scm) -> Scm;
        pub fn scm_call_2(procedure: Scm, first: Scm, second: Scm) -> Scm;
        pub fn scm_from_utf8_stringn(text: *const c_char, length: size_t) -> Scm;
        pub fn scm_from_utf8_symboln(text: *const c_char, length: size_t) -> Scm;
        pub fn scm_to_utf8_stringn(text: Scm, length: *mut size_t) -> *mut c_char;
        pub fn scm_from_uint32(value: u32) -> Scm;
        pub fn scm_from_uint64(value: u64) -> Scm;
        pub fn scm_from_int32(value: i32) -> Scm;
        pub fn scm_to_int32(value: Scm) -> i32;
        pub fn scm_to_double(value: Scm) -> f64;
        pub fn scm_is_string(value: Scm) -> c_int;
        pub fn scm_is_integer(value: Scm) -> c_int;
        pub fn scm_cons(head: Scm, tail: Scm) -> Scm;
        pub fn scm_gc_protect_object(value: Scm) -> Scm;
        pub fn scm_gc_unprotect_object(value: Scm) -> Scm;
    }
}

/// Start Guile on the calling thread.  The caller's process-wide guard makes
/// sure this runs exactly once.
pub fn init() {
    // SAFETY: no arguments; the runtime initialises its global state on this
    // thread.  `ScriptEngine::new` runs this only once per process.
    unsafe { raw::scm_init_guile() }
}

/// Evaluate UTF-8 source in the current module.  Exceptions must be caught by
/// the caller with [`internal_catch`].
pub fn eval_utf8(source: &str) -> Scm {
    let text = from_utf8(source);
    // SAFETY: `text` is a live Guile string for the duration of the call.
    unsafe { raw::scm_eval_string(text) }
}

/// Define a module and run `init` with that module current, so procedures
/// defined by `init` and exported with [`export`] belong to the new module.
pub fn define_module(name: &CStr, init: ModuleInit) {
    // SAFETY: both C strings are NUL-terminated and live for the call; the
    // function pointer has the C `void (*)(void *)` callback ABI.
    unsafe {
        raw::scm_c_define_module(name.as_ptr(), Some(init), std::ptr::null_mut());
    }
}

/// Define a fixed-arity primitive in the current module.
pub fn define_subr(name: &CStr, required: c_int, function: *mut c_void) {
    // SAFETY: `name` is NUL-terminated; `function` points to an `extern "C"`
    // function whose parameter count matches `required`, optional=0, rest=0.
    unsafe {
        raw::scm_c_define_gsubr(name.as_ptr(), required, 0, 0, function);
    }
}

/// Export a binding from the current module.
pub fn export(name: &CStr) {
    // SAFETY: `scm_c_export` reads NUL-terminated names until the final null
    // pointer; one name plus the terminator is a valid list.
    unsafe {
        raw::scm_c_export(name.as_ptr(), std::ptr::null::<c_char>());
    }
}

/// Find the variable exported as `name` from `module`.  Returns Scheme `#f`
/// when the name is not exported; a missing module still raises an exception,
/// so callers run this inside a catch.  Reading it with [`variable_ref`] gives
/// the procedure that should be called.
pub fn public_variable(module: &CStr, name: &CStr) -> Scm {
    // SAFETY: both arguments are NUL-terminated C strings.  This is the
    // "variable" variant, which returns #f instead of raising for an unbound
    // name; `scm_c_public_ref` would raise and cannot probe optional hooks.
    unsafe { raw::scm_c_public_variable(module.as_ptr(), name.as_ptr()) }
}

/// Read the value held by a variable returned from [`public_variable`].
pub fn variable_ref(variable: Scm) -> Scm {
    // SAFETY: the caller passes only the non-#f variable object returned by
    // `public_variable`.
    unsafe { raw::scm_variable_ref(variable) }
}

pub fn call_0(procedure: Scm) -> Scm {
    // SAFETY: the caller only passes a procedure value from this runtime, and
    // runs the call inside a catch.
    unsafe { raw::scm_call_0(procedure) }
}

pub fn call_1(procedure: Scm, argument: Scm) -> Scm {
    // SAFETY: as `call_0`; `argument` came from this runtime and is live.
    unsafe { raw::scm_call_1(procedure, argument) }
}

pub fn call_2(procedure: Scm, first: Scm, second: Scm) -> Scm {
    // SAFETY: as `call_0`; both arguments came from this runtime and are live.
    unsafe { raw::scm_call_2(procedure, first, second) }
}

/// Make a Guile string from UTF-8 bytes.  Guile copies the bytes, so the Rust
/// string does not need to outlive the returned value.
pub fn from_utf8(text: &str) -> Scm {
    // SAFETY: the pointer and length describe a valid UTF-8 slice; Guile's
    // length-taking constructor copies it and does not require a NUL.
    unsafe { raw::scm_from_utf8_stringn(text.as_ptr().cast::<c_char>(), text.len()) }
}

pub fn from_uint32(value: u32) -> Scm {
    // SAFETY: takes a plain integer and returns a Guile fixnum.
    unsafe { raw::scm_from_uint32(value) }
}

/// Build a Guile exact integer from an unsigned 64-bit value (populations).
pub fn from_u64(value: u64) -> Scm {
    // SAFETY: takes a plain integer; Guile allocates a bignum if needed.
    unsafe { raw::scm_from_uint64(value) }
}

/// Build a Guile exact integer from a signed 32-bit value (years).
pub fn from_i32(value: i32) -> Scm {
    // SAFETY: takes a plain integer and returns a Guile fixnum.
    unsafe { raw::scm_from_int32(value) }
}

/// Build a Guile symbol from UTF-8 bytes.  Guile copies/interns the text, so
/// the Rust string does not need to outlive the returned value.
pub fn from_symbol(text: &str) -> Scm {
    // SAFETY: the pointer and length describe valid UTF-8; Guile copies and
    // interns it and does not require a NUL terminator.
    unsafe { raw::scm_from_utf8_symboln(text.as_ptr().cast::<c_char>(), text.len()) }
}

/// Convert an exact integer argument to an `i32`.  Returns `None` for a
/// non-integer and for an integer outside the `i32` range, without raising a
/// Scheme exception (callbacks promise to answer `#f` on bad input).
///
/// `scm_to_int32` raises on bignums that do not fit, so the range is checked
/// first through `scm_to_double`, which never raises for an exact integer:
/// every `i32` boundary is exactly representable as an `f64`, and any integer
/// outside the range is at least 2^31 away from zero (or becomes infinity for
/// huge bignums), so a rounded double can never land inside the range by
/// accident.  Only then is the checked conversion called.
pub fn to_i32(value: Scm) -> Option<i32> {
    // SAFETY: the predicate only inspects the tagged value.
    if unsafe { raw::scm_is_integer(value) } == 0 {
        return None;
    }
    // SAFETY: the value is an exact integer; converting it to a double is
    // total and may answer an infinity for very large bignums.
    let approximate = unsafe { raw::scm_to_double(value) };
    if !(f64::from(i32::MIN)..=f64::from(i32::MAX)).contains(&approximate) {
        return None;
    }
    // SAFETY: the range check above proves the integer fits in `i32`.
    let converted = unsafe { raw::scm_to_int32(value) };
    Some(converted)
}

pub fn cons(head: Scm, tail: Scm) -> Scm {
    // SAFETY: both values came from this runtime; cons allocates a new pair.
    unsafe { raw::scm_cons(head, tail) }
}

pub fn is_string(value: Scm) -> bool {
    // SAFETY: the predicate only inspects the tagged value.
    unsafe { raw::scm_is_string(value) != 0 }
}

/// Copy a Guile string into Rust.  Returns `None` for a non-string or if
/// Guile cannot encode it; the C buffer is always freed here.
pub fn text(value: Scm) -> Option<String> {
    if !is_string(value) {
        return None;
    }

    let mut length = 0usize;
    // SAFETY: `value` is a Guile string, so conversion allocates a UTF-8 copy
    // and writes its byte length.  Caller checks the string predicate first.
    let pointer = unsafe { raw::scm_to_utf8_stringn(value, &mut length) };

    if pointer.is_null() {
        return None;
    }

    // SAFETY: Guile wrote `length` bytes at `pointer`; the slice borrows them
    // only until `free` below, after the Rust copy is made.
    let bytes = unsafe { slice::from_raw_parts(pointer.cast::<u8>(), length) };
    let text = String::from_utf8_lossy(bytes).into_owned();

    // SAFETY: `scm_to_utf8_stringn` allocates with the C allocator, which
    // Guile's libc and this process share.
    unsafe {
        libc::free(pointer.cast());
    }

    Some(text)
}

pub fn protect(value: Scm) -> Scm {
    // SAFETY: keeps a live Guile value reachable from the GC until unprotect.
    unsafe { raw::scm_gc_protect_object(value) }
}

pub fn unprotect(value: Scm) -> Scm {
    // SAFETY: pairs with `protect` in `Root::drop`.
    unsafe { raw::scm_gc_unprotect_object(value) }
}

/// Run `body` with Guile's exception handler installed around it.  The caller
/// keeps both contexts alive for the duration of the call, and the callbacks
/// only touch them on Guile's own stack.
pub fn internal_catch(
    tag: Scm,
    body: CatchBody,
    body_data: *mut c_void,
    handler: CatchHandler,
    handler_data: *mut c_void,
) -> Scm {
    // SAFETY: all pointers are valid for the call; `script/mod.rs` constructs
    // the two contexts and reads them only after `scm_internal_catch` returns.
    unsafe { raw::scm_internal_catch(tag, body, body_data, handler, handler_data) }
}

#[cfg(test)]
mod tests {
    use super::Scm;
    use std::mem::{align_of, size_of};

    #[test]
    fn scm_keeps_the_pointer_abi() {
        assert_eq!(size_of::<Scm>(), size_of::<*mut std::ffi::c_void>());
        assert_eq!(align_of::<Scm>(), align_of::<*mut std::ffi::c_void>());
    }
}
