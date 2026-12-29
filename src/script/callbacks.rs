// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! The Scheme-facing callbacks and the temporary campaign borrow they use.
//!
//! Everything in this file sits on the C ABI boundary.  No panic may cross
//! back into libguile, and no Scheme value outlives the synchronous call that
//! created it.  The runtime in the parent module looks up hooks and catches
//! exceptions; this module only translates calls and validates arguments.

use std::cell::Cell;
use std::panic::{AssertUnwindSafe, catch_unwind};

use libc::c_void;

use super::sys;
use crate::campaign::{Campaign, Rgb};

pub(super) const ENGINE_MODULE: &std::ffi::CStr = c"kortr engine";
pub(super) const ENGINE_EXPORTS: [&std::ffi::CStr; 8] = [
    c"province-count",
    c"province-keys",
    c"province-name",
    c"province-kind",
    c"province-owner",
    c"province-neighbors",
    c"set-province-owner!",
    c"set-realm-color!",
];

#[derive(Clone, Copy)]
struct CallbackValues {
    true_value: sys::Scm,
    false_value: sys::Scm,
    nil_value: sys::Scm,
}

thread_local! {
    static ACTIVE_CAMPAIGN: Cell<*mut Campaign> = const { Cell::new(std::ptr::null_mut()) };
    static CALLBACK_VALUES: Cell<CallbackValues> = const {
        Cell::new(CallbackValues {
            true_value: sys::Scm::NULL,
            false_value: sys::Scm::NULL,
            nil_value: sys::Scm::NULL,
        })
    };
}

/// Store the Scheme constants used to build callback results.  Called once
/// after the runtime has been initialised.
pub(super) fn set_runtime_values(true_value: sys::Scm, false_value: sys::Scm, nil_value: sys::Scm) {
    CALLBACK_VALUES.with(|values| {
        values.set(CallbackValues {
            true_value,
            false_value,
            nil_value,
        })
    });
}

/// Installs the campaign pointer for the duration of a synchronous Scheme
/// call and restores the previous pointer on every exit path, including a
/// caught Scheme exception or an early Rust error.
pub(super) struct ActiveCampaign {
    previous: *mut Campaign,
}

impl ActiveCampaign {
    pub(super) fn enter(campaign: &mut Campaign) -> Self {
        let current = campaign as *mut Campaign;
        let previous = ACTIVE_CAMPAIGN.with(|slot| {
            let previous = slot.get();
            slot.set(current);
            previous
        });
        Self { previous }
    }
}

impl Drop for ActiveCampaign {
    fn drop(&mut self) {
        ACTIVE_CAMPAIGN.with(|slot| slot.set(self.previous));
    }
}

fn with_campaign<R>(body: impl FnOnce(&mut Campaign) -> R) -> Option<R> {
    let pointer = ACTIVE_CAMPAIGN.with(Cell::get);
    if pointer.is_null() {
        return None;
    }

    // SAFETY: `ActiveCampaign::enter` set this pointer from a live `&mut
    // Campaign` immediately before the synchronous Scheme call on this thread.
    // The guard clears it when that call returns, and no Scheme code can run
    // after that.  Callbacks never keep this reference beyond their call.
    let campaign = unsafe { &mut *pointer };
    Some(body(campaign))
}

fn true_scm() -> sys::Scm {
    CALLBACK_VALUES.with(|values| values.get().true_value)
}

fn false_scm() -> sys::Scm {
    CALLBACK_VALUES.with(|values| values.get().false_value)
}

fn nil_scm() -> sys::Scm {
    CALLBACK_VALUES.with(|values| values.get().nil_value)
}

fn boolean_scm(value: bool) -> sys::Scm {
    if value { true_scm() } else { false_scm() }
}

/// Run a Rust callback body, converting `None`, a panic or an invalid
/// argument into Scheme `#f`.  Nothing unwinds across the C ABI.
fn callback(body: impl FnOnce() -> Option<sys::Scm>) -> sys::Scm {
    match catch_unwind(AssertUnwindSafe(body)) {
        Ok(Some(value)) => value,
        _ => false_scm(),
    }
}

unsafe extern "C" fn callback_province_count() -> sys::Scm {
    callback(|| {
        with_campaign(|campaign| Some(sys::from_uint32(campaign.map().len() as u32))).flatten()
    })
}

unsafe extern "C" fn callback_province_keys() -> sys::Scm {
    callback(|| {
        with_campaign(|campaign| {
            let mut list = nil_scm();
            for province in campaign.map().provinces().iter().rev() {
                list = sys::cons(sys::from_utf8(&province.key), list);
            }
            Some(list)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_name(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            campaign
                .map()
                .province_by_key(&key)
                .map(|province| sys::from_utf8(&province.name))
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_kind(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            campaign
                .map()
                .province_by_key(&key)
                .map(|province| sys::from_utf8(province.kind.as_str()))
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_owner(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            let id = campaign.map().id_of(&key)?;
            campaign.owner_key(id).map(sys::from_utf8)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_neighbors(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            let id = campaign.map().id_of(&key)?;
            let map = campaign.map();
            let province = map.province(id)?;
            let mut list = nil_scm();

            for neighbour_id in province.neighbors.iter().rev() {
                let neighbour = map.province(*neighbour_id)?;
                list = sys::cons(sys::from_utf8(&neighbour.key), list);
            }

            Some(list)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_set_province_owner(
    province_key: sys::Scm,
    realm_key: sys::Scm,
) -> sys::Scm {
    callback(|| {
        let province_key = sys::text(province_key)?;
        let realm_key = sys::text(realm_key)?;

        let changed = with_campaign(|campaign| {
            let id = campaign.map().id_of(&province_key)?;
            Some(campaign.set_owner(id, &realm_key).is_ok())
        })
        .flatten()?;

        Some(boolean_scm(changed))
    })
}

unsafe extern "C" fn callback_set_realm_color(
    realm_key: sys::Scm,
    color_text: sys::Scm,
) -> sys::Scm {
    callback(|| {
        let realm_key = sys::text(realm_key)?;
        let color_text = sys::text(color_text)?;
        let color = Rgb::from_hex(&color_text)?;

        let changed =
            with_campaign(|campaign| Some(campaign.set_realm_color(&realm_key, color).is_ok()))
                .flatten()?;

        Some(boolean_scm(changed))
    })
}

/// Runs while `scm_c_define_module` has made `(kortr engine)` current.
pub(super) unsafe extern "C" fn init_engine_module(_data: *mut c_void) {
    use libc::c_void as Raw;

    sys::define_subr(
        c"province-count",
        0,
        callback_province_count as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-keys",
        0,
        callback_province_keys as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-name",
        1,
        callback_province_name as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-kind",
        1,
        callback_province_kind as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-owner",
        1,
        callback_province_owner as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-neighbors",
        1,
        callback_province_neighbors as *const () as *mut Raw,
    );
    sys::define_subr(
        c"set-province-owner!",
        2,
        callback_set_province_owner as *const () as *mut Raw,
    );
    sys::define_subr(
        c"set-realm-color!",
        2,
        callback_set_realm_color as *const () as *mut Raw,
    );

    for name in ENGINE_EXPORTS {
        sys::export(name);
    }
}
