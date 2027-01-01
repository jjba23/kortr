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

use std::cell::{Cell, RefCell};
use std::panic::{AssertUnwindSafe, catch_unwind};

use libc::c_void;

use super::KeyProblem;
use super::sys;
use crate::campaign::{Campaign, CampaignError, Rgb};
use crate::map::{Division, LocalizedName, ProvinceData, ProvinceId, is_valid_key};

pub(super) const ENGINE_MODULE: &std::ffi::CStr = c"kortr engine";

/// Scheme-side wrapper that gives `schedule-event!` an optional payload
/// argument.  The C primitive `%schedule-event!` has a fixed three-argument
/// ABI and uses Scheme `#f` for "no payload"; the wrapper accepts two or
/// three arguments and answers `#f` for any other shape or a non-string
/// payload.
const SCHEDULE_EVENT_WRAPPER: &str = r#"
(define (schedule-event! tick name . payload)
  (if (null? payload)
      (%schedule-event! tick name #f)
      (if (and (pair? payload)
               (null? (cdr payload))
               (string? (car payload)))
          (%schedule-event! tick name (car payload))
          #f)))
"#;

pub(super) const ENGINE_EXPORTS: [&std::ffi::CStr; 23] = [
    c"province-count",
    c"province-keys",
    c"province-name",
    c"province-name-in",
    c"province-endonym",
    c"province-exonym",
    c"province-languages",
    c"province-kind",
    c"province-traits",
    c"province-owner",
    c"province-neighbors",
    c"map-language",
    c"map-name-in",
    c"map-year",
    c"province-data",
    c"province-data-at",
    c"scheduled-events",
    c"scheduled-events-detailed",
    c"schedule-event!",
    c"cancel-event!",
    c"set-province-owner!",
    c"set-realm-color!",
    c"set-realm-language!",
];

#[derive(Clone, Copy)]
struct CallbackValues {
    true_value: sys::Scm,
    false_value: sys::Scm,
    nil_value: sys::Scm,
}

type CapturedKey = (&'static str, String, KeyProblem);

thread_local! {
    static ACTIVE_CAMPAIGN: Cell<*mut Campaign> = const { Cell::new(std::ptr::null_mut()) };
    static CALLBACK_VALUES: Cell<CallbackValues> = const {
        Cell::new(CallbackValues {
            true_value: sys::Scm::NULL,
            false_value: sys::Scm::NULL,
            nil_value: sys::Scm::NULL,
        })
    };
    static CAPTURED_KEYS: RefCell<Option<Vec<CapturedKey>>> = const { RefCell::new(None) };
}

/// Records keys rejected by engine callbacks for the checker probe while it
/// is alive.  Dropping the guard stops recording, so an early return or panic
/// cannot leave key capture active.
pub(crate) struct KeyCapture;

impl KeyCapture {
    /// Start recording keys rejected by engine callbacks.
    pub(crate) fn start() -> Self {
        CAPTURED_KEYS.with(|keys| *keys.borrow_mut() = Some(Vec::new()));
        Self
    }

    /// Stop recording and return the keys rejected since [`KeyCapture::start`].
    pub(crate) fn finish(self) -> Vec<CapturedKey> {
        CAPTURED_KEYS.with(|keys| keys.borrow_mut().take().unwrap_or_default())
    }
}

impl Drop for KeyCapture {
    fn drop(&mut self) {
        CAPTURED_KEYS.with(|keys| {
            keys.borrow_mut().take();
        });
    }
}

fn record_key_issue(callback: &'static str, key: &str, problem: KeyProblem) {
    CAPTURED_KEYS.with(|keys| {
        if let Some(captured) = keys.borrow_mut().as_mut() {
            captured.push((callback, key.to_owned(), problem));
        }
    });
}

fn province_for_callback(
    callback: &'static str,
    campaign: &Campaign,
    key: &str,
) -> Option<ProvinceId> {
    match campaign.map().id_of(key) {
        Some(id) => Some(id),
        None => {
            let problem = if is_valid_key(key) {
                KeyProblem::UnknownProvince
            } else {
                KeyProblem::InvalidProvince
            };
            record_key_issue(callback, key, problem);
            None
        }
    }
}

fn record_realm_result(callback: &'static str, result: &Result<(), CampaignError>) {
    if let Err(CampaignError::InvalidRealmKey(key)) = result {
        record_key_issue(callback, key, KeyProblem::InvalidRealm);
    }
}

fn realm_key_for_callback(callback: &'static str, key: &str) -> bool {
    if is_valid_key(key) {
        true
    } else {
        record_key_issue(callback, key, KeyProblem::InvalidRealm);
        false
    }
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
            let id = province_for_callback("province-name", campaign, &key)?;
            campaign
                .map()
                .province(id)
                .map(|province| sys::from_utf8(&province.name))
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_name_in(key: sys::Scm, language: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            province_for_callback("province-name-in", campaign, &key)?;
            let language = sys::text(language)?;
            campaign
                .map()
                .province_name_in(&key, &language)
                .map(sys::from_utf8)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_endonym(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            province_for_callback("province-endonym", campaign, &key)?;
            campaign.map().province_endonym(&key).map(sys::from_utf8)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_exonym(key: sys::Scm, language: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            province_for_callback("province-exonym", campaign, &key)?;
            let language = sys::text(language)?;
            campaign
                .map()
                .province_exonym(&key, &language)
                .map(sys::from_utf8)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_languages(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            province_for_callback("province-languages", campaign, &key)?;
            let languages = campaign.map().province_languages(&key)?;
            let mut list = nil_scm();
            for language in languages.iter().rev() {
                list = sys::cons(sys::from_utf8(language), list);
            }
            Some(list)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_map_language() -> sys::Scm {
    callback(|| {
        with_campaign(|campaign| campaign.map().primary_language().map(sys::from_utf8)).flatten()
    })
}

unsafe extern "C" fn callback_map_name_in(language: sys::Scm) -> sys::Scm {
    callback(|| {
        let language = sys::text(language)?;
        with_campaign(|campaign| campaign.map().name_in(&language).map(sys::from_utf8)).flatten()
    })
}

fn list_scm(items: Vec<sys::Scm>) -> sys::Scm {
    let mut list = nil_scm();
    for item in items.into_iter().rev() {
        list = sys::cons(item, list);
    }
    list
}

fn pair_scm(key: sys::Scm, value: sys::Scm) -> sys::Scm {
    sys::cons(key, value)
}

fn alist_scm(entries: Vec<(&str, sys::Scm)>) -> sys::Scm {
    let pairs = entries
        .into_iter()
        .map(|(key, value)| pair_scm(sys::from_symbol(key), value))
        .collect();
    list_scm(pairs)
}

fn name_alist_scm(names: &[LocalizedName]) -> sys::Scm {
    let pairs = names
        .iter()
        .map(|entry| {
            pair_scm(
                sys::from_symbol(&entry.language),
                sys::from_utf8(&entry.name),
            )
        })
        .collect();
    list_scm(pairs)
}

fn division_scm(division: &Division) -> sys::Scm {
    let mut entries: Vec<(&str, sys::Scm)> = Vec::new();
    entries.push(("kind", sys::from_symbol(&division.kind)));
    if let Some(local_kind) = &division.local_kind {
        entries.push(("local-kind", sys::from_symbol(local_kind)));
    }
    entries.push(("name", sys::from_utf8(&division.name)));
    if let Some(inhabitants) = division.inhabitants {
        entries.push(("inhabitants", sys::from_u64(inhabitants)));
    }
    if let Some(role) = &division.role {
        entries.push(("role", sys::from_symbol(role)));
    }
    if !division.names.is_empty() {
        entries.push(("names", name_alist_scm(&division.names)));
    }
    alist_scm(entries)
}

fn province_data_scm(data: &ProvinceData) -> sys::Scm {
    let mut entries: Vec<(&str, sys::Scm)> = Vec::new();
    if let Some(country) = &data.country {
        entries.push(("country", sys::from_symbol(country)));
    }
    if let Some(culture) = &data.culture {
        entries.push(("culture", sys::from_symbol(culture)));
    }
    if let Some(religion) = &data.religion {
        entries.push(("religion", sys::from_symbol(religion)));
    }
    if let Some(inhabitants) = data.inhabitants {
        entries.push(("inhabitants", sys::from_u64(inhabitants)));
    }
    if !data.divisions.is_empty() {
        let divisions = data.divisions.iter().map(division_scm).collect();
        entries.push(("divisions", list_scm(divisions)));
    }
    if !data.traits.is_empty() {
        let traits = data
            .traits
            .iter()
            .map(|trait_| sys::from_symbol(trait_.name()))
            .collect();
        entries.push(("traits", list_scm(traits)));
    }
    if !data.properties.is_empty() {
        let properties = data
            .properties
            .iter()
            .map(|(key, value)| pair_scm(sys::from_symbol(key), sys::from_utf8(value)))
            .collect();
        entries.push(("properties", list_scm(properties)));
    }
    alist_scm(entries)
}

unsafe extern "C" fn callback_map_year() -> sys::Scm {
    callback(|| with_campaign(|campaign| campaign.map().year().map(sys::from_i32)).flatten())
}

unsafe extern "C" fn callback_province_data(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            province_for_callback("province-data", campaign, &key)?;
            campaign.map().province_data(&key).map(province_data_scm)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_data_at(key: sys::Scm, year: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            province_for_callback("province-data-at", campaign, &key)?;
            let year = sys::to_i32(year)?;
            campaign
                .map()
                .province_data_at(&key, year)
                .map(province_data_scm)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_kind(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            let id = province_for_callback("province-kind", campaign, &key)?;
            campaign
                .map()
                .province(id)
                .map(|province| sys::from_utf8(province.kind.as_str()))
        })
        .flatten()
    })
}

/// The terrain traits of a province, in dominant-first order.  Land provinces
/// answer land traits (mountainous, marsh, valley) and sea provinces sea traits
/// (rough, calm, tidal); a province without traits answers the empty list.
unsafe extern "C" fn callback_province_traits(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            let id = province_for_callback("province-traits", campaign, &key)?;
            campaign.map().province(id).map(|province| {
                let traits_ = province
                    .data
                    .traits
                    .iter()
                    .map(|trait_| sys::from_symbol(trait_.name()))
                    .collect();
                list_scm(traits_)
            })
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_owner(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            let id = province_for_callback("province-owner", campaign, &key)?;
            campaign.owner_key(id).map(sys::from_utf8)
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_province_neighbors(key: sys::Scm) -> sys::Scm {
    callback(|| {
        let key = sys::text(key)?;
        with_campaign(|campaign| {
            let id = province_for_callback("province-neighbors", campaign, &key)?;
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

unsafe extern "C" fn callback_scheduled_events() -> sys::Scm {
    callback(|| {
        with_campaign(|campaign| {
            let pairs = campaign
                .events()
                .iter()
                .map(|event| {
                    pair_scm(
                        sys::from_u64(u64::from(event.tick)),
                        sys::from_utf8(&event.name),
                    )
                })
                .collect();
            Some(list_scm(pairs))
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_scheduled_events_detailed() -> sys::Scm {
    callback(|| {
        with_campaign(|campaign| {
            let events = campaign
                .events()
                .iter()
                .map(|event| {
                    let payload = match event.payload.as_deref() {
                        Some(text) => sys::from_utf8(text),
                        None => false_scm(),
                    };
                    list_scm(vec![
                        sys::from_u64(u64::from(event.tick)),
                        sys::from_utf8(&event.name),
                        payload,
                    ])
                })
                .collect();
            Some(list_scm(events))
        })
        .flatten()
    })
}

unsafe extern "C" fn callback_schedule_event(
    tick: sys::Scm,
    name: sys::Scm,
    payload: sys::Scm,
) -> sys::Scm {
    callback(|| {
        let tick = u32::try_from(sys::to_i32(tick)?).ok()?;
        let name = sys::text(name)?;
        let payload = if payload == false_scm() {
            None
        } else {
            Some(sys::text(payload)?)
        };

        let scheduled = with_campaign(|campaign| {
            Some(
                campaign
                    .schedule_event_with_payload(tick, &name, payload.as_deref())
                    .is_ok(),
            )
        })
        .flatten()?;

        Some(boolean_scm(scheduled))
    })
}

unsafe extern "C" fn callback_cancel_event(name: sys::Scm) -> sys::Scm {
    callback(|| {
        let name = sys::text(name)?;
        if !is_valid_key(&name) {
            return None;
        }

        let cancelled = with_campaign(|campaign| Some(campaign.cancel_events(&name))).flatten()?;
        Some(sys::from_u64(cancelled as u64))
    })
}

unsafe extern "C" fn callback_set_province_owner(
    province_key: sys::Scm,
    realm_key: sys::Scm,
) -> sys::Scm {
    callback(|| {
        let province_key = sys::text(province_key)?;

        let changed = with_campaign(|campaign| {
            let id = province_for_callback("set-province-owner!", campaign, &province_key)?;
            let realm_key = sys::text(realm_key)?;
            let result = campaign.set_owner(id, &realm_key);
            record_realm_result("set-province-owner!", &result);
            Some(result.is_ok())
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

        let changed = with_campaign(|campaign| {
            if !realm_key_for_callback("set-realm-color!", &realm_key) {
                return None;
            }
            let color_text = sys::text(color_text)?;
            let color = Rgb::from_hex(&color_text)?;
            let result = campaign.set_realm_color(&realm_key, color);
            record_realm_result("set-realm-color!", &result);
            Some(result.is_ok())
        })
        .flatten()?;

        Some(boolean_scm(changed))
    })
}

unsafe extern "C" fn callback_set_realm_language(
    realm_key: sys::Scm,
    language: sys::Scm,
) -> sys::Scm {
    callback(|| {
        let realm_key = sys::text(realm_key)?;

        let changed = with_campaign(|campaign| {
            if !realm_key_for_callback("set-realm-language!", &realm_key) {
                return None;
            }
            let language = sys::text(language)?;
            let result = campaign.set_realm_language(&realm_key, &language);
            record_realm_result("set-realm-language!", &result);
            Some(result.is_ok())
        })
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
        c"province-name-in",
        2,
        callback_province_name_in as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-endonym",
        1,
        callback_province_endonym as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-exonym",
        2,
        callback_province_exonym as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-languages",
        1,
        callback_province_languages as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-kind",
        1,
        callback_province_kind as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-traits",
        1,
        callback_province_traits as *const () as *mut Raw,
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
        c"map-language",
        0,
        callback_map_language as *const () as *mut Raw,
    );
    sys::define_subr(
        c"map-name-in",
        1,
        callback_map_name_in as *const () as *mut Raw,
    );
    sys::define_subr(c"map-year", 0, callback_map_year as *const () as *mut Raw);
    sys::define_subr(
        c"province-data",
        1,
        callback_province_data as *const () as *mut Raw,
    );
    sys::define_subr(
        c"province-data-at",
        2,
        callback_province_data_at as *const () as *mut Raw,
    );
    sys::define_subr(
        c"scheduled-events",
        0,
        callback_scheduled_events as *const () as *mut Raw,
    );
    sys::define_subr(
        c"scheduled-events-detailed",
        0,
        callback_scheduled_events_detailed as *const () as *mut Raw,
    );
    sys::define_subr(
        c"%schedule-event!",
        3,
        callback_schedule_event as *const () as *mut Raw,
    );
    sys::define_subr(
        c"cancel-event!",
        1,
        callback_cancel_event as *const () as *mut Raw,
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
    sys::define_subr(
        c"set-realm-language!",
        2,
        callback_set_realm_language as *const () as *mut Raw,
    );

    // Define `schedule-event!` with its optional payload argument in the
    // current `(kortr engine)` module before exporting it.
    let _ = sys::eval_utf8(SCHEDULE_EVENT_WRAPPER);

    for name in ENGINE_EXPORTS {
        sys::export(name);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dropped_guard_stops_key_capture() {
        let panic = std::panic::catch_unwind(|| {
            let _capture = KeyCapture::start();
            record_key_issue("test", "missing", KeyProblem::UnknownProvince);
            panic!("simulated early exit");
        });
        assert!(panic.is_err());
        assert!(!CAPTURED_KEYS.with(|keys| keys.borrow().is_some()));

        record_key_issue("test", "ignored", KeyProblem::UnknownProvince);
        let capture = KeyCapture::start();
        assert!(capture.finish().is_empty());
    }
}
