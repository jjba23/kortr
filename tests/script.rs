// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! One end-to-end check of the Rust core, the Guile callbacks, the tick loop
//! and the software renderer.  A custom main keeps everything on the main
//! thread, which libguile requires.

use std::fmt::Debug;
use std::path::Path;
use std::process::ExitCode;

use kortr::campaign::Campaign;
use kortr::map::Map;
use kortr::render::RendererHost;
use kortr::render::plan::{RenderTier, RendererRequest};
use kortr::render::software::render_software;
use kortr::script::ScriptEngine;
use kortr::{ProvinceId, Rgb};

fn main() -> ExitCode {
    match run() {
        Ok(()) => {
            println!("script integration: ok");
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("script integration failed: {message}");
            ExitCode::FAILURE
        }
    }
}

fn check(condition: bool, message: impl Into<String>) -> Result<(), String> {
    if condition {
        Ok(())
    } else {
        Err(message.into())
    }
}

fn check_eq<T: PartialEq + Debug>(actual: T, expected: T, label: &str) -> Result<(), String> {
    if actual == expected {
        Ok(())
    } else {
        Err(format!("{label}: expected {expected:?}, got {actual:?}"))
    }
}

fn province(map: &Map, key: &str) -> Result<ProvinceId, String> {
    map.id_of(key)
        .ok_or_else(|| format!("missing province `{key}`"))
}

fn run() -> Result<(), String> {
    let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/demo");
    let map = Map::from_file(&directory.join("map.kortr")).map_err(|error| error.to_string())?;
    check_eq(map.name(), "The Amber Coast", "map name")?;
    check_eq(map.len(), 16, "province count")?;

    // Edge topology: orthogonal neighbours touch, diagonal ones do not.
    let northwatch = map.province(province(&map, "northwatch")?).unwrap();
    let neighbour_keys: Vec<&str> = northwatch
        .neighbors
        .iter()
        .map(|neighbor| map.province(*neighbor).unwrap().key.as_str())
        .collect();
    check(
        neighbour_keys.contains(&"frostmere")
            && neighbour_keys.contains(&"westreach")
            && neighbour_keys.contains(&"north_sea")
            && neighbour_keys.contains(&"west_sea"),
        format!("northwatch has unexpected neighbours: {neighbour_keys:?}"),
    )?;
    let frostmere = map.province(province(&map, "frostmere")?).unwrap();
    check(
        !frostmere.neighbors.contains(&province(&map, "kingsmere")?),
        "provinces that only share a corner must not be neighbours",
    )?;

    let mut campaign = Campaign::new(map);
    let frostmere_id = province(campaign.map(), "frostmere")?;
    let suncoast_id = province(campaign.map(), "suncoast")?;
    let kingsmere_id = province(campaign.map(), "kingsmere")?;
    let highfen_id = province(campaign.map(), "highfen")?;
    let redharbor_id = province(campaign.map(), "redharbor")?;
    let amberfield_id = province(campaign.map(), "amberfield")?;
    let vinewood_id = province(campaign.map(), "vinewood")?;
    let goldplain_id = province(campaign.map(), "goldplain")?;
    let west_sea_id = province(campaign.map(), "west_sea")?;
    let north_sea_id = province(campaign.map(), "north_sea")?;

    let engine = ScriptEngine::new().map_err(|error| error.to_string())?;

    // A rules file that never defines (kortr scenario) gets a clear error.
    let no_module_rules =
        std::env::temp_dir().join(format!("kortr-no-module-{}.scm", std::process::id()));
    std::fs::write(&no_module_rules, "(define (setup) #t)\n")
        .map_err(|error| format!("could not write no-module rules test file: {error}"))?;
    let result = engine.load_scenario(&mut campaign, &no_module_rules);
    let _ = std::fs::remove_file(&no_module_rules);
    let error = result
        .err()
        .ok_or_else(|| "a rules file without (kortr scenario) was accepted".to_owned())?;
    check(
        error
            .to_string()
            .contains("does not define the (kortr scenario) module"),
        format!("missing scenario module gave the wrong error: {error}"),
    )?;
    check_eq(campaign.owned_count(), 0, "owned after no-module rules")?;

    // A setup-only scenario: bad callback arguments must answer #f and leave
    // state alone, and a missing optional `tick` export must simply do nothing.
    let probe_rules =
        std::env::temp_dir().join(format!("kortr-probe-rules-{}.scm", std::process::id()));
    std::fs::write(
        &probe_rules,
        r##"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup))
(define (setup)
  (unless (eq? #f (set-province-owner! "missing" "aurora"))
    (error "accepted a missing province"))
  (unless (eq? #f (set-province-owner! "northwatch" "bad realm"))
    (error "accepted a bad realm key"))
  (unless (eq? #f (set-realm-color! "aurora" "not-a-colour"))
    (error "accepted a bad colour"))
  (unless (eq? #f (set-realm-color! "bad realm" "#112233"))
    (error "accepted a bad realm colour"))
  (unless (string=? "land" (province-kind "northwatch"))
    (error "wrong province kind"))
  (unless (string=? "Northwatch" (province-name "northwatch"))
    (error "wrong province name"))
  (unless (not (province-owner "northwatch"))
    (error "northwatch should be unowned"))
  (unless (eq? #f (province-neighbors "missing"))
    (error "missing neighbours should be #f"))
  (when (null? (province-neighbors "northwatch"))
    (error "northwatch should have neighbours"))
  (unless (= 16 (province-count))
    (error "wrong province count"))
  #t)
"##,
    )
    .map_err(|error| format!("could not write probe rules test file: {error}"))?;
    engine
        .load_scenario(&mut campaign, &probe_rules)
        .map_err(|error| format!("probe setup failed: {error}"))?;
    let _ = std::fs::remove_file(&probe_rules);
    check_eq(campaign.owned_count(), 0, "owned after bad callbacks")?;
    check_eq(campaign.realm_count(), 0, "realms after bad callbacks")?;
    engine
        .run_tick(&mut campaign, 1)
        .map_err(|error| format!("setup-only scenario tick failed: {error}"))?;
    check_eq(campaign.owned_count(), 0, "owned after tick without hook")?;
    check_eq(campaign.realm_count(), 0, "realms after tick without hook")?;

    // Now the real scenario: setup and ticks run through the callbacks.
    engine
        .load_scenario(&mut campaign, &directory.join("rules.scm"))
        .map_err(|error| error.to_string())?;
    check_eq(
        campaign.owner_key(frostmere_id),
        Some("aurora"),
        "frostmere owner after setup",
    )?;
    check_eq(
        campaign.owner_key(suncoast_id),
        Some("vesper"),
        "suncoast owner after setup",
    )?;
    check_eq(
        campaign.owner_key(kingsmere_id),
        Some("sylva"),
        "kingsmere owner after setup",
    )?;
    check_eq(
        campaign.owner_key(highfen_id),
        None,
        "highfen owner after setup",
    )?;
    check_eq(
        campaign
            .realm_by_key("aurora")
            .and_then(|realm| realm.color),
        Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "aurora colour",
    )?;

    // Tick 1: each realm claims the first frontier province it can reach.
    engine
        .run_tick(&mut campaign, 1)
        .map_err(|error| error.to_string())?;
    check_eq(
        campaign.owner_key(highfen_id),
        Some("aurora"),
        "highfen owner after tick 1",
    )?;
    check_eq(
        campaign.owner_key(redharbor_id),
        Some("vesper"),
        "redharbor owner after tick 1",
    )?;
    check_eq(
        campaign.owner_key(amberfield_id),
        Some("sylva"),
        "amberfield owner after tick 1",
    )?;

    // Reloading a setup-only file must drop the old `tick` export.  If the
    // persistent scenario module kept it, tick 2 would claim vinewood and
    // goldplain here.
    let setup_only_rules =
        std::env::temp_dir().join(format!("kortr-setup-only-{}.scm", std::process::id()));
    std::fs::write(
        &setup_only_rules,
        "(define-module (kortr scenario)\n  #:use-module (kortr engine)\n  #:export (setup))\n(define (setup) #t)\n",
    )
    .map_err(|error| format!("could not write setup-only rules test file: {error}"))?;
    engine
        .load_scenario(&mut campaign, &setup_only_rules)
        .map_err(|error| format!("setup-only reload failed: {error}"))?;
    let _ = std::fs::remove_file(&setup_only_rules);
    engine
        .run_tick(&mut campaign, 2)
        .map_err(|error| format!("tick after setup-only reload failed: {error}"))?;
    check_eq(campaign.owned_count(), 10, "owned after stale-hook check")?;
    check_eq(
        campaign.owner_key(vinewood_id),
        None,
        "vinewood must stay unowned when the new scenario has no tick",
    )?;
    check_eq(
        campaign.owner_key(goldplain_id),
        None,
        "goldplain must stay unowned when the new scenario has no tick",
    )?;

    // Reload the full scenario, then run tick 2: the last two unowned land
    // provinces are claimed.
    engine
        .load_scenario(&mut campaign, &directory.join("rules.scm"))
        .map_err(|error| format!("demo reload failed: {error}"))?;
    engine
        .run_tick(&mut campaign, 2)
        .map_err(|error| error.to_string())?;
    check_eq(
        campaign.owner_key(vinewood_id),
        Some("aurora"),
        "vinewood owner after tick 2",
    )?;
    check_eq(
        campaign.owner_key(goldplain_id),
        Some("vesper"),
        "goldplain owner after tick 2",
    )?;
    check_eq(campaign.owned_count(), 12, "owned provinces after tick 2")?;
    check_eq(
        campaign.owner_key(west_sea_id),
        None,
        "west_sea stays unowned",
    )?;
    check_eq(campaign.realm_count(), 3, "realm count")?;

    // Render at 320x200: the 960x600 map scales by 1/3 and fills the frame.
    let frame = render_software(&campaign, 320, 200).map_err(|error| error.to_string())?;
    check_eq(
        frame.province_at(136, 102),
        Some(amberfield_id),
        "picking amberfield",
    )?;
    check_eq(
        frame.pixel(136, 102),
        Some(Rgb::new(0x4b, 0x9a, 0x68)),
        "amberfield colour",
    )?;
    check_eq(
        frame.province_at(0, 0),
        Some(north_sea_id),
        "picking the north sea corner",
    )?;

    // The built-in renderer host resolves Auto to the one backend built today
    // and refuses an explicit request for an unavailable tier.
    let host = RendererHost::built_in();
    let selected = host
        .select(RendererRequest::Auto)
        .map_err(|error| error.to_string())?;
    check_eq(selected.tier(), RenderTier::Software, "auto renderer tier")?;
    check(
        host.select(RendererRequest::Native).is_err(),
        "a native request must fail while no native backend is registered",
    )?;

    // A Scheme exception comes back as an error, not a crash.
    let bad_rules =
        std::env::temp_dir().join(format!("kortr-bad-rules-{}.scm", std::process::id()));
    std::fs::write(&bad_rules, "(error \"deliberate boom\")\n")
        .map_err(|error| format!("could not write bad rules test file: {error}"))?;
    let result = engine.load_scenario(&mut campaign, &bad_rules);
    let _ = std::fs::remove_file(&bad_rules);

    let error = result
        .err()
        .ok_or_else(|| "a rules file that raises an error was accepted".to_owned())?;
    let message = error.to_string();
    check(
        message.contains("deliberate boom"),
        format!("Scheme error lost its reason: {message}"),
    )?;

    Ok(())
}
