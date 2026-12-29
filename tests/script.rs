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
    check_eq(map.name(), "The Netherlands", "map name")?;
    check_eq(map.len(), 15, "province count")?;
    check_eq(map.width(), 1440, "map width")?;
    check_eq(map.height(), 810, "map height")?;

    let neighbours = |key: &str| -> Result<Vec<String>, String> {
        let id = province(&map, key)?;
        let province = map
            .province(id)
            .ok_or_else(|| format!("missing province data for `{key}`"))?;
        Ok(province
            .neighbors
            .iter()
            .map(|neighbor| map.province(*neighbor).unwrap().key.clone())
            .collect())
    };

    // Lock the whole neighbour graph: 23 shared-edge land borders, 9 coast
    // links and 2 shared-edge seams between the three sea zones.
    let topology: &[(&str, &[&str])] = &[
        (
            "north_sea",
            &[
                "noord_holland",
                "wadden_sea",
                "zeeland",
                "zeeland_delta",
                "zuid_holland",
            ],
        ),
        (
            "wadden_sea",
            &["friesland", "groningen", "noord_holland", "north_sea"],
        ),
        (
            "zeeland_delta",
            &["noord_brabant", "north_sea", "zeeland", "zuid_holland"],
        ),
        ("groningen", &["drenthe", "friesland", "wadden_sea"]),
        (
            "friesland",
            &[
                "drenthe",
                "flevoland",
                "groningen",
                "noord_holland",
                "overijssel",
                "wadden_sea",
            ],
        ),
        ("drenthe", &["friesland", "groningen", "overijssel"]),
        (
            "overijssel",
            &["drenthe", "flevoland", "friesland", "gelderland"],
        ),
        (
            "flevoland",
            &[
                "friesland",
                "gelderland",
                "noord_holland",
                "overijssel",
                "utrecht",
            ],
        ),
        (
            "gelderland",
            &[
                "flevoland",
                "limburg",
                "noord_brabant",
                "overijssel",
                "utrecht",
                "zuid_holland",
            ],
        ),
        (
            "utrecht",
            &["flevoland", "gelderland", "noord_holland", "zuid_holland"],
        ),
        (
            "noord_holland",
            &[
                "flevoland",
                "friesland",
                "north_sea",
                "utrecht",
                "wadden_sea",
                "zuid_holland",
            ],
        ),
        (
            "zuid_holland",
            &[
                "gelderland",
                "noord_brabant",
                "noord_holland",
                "north_sea",
                "utrecht",
                "zeeland",
                "zeeland_delta",
            ],
        ),
        (
            "zeeland",
            &[
                "noord_brabant",
                "north_sea",
                "zeeland_delta",
                "zuid_holland",
            ],
        ),
        (
            "noord_brabant",
            &[
                "gelderland",
                "limburg",
                "zeeland",
                "zeeland_delta",
                "zuid_holland",
            ],
        ),
        ("limburg", &["gelderland", "noord_brabant"]),
    ];
    for &(key, expected) in topology {
        let mut actual = neighbours(key)?;
        actual.sort();
        let expected: Vec<String> = expected.iter().map(|key| (*key).to_owned()).collect();
        check_eq(actual, expected, &format!("neighbours of {key}"))?;
    }

    // Extra rings belong to their province and need no separate link: Texel
    // is part of Noord-Holland, the Wadden islands belong to Friesland and
    // Groningen, and Zeeland's detached land is split across three rings.
    let ring_count = |key: &str| map.province_by_key(key).map(|p| p.polygons.len());
    for (key, expected) in [
        ("groningen", 3),
        ("friesland", 6),
        ("drenthe", 1),
        ("overijssel", 1),
        ("flevoland", 1),
        ("gelderland", 1),
        ("utrecht", 1),
        ("noord_holland", 2),
        ("zuid_holland", 1),
        ("zeeland", 3),
        ("noord_brabant", 1),
        ("limburg", 1),
        ("north_sea", 1),
        ("wadden_sea", 1),
        ("zeeland_delta", 1),
    ] {
        check_eq(
            ring_count(key),
            Some(expected),
            &format!("{key} ring count"),
        )?;
    }

    let mut campaign = Campaign::new(map);
    let groningen_id = province(campaign.map(), "groningen")?;
    let friesland_id = province(campaign.map(), "friesland")?;
    let drenthe_id = province(campaign.map(), "drenthe")?;
    let overijssel_id = province(campaign.map(), "overijssel")?;
    let flevoland_id = province(campaign.map(), "flevoland")?;
    let gelderland_id = province(campaign.map(), "gelderland")?;
    let utrecht_id = province(campaign.map(), "utrecht")?;
    let noord_holland_id = province(campaign.map(), "noord_holland")?;
    let zuid_holland_id = province(campaign.map(), "zuid_holland")?;
    let zeeland_id = province(campaign.map(), "zeeland")?;
    let noord_brabant_id = province(campaign.map(), "noord_brabant")?;
    let limburg_id = province(campaign.map(), "limburg")?;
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
  (unless (eq? #f (set-province-owner! "missing" "frisia"))
    (error "accepted a missing province"))
  (unless (eq? #f (set-province-owner! "groningen" "bad realm"))
    (error "accepted a bad realm key"))
  (unless (eq? #f (set-realm-color! "frisia" "not-a-colour"))
    (error "accepted a bad colour"))
  (unless (eq? #f (set-realm-color! "bad realm" "#112233"))
    (error "accepted a bad realm colour"))
  (unless (string=? "land" (province-kind "groningen"))
    (error "wrong province kind"))
  (unless (string=? "Groningen" (province-name "groningen"))
    (error "wrong province name"))
  (unless (not (province-owner "groningen"))
    (error "groningen should be unowned"))
  (unless (eq? #f (province-neighbors "missing"))
    (error "missing neighbours should be #f"))
  (when (null? (province-neighbors "groningen"))
    (error "groningen should have neighbours"))
  (unless (= 15 (province-count))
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
    for (id, realm, label) in [
        (groningen_id, "frisia", "groningen owner after setup"),
        (friesland_id, "frisia", "friesland owner after setup"),
        (drenthe_id, "frisia", "drenthe owner after setup"),
        (
            noord_holland_id,
            "holland",
            "noord_holland owner after setup",
        ),
        (zuid_holland_id, "holland", "zuid_holland owner after setup"),
        (utrecht_id, "holland", "utrecht owner after setup"),
        (
            noord_brabant_id,
            "brabant",
            "noord_brabant owner after setup",
        ),
    ] {
        check_eq(campaign.owner_key(id), Some(realm), label)?;
    }
    check_eq(
        campaign.owner_key(overijssel_id),
        None,
        "overijssel owner after setup",
    )?;
    check_eq(
        campaign.owner_key(zeeland_id),
        None,
        "zeeland owner after setup",
    )?;
    check_eq(
        campaign
            .realm_by_key("frisia")
            .and_then(|realm| realm.color),
        Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "frisia colour",
    )?;
    check_eq(campaign.owned_count(), 7, "owned after setup")?;

    // Tick 1: each realm claims the first frontier province it can reach.
    engine
        .run_tick(&mut campaign, 1)
        .map_err(|error| error.to_string())?;
    check_eq(
        campaign.owner_key(overijssel_id),
        Some("frisia"),
        "overijssel owner after tick 1",
    )?;
    check_eq(
        campaign.owner_key(flevoland_id),
        Some("holland"),
        "flevoland owner after tick 1",
    )?;
    check_eq(
        campaign.owner_key(gelderland_id),
        Some("brabant"),
        "gelderland owner after tick 1",
    )?;
    check_eq(campaign.owned_count(), 10, "owned after tick 1")?;

    // Reloading a setup-only file must drop the old `tick` export.  If the
    // persistent scenario module kept it, tick 2 would claim Zeeland and
    // Limburg here.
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
        campaign.owner_key(zeeland_id),
        None,
        "zeeland must stay unowned when the new scenario has no tick",
    )?;
    check_eq(
        campaign.owner_key(limburg_id),
        None,
        "limburg must stay unowned when the new scenario has no tick",
    )?;

    // Reload the full scenario, then run tick 2: Holland claims Zeeland and
    // Brabant claims Limburg, so all twelve land provinces are owned.
    engine
        .load_scenario(&mut campaign, &directory.join("rules.scm"))
        .map_err(|error| format!("demo reload failed: {error}"))?;
    engine
        .run_tick(&mut campaign, 2)
        .map_err(|error| error.to_string())?;
    check_eq(
        campaign.owner_key(zeeland_id),
        Some("holland"),
        "zeeland owner after tick 2",
    )?;
    check_eq(
        campaign.owner_key(limburg_id),
        Some("brabant"),
        "limburg owner after tick 2",
    )?;
    check_eq(campaign.owned_count(), 12, "owned provinces after tick 2")?;
    check_eq(
        campaign.owner_key(north_sea_id),
        None,
        "north_sea stays unowned",
    )?;
    check_eq(campaign.realm_count(), 3, "realm count")?;

    // Render at 480x270: the 1440x810 map scales by 1/3 and fills the frame.
    let frame = render_software(&campaign, 480, 270).map_err(|error| error.to_string())?;
    check_eq(
        frame.province_at(311, 26),
        Some(groningen_id),
        "picking groningen",
    )?;
    check_eq(
        frame.pixel(311, 26),
        Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "groningen colour",
    )?;
    check_eq(
        frame.province_at(216, 49),
        Some(noord_holland_id),
        "picking Texel as part of Noord-Holland",
    )?;
    check_eq(
        frame.pixel(216, 49),
        Some(Rgb::new(0xcb, 0x59, 0x46)),
        "Texel colour",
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
