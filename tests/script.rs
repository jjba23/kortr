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
use kortr::save::{load_save, save_text};
use kortr::script::ScriptEngine;
use kortr::{MapMode, ProvinceId, Rgb, Viewer};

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
    let map = Map::from_file(&directory.join("map.scm")).map_err(|error| error.to_string())?;
    check_eq(map.name(), "The Low Countries", "map name")?;
    check_eq(map.len(), 26, "province count")?;
    check_eq(map.width(), 1440, "map width")?;
    check_eq(map.height(), 1140, "map height")?;
    check_eq(map.primary_language(), Some("en"), "map primary language")?;
    check_eq(
        map.name_for(&Viewer::default()),
        "The Low Countries",
        "default map name",
    )?;
    check_eq(
        map.name_for(&Viewer::new(["nl"])),
        "De Lage Landen",
        "Dutch map name",
    )?;
    check_eq(
        map.name_for(&Viewer::new(["fy"])),
        "De Lege Lannen",
        "Frisian map name",
    )?;
    check_eq(
        map.province_endonym("friesland"),
        Some("Fryslân"),
        "Friesland endonym",
    )?;
    check_eq(
        map.province_endonym("brussels"),
        Some("Brussels Hoofdstedelijk Gewest"),
        "Brussels first endonym",
    )?;
    check_eq(
        map.province_exonym("brussels", "fr"),
        None,
        "French is also a Brussels own language",
    )?;
    check_eq(
        map.province_exonym("brussels", "de"),
        Some("Region Brüssel-Hauptstadt"),
        "German exonym for Brussels",
    )?;
    check_eq(
        map.province_name_in("noord_holland", "en"),
        Some("North Holland"),
        "default English name for Noord-Holland",
    )?;
    check_eq(
        map.province_exonym("noord_holland", "de"),
        Some("Nordholland"),
        "German exonym for Noord-Holland",
    )?;
    check_eq(
        map.province_name_in("limburg", "fr"),
        Some("Limburg"),
        "untranslated language falls back to the endonym",
    )?;

    check_eq(map.year(), Some(2024), "map reference year")?;
    let modern_groningen = map
        .province_data("groningen")
        .ok_or_else(|| "groningen has no province data".to_owned())?;
    check_eq(
        modern_groningen.country.as_deref(),
        Some("netherlands"),
        "modern groningen country",
    )?;
    check_eq(
        modern_groningen.culture.as_deref(),
        Some("dutch"),
        "modern groningen culture",
    )?;
    check_eq(
        modern_groningen.religion.as_deref(),
        Some("secular"),
        "modern groningen religion",
    )?;
    check_eq(
        modern_groningen.inhabitants,
        Some(596_000),
        "modern groningen inhabitants",
    )?;
    check_eq(
        modern_groningen.property("nuts2021"),
        Some("NL11"),
        "groningen nuts property",
    )?;
    check_eq(
        modern_groningen.divisions.len(),
        4,
        "modern groningen divisions",
    )?;
    check_eq(
        modern_groningen.divisions[0].local_kind.as_deref(),
        Some("gemeente"),
        "Dutch municipality local kind",
    )?;
    check_eq(
        modern_groningen.divisions[0].role.as_deref(),
        Some("provincial-capital"),
        "Groningen city role",
    )?;
    check_eq(
        modern_groningen.divisions[0].localized_name("fy"),
        Some("Grins"),
        "Groningen localized division name",
    )?;

    let roman_liege = map
        .province_data_at("liege", 100)
        .ok_or_else(|| "liege has no data at year 100".to_owned())?;
    check_eq(
        roman_liege.country.as_deref(),
        Some("rome"),
        "Roman-era Liege country",
    )?;
    check_eq(
        roman_liege.culture.as_deref(),
        Some("latin"),
        "Roman-era Liege culture",
    )?;
    check_eq(
        roman_liege.religion.as_deref(),
        Some("roman-pagan"),
        "Roman-era Liege religion",
    )?;
    check_eq(
        roman_liege.divisions[0].kind.as_str(),
        "civitas",
        "Roman-era Liege division kind",
    )?;

    let medieval_groningen = map
        .province_data_at("groningen", 1200)
        .ok_or_else(|| "groningen has no data at year 1200".to_owned())?;
    check_eq(
        medieval_groningen.country.as_deref(),
        Some("frisia"),
        "medieval groningen country",
    )?;
    check_eq(
        medieval_groningen.culture.as_deref(),
        Some("frisian"),
        "medieval groningen culture",
    )?;
    check_eq(
        medieval_groningen.religion.as_deref(),
        Some("catholic"),
        "medieval groningen religion",
    )?;

    let modern_brussels = map
        .province_data("brussels")
        .ok_or_else(|| "brussels has no province data".to_owned())?;
    check_eq(
        modern_brussels.country.as_deref(),
        Some("belgium"),
        "modern brussels country",
    )?;
    check_eq(
        modern_brussels.culture.as_deref(),
        Some("belgian"),
        "modern brussels culture",
    )?;
    check_eq(
        modern_brussels.inhabitants,
        Some(1_270_000),
        "modern brussels inhabitants",
    )?;
    check_eq(
        modern_brussels.divisions[0].local_kind.as_deref(),
        Some("gemeente/commune"),
        "Brussels bilingual local kind",
    )?;
    check_eq(
        modern_brussels.divisions[0].role.as_deref(),
        Some("national-capital"),
        "Brussels city role",
    )?;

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

    // Lock the whole neighbour graph: shared-edge land borders (including
    // the Netherlands-Belgium border), sea links and the Brussels enclave
    // link, plus the shared-edge seams between the three sea zones.
    let topology: &[(&str, &[&str])] = &[
        (
            "north_sea",
            &[
                "noord_holland",
                "wadden_sea",
                "west_vlaanderen",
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
                "antwerpen",
                "noord_brabant",
                "north_sea",
                "oost_vlaanderen",
                "west_vlaanderen",
                "zeeland_delta",
                "zuid_holland",
            ],
        ),
        (
            "noord_brabant",
            &[
                "antwerpen",
                "gelderland",
                "limburg",
                "limburg_be",
                "zeeland",
                "zeeland_delta",
                "zuid_holland",
            ],
        ),
        (
            "limburg",
            &["gelderland", "liege", "limburg_be", "noord_brabant"],
        ),
        (
            "antwerpen",
            &[
                "limburg_be",
                "noord_brabant",
                "oost_vlaanderen",
                "vlaams_brabant",
                "zeeland",
            ],
        ),
        (
            "limburg_be",
            &[
                "antwerpen",
                "liege",
                "limburg",
                "noord_brabant",
                "vlaams_brabant",
            ],
        ),
        (
            "oost_vlaanderen",
            &[
                "antwerpen",
                "hainaut",
                "vlaams_brabant",
                "west_vlaanderen",
                "zeeland",
            ],
        ),
        (
            "vlaams_brabant",
            &[
                "antwerpen",
                "brabant_wallon",
                "brussels",
                "hainaut",
                "liege",
                "limburg_be",
                "oost_vlaanderen",
            ],
        ),
        (
            "west_vlaanderen",
            &["hainaut", "north_sea", "oost_vlaanderen", "zeeland"],
        ),
        (
            "brabant_wallon",
            &["hainaut", "liege", "namur", "vlaams_brabant"],
        ),
        (
            "hainaut",
            &[
                "brabant_wallon",
                "namur",
                "oost_vlaanderen",
                "vlaams_brabant",
                "west_vlaanderen",
            ],
        ),
        (
            "liege",
            &[
                "brabant_wallon",
                "limburg",
                "limburg_be",
                "luxembourg_be",
                "namur",
                "vlaams_brabant",
            ],
        ),
        ("luxembourg_be", &["liege", "namur"]),
        (
            "namur",
            &["brabant_wallon", "hainaut", "liege", "luxembourg_be"],
        ),
        ("brussels", &["vlaams_brabant"]),
    ];
    for &(key, expected) in topology {
        let mut actual = neighbours(key)?;
        actual.sort();
        let expected: Vec<String> = expected.iter().map(|key| (*key).to_owned()).collect();
        check_eq(actual, expected, &format!("neighbours of {key}"))?;
    }

    // Extra rings belong to their province and need no separate link: Texel
    // is part of Noord-Holland, the Wadden islands belong to Friesland and
    // Groningen, Zeeland's detached land is split across three rings, and
    // several Belgian provinces have exclaves or multiple rings.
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
        ("antwerpen", 2),
        ("limburg_be", 2),
        ("oost_vlaanderen", 1),
        ("vlaams_brabant", 1),
        ("west_vlaanderen", 1),
        ("brabant_wallon", 1),
        ("hainaut", 2),
        ("liege", 1),
        ("luxembourg_be", 1),
        ("namur", 1),
        ("brussels", 1),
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
    let antwerpen_id = province(campaign.map(), "antwerpen")?;
    let limburg_be_id = province(campaign.map(), "limburg_be")?;
    let oost_vlaanderen_id = province(campaign.map(), "oost_vlaanderen")?;
    let vlaams_brabant_id = province(campaign.map(), "vlaams_brabant")?;
    let brussels_id = province(campaign.map(), "brussels")?;

    let engine = ScriptEngine::new().map_err(|error| error.to_string())?;

    // map.scm is a sandboxed Scheme program: helpers, macros, SRFI-1 and
    // (ice-9 match) work, and its final value is validated as map data.
    let program_map = engine
        .load_map_source(
            r#"
(define-syntax-rule (scaled n) (* 2 n))
(define (choose xs) (car (delete-duplicates xs)))
(let ((n 21))
  (match (list 'alpha n)
    (('alpha value)
     `(map
        (name "Sandbox Map")
        (size 100 100)
        (province alpha
          (name "Alpha")
          (kind land)
          (culture ,(choose '(latin latin dutch)))
          (inhabitants ,(scaled value))
          (polygon 0 0 100 0 100 100 0 100))))))
"#,
        )
        .map_err(|error| format!("sandboxed map program failed: {error}"))?;
    check_eq(program_map.name(), "Sandbox Map", "sandbox map name")?;
    check_eq(
        program_map
            .province_data("alpha")
            .and_then(|data| data.culture.as_deref()),
        Some("latin"),
        "sandbox map culture from SRFI-1 helper",
    )?;
    check_eq(
        program_map
            .province_data("alpha")
            .and_then(|data| data.inhabitants),
        Some(42),
        "sandbox map computed inhabitants",
    )?;

    // The static data path is still fast and keeps source line numbers.
    let static_error = engine
        .load_map_source(
            r#"'(map
  (size 100 100)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 5 5 10 10)))"#,
        )
        .unwrap_err();
    check_eq(static_error.line, Some(6), "static map error line")?;
    check(
        static_error.to_string().contains("zero area"),
        format!("static map error lost its reason: {static_error}"),
    )?;

    // File, process and clock bindings are absent from the map sandbox.
    let escaped =
        std::env::temp_dir().join(format!("kortr-sandbox-escaped-{}", std::process::id()));
    for source in [
        r#"(open-input-file "/etc/passwd")"#.to_owned(),
        format!(r#"(system "touch {}")"#, escaped.display()),
        "(get-internal-real-time)".to_owned(),
    ] {
        let error = engine.load_map_source(&source).unwrap_err();
        check(
            error.to_string().contains("map program failed"),
            format!("forbidden map operation was not rejected: {error}"),
        )?;
    }
    check(
        !escaped.exists(),
        "sandboxed map program executed a shell command",
    )?;

    // Infinite programs are stopped by the sandbox time limit.
    let timeout_error = engine.load_map_source("(let loop () (loop))").unwrap_err();
    check(
        timeout_error.to_string().contains("map program failed"),
        format!("infinite map program was not stopped: {timeout_error}"),
    )?;

    // The runtime and static path still work after a rejected program.
    let after_rejection = engine
        .load_map_source(
            r#"'(map
  (size 10 10)
  (province a (name "A") (kind land) (polygon 0 0 10 0 10 10 0 10)))"#,
        )
        .map_err(|error| format!("map load after sandbox errors failed: {error}"))?;
    check_eq(after_rejection.len(), 1, "map load after sandbox errors")?;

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
  (unless (= 26 (province-count))
    (error "wrong province count"))
  (unless (string=? "en" (map-language))
    (error "wrong map language"))
  (unless (string=? "De Lage Landen" (map-name-in "nl"))
    (error "wrong Dutch map name"))
  (unless (string=? "The Low Countries" (map-name-in "en"))
    (error "wrong default map name"))
  (unless (eq? #f (map-name-in "bad tag"))
    (error "bad map language should be #f"))
  (unless (string=? "Fryslân" (province-endonym "friesland"))
    (error "wrong Frisian endonym"))
  (unless (string=? "Fryslân" (province-name-in "friesland" "FY"))
    (error "wrong province name in Frisian"))
  (unless (string=? "Friesland" (province-exonym "friesland" "nl"))
    (error "wrong exonym for Friesland"))
  (unless (eq? #f (province-exonym "friesland" "fy"))
    (error "Frisian should not be an exonym of Friesland"))
  (unless (string=? "North Holland" (province-name-in "noord_holland" "en"))
    (error "wrong English name for Noord-Holland"))
  (unless (string=? "Noord-Holland" (province-name-in "noord_holland" "nl"))
    (error "wrong Dutch name for Noord-Holland"))
  (unless (string=? "Région de Bruxelles-Capitale"
                    (province-name-in "brussels" "fr"))
    (error "wrong French name for Brussels"))
  (unless (string=? "Brussels Hoofdstedelijk Gewest"
                    (province-endonym "brussels"))
    (error "wrong first endonym for Brussels"))
  (unless (eq? #f (province-exonym "brussels" "fr"))
    (error "French should not be an exonym of Brussels"))
  (unless (string=? "Region Brüssel-Hauptstadt"
                    (province-exonym "brussels" "de"))
    (error "wrong German exonym for Brussels"))
  (unless (equal? '("fy" "nl" "de") (province-languages "friesland"))
    (error "wrong language list for Friesland"))
  (unless (eq? #f (province-languages "missing"))
    (error "missing province languages should be #f"))
  (unless (eq? #f (set-realm-language! "frisia" "bad tag"))
    (error "accepted a bad realm language"))
  (unless (= 2024 (map-year))
    (error "wrong map year"))
  (let ((data (province-data "limburg")))
    (unless (eq? 'netherlands (cdr (assq 'country data)))
      (error "wrong modern country for limburg"))
    (unless (eq? 'dutch (cdr (assq 'culture data)))
      (error "wrong modern culture for limburg"))
    (unless (= 1128000 (cdr (assq 'inhabitants data)))
      (error "wrong modern inhabitants for limburg"))
    (unless (string=? "NL42"
                      (cdr (assq 'nuts2021
                                 (cdr (assq 'properties data)))))
      (error "wrong nuts property for limburg"))
    (let* ((divisions (cdr (assq 'divisions data)))
           (capital (car divisions)))
      (unless (eq? 'municipality (cdr (assq 'kind capital)))
        (error "wrong division kind for limburg"))
      (unless (eq? 'gemeente (cdr (assq 'local-kind capital)))
        (error "wrong division local kind for limburg"))
      (unless (string=? "Maastricht" (cdr (assq 'name capital)))
        (error "wrong division name for limburg"))
      (unless (= 121000 (cdr (assq 'inhabitants capital)))
        (error "wrong division inhabitants for limburg"))
      (unless (eq? 'provincial-capital (cdr (assq 'role capital)))
        (error "wrong division role for limburg"))))
  (let ((roman (province-data-at "limburg" 100)))
    (unless (eq? 'rome (cdr (assq 'country roman)))
      (error "wrong Roman country for limburg"))
    (unless (eq? 'latin (cdr (assq 'culture roman)))
      (error "wrong Roman culture for limburg"))
    (unless (eq? 'roman-pagan (cdr (assq 'religion roman)))
      (error "wrong Roman religion for limburg")))
  (let ((medieval (province-data-at "groningen" 1200)))
    (unless (eq? 'frisia (cdr (assq 'country medieval)))
      (error "wrong medieval country for groningen")))
  (unless (eq? #f (province-data "missing"))
    (error "missing province data should be #f"))
  (unless (eq? #f (province-data-at "limburg" "not-a-year"))
    (error "bad year should answer #f"))
  (unless (eq? #f (province-data-at "missing" 100))
    (error "missing province data-at should be #f"))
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
    check_eq(
        campaign.realm_language("frisia"),
        Some("fy"),
        "frisia language",
    )?;
    check_eq(
        campaign.realm_language("holland"),
        Some("nl"),
        "holland language",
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
    check_eq(
        campaign.owner_key(antwerpen_id),
        None,
        "antwerpen stays unowned after Dutch ticks",
    )?;
    check_eq(
        campaign.owner_key(brussels_id),
        None,
        "brussels stays unowned after Dutch ticks",
    )?;

    // Tick 3 crosses into Belgium: Holland reaches Antwerpen through Zeeland
    // and Brabant reaches Belgian Limburg through Noord-Brabant and Limburg.
    let mut expanded = campaign.clone();
    engine
        .run_tick(&mut expanded, 3)
        .map_err(|error| format!("tick 3 failed: {error}"))?;
    check_eq(
        expanded.owner_key(antwerpen_id),
        Some("holland"),
        "holland claims Antwerpen on tick 3",
    )?;
    check_eq(
        expanded.owner_key(limburg_be_id),
        Some("brabant"),
        "brabant claims Belgian Limburg on tick 3",
    )?;
    check_eq(expanded.owned_count(), 14, "owned provinces after tick 3")?;
    check_eq(
        expanded.owner_key(brussels_id),
        None,
        "brussels still unowned after tick 3",
    )?;

    // Tick 4 continues through Flanders: Holland claims Oost-Vlaanderen and
    // Brabant claims Vlaams-Brabant.
    engine
        .run_tick(&mut expanded, 4)
        .map_err(|error| format!("tick 4 failed: {error}"))?;
    check_eq(
        expanded.owner_key(oost_vlaanderen_id),
        Some("holland"),
        "holland claims Oost-Vlaanderen on tick 4",
    )?;
    check_eq(
        expanded.owner_key(vlaams_brabant_id),
        Some("brabant"),
        "brabant claims Vlaams-Brabant on tick 4",
    )?;
    check_eq(expanded.owned_count(), 16, "owned provinces after tick 4")?;

    // The campaign clock, deterministic state hash and save round-trip.
    let hash_before_tick = campaign.state_hash();
    campaign.set_tick(2);
    check_eq(campaign.tick(), 2, "campaign tick")?;
    check(
        campaign.state_hash() != hash_before_tick,
        "state hash must cover the campaign clock",
    )?;

    let save = save_text(&campaign);
    check(
        save.starts_with(
            "kortr-save 2\nmap \"The Low Countries\"\nsize 1440 1140\nprovinces 26\ntick 2\n",
        ),
        "unexpected save header",
    )?;
    check(
        save.contains("realm-language frisia fy\n"),
        "save should record realm languages",
    )?;
    let mut resumed = Campaign::new(campaign.map().clone());
    load_save(&mut resumed, &save).map_err(|error| format!("save did not load: {error}"))?;
    check_eq(
        resumed.state_hash(),
        campaign.state_hash(),
        "save round-trip state hash",
    )?;
    check_eq(resumed.tick(), 2, "resumed tick")?;
    check_eq(resumed.realm_count(), 3, "resumed realm count")?;
    check_eq(resumed.owned_count(), 12, "resumed owned count")?;
    check_eq(
        resumed.owner_key(zeeland_id),
        Some("holland"),
        "resumed zeeland owner",
    )?;
    check_eq(
        resumed.realm_by_key("frisia").and_then(|realm| realm.color),
        Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "resumed realm colour",
    )?;
    check_eq(
        resumed.realm_language("frisia"),
        Some("fy"),
        "resumed realm language",
    )?;

    // Resuming evaluates the rules module without calling setup: this setup
    // would raise if it ran, while tick 3 reassigns Limburg.
    let resume_rules =
        std::env::temp_dir().join(format!("kortr-resume-rules-{}.scm", std::process::id()));
    std::fs::write(
        &resume_rules,
        r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup tick))
(define (setup)
  (error "setup must not run when resuming a save"))
(define (tick n)
  (if (= n 3)
      (set-province-owner! "limburg" "frisia")
      (error "expected tick 3")))
"#,
    )
    .map_err(|error| format!("could not write resume rules test file: {error}"))?;
    engine
        .load_rules(&mut resumed, &resume_rules)
        .map_err(|error| format!("load_rules failed: {error}"))?;
    let _ = std::fs::remove_file(&resume_rules);
    check_eq(
        resumed.owned_count(),
        12,
        "owned after load_rules without setup",
    )?;
    check_eq(
        resumed.owner_key(limburg_id),
        Some("brabant"),
        "limburg owner before the resumed tick",
    )?;
    engine
        .run_tick(&mut resumed, 3)
        .map_err(|error| format!("resumed tick failed: {error}"))?;
    check_eq(
        resumed.owner_key(limburg_id),
        Some("frisia"),
        "limburg owner after the resumed tick",
    )?;

    // Render at 480x270: the 1440x1140 map is letterboxed left and right at
    // scale 270/1140.
    let frame = render_software(&campaign, 480, 270, MapMode::Political)
        .map_err(|error| error.to_string())?;
    check_eq(
        frame.province_at(291, 18),
        Some(groningen_id),
        "picking groningen",
    )?;
    check_eq(
        frame.pixel(291, 18),
        Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "groningen colour",
    )?;
    check_eq(
        frame.province_at(223, 36),
        Some(noord_holland_id),
        "picking Texel as part of Noord-Holland",
    )?;
    check_eq(
        frame.pixel(223, 36),
        Some(Rgb::new(0xcb, 0x59, 0x46)),
        "Texel colour",
    )?;
    check_eq(
        frame.province_at(0, 0),
        None,
        "left letterbox is background",
    )?;
    check_eq(
        frame.province_at(70, 1),
        Some(north_sea_id),
        "picking the north sea corner",
    )?;
    check_eq(
        frame.province_at(205, 154),
        Some(antwerpen_id),
        "picking Antwerpen south of the Netherlands",
    )?;
    check_eq(
        frame.province_at(206, 172),
        Some(brussels_id),
        "picking Brussels inside Flemish Brabant",
    )?;

    // The same render in data modes keeps the geography and picking and
    // colours from map data instead of owners.  In the demo's default 2024
    // data Groningen and Drenthe are Dutch, Friesland is Frisian, and
    // Groningen and Friesland are both secular and part of the Netherlands.
    let interior = |id: ProvinceId| -> Result<(u32, u32), String> {
        (0..frame.height)
            .flat_map(|y| (0..frame.width).map(move |x| (x, y)))
            .find(|&(x, y)| {
                x > 0
                    && y > 0
                    && x + 1 < frame.width
                    && y + 1 < frame.height
                    && frame.province_at(x, y) == Some(id)
                    && frame.province_at(x - 1, y) == Some(id)
                    && frame.province_at(x + 1, y) == Some(id)
                    && frame.province_at(x, y - 1) == Some(id)
                    && frame.province_at(x, y + 1) == Some(id)
            })
            .ok_or_else(|| format!("province {id} has no interior pixel in the 480x270 frame"))
    };
    let groningen_at = (291, 18);
    let friesland_at = interior(province(campaign.map(), "friesland")?)?;
    let drenthe_at = interior(province(campaign.map(), "drenthe")?)?;
    let antwerpen_at = interior(antwerpen_id)?;

    let culture_frame = render_software(&campaign, 480, 270, MapMode::Culture)
        .map_err(|error| error.to_string())?;
    check_eq(
        culture_frame.province_at(291, 18),
        Some(groningen_id),
        "picking Groningen in culture mode",
    )?;
    check_eq(
        culture_frame.province_at(206, 172),
        Some(brussels_id),
        "picking Brussels in culture mode",
    )?;
    let groningen_culture = culture_frame.pixel(groningen_at.0, groningen_at.1);
    check_eq(
        groningen_culture,
        culture_frame.pixel(drenthe_at.0, drenthe_at.1),
        "Groningen and Drenthe share the Dutch culture colour",
    )?;
    check(
        groningen_culture != culture_frame.pixel(friesland_at.0, friesland_at.1),
        "Frisian Friesland has its own culture colour",
    )?;
    check(
        groningen_culture != Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "culture mode must not use the Frisia realm colour",
    )?;

    let religion_frame = render_software(&campaign, 480, 270, MapMode::Religion)
        .map_err(|error| error.to_string())?;
    check_eq(
        religion_frame.province_at(291, 18),
        Some(groningen_id),
        "picking Groningen in religion mode",
    )?;
    let groningen_religion = religion_frame.pixel(groningen_at.0, groningen_at.1);
    check_eq(
        groningen_religion,
        religion_frame.pixel(friesland_at.0, friesland_at.1),
        "Groningen and Friesland share the secular religion colour",
    )?;
    check(
        groningen_religion != Some(Rgb::new(0x3f, 0x7f, 0xd1)),
        "religion mode must not use the Frisia realm colour",
    )?;

    let country_frame = render_software(&campaign, 480, 270, MapMode::Country)
        .map_err(|error| error.to_string())?;
    let groningen_country = country_frame.pixel(groningen_at.0, groningen_at.1);
    check_eq(
        groningen_country,
        country_frame.pixel(friesland_at.0, friesland_at.1),
        "Groningen and Friesland share the Netherlands country colour",
    )?;
    check(
        groningen_country != country_frame.pixel(antwerpen_at.0, antwerpen_at.1),
        "Belgian Antwerpen has its own country colour",
    )?;

    let terrain_frame = render_software(&campaign, 480, 270, MapMode::Terrain)
        .map_err(|error| error.to_string())?;
    check_eq(
        terrain_frame.province_at(70, 1),
        Some(north_sea_id),
        "picking the North Sea in terrain mode",
    )?;
    check(
        terrain_frame.pixel(291, 18) != terrain_frame.pixel(70, 1),
        "terrain mode must colour land differently from sea",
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
