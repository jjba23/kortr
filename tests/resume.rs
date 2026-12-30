// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! End-to-end resume from a save file.
//!
//! A scenario run with `load` set must evaluate the rules without calling
//! `setup`, restore owners/realms/colours, pending events and the saved tick
//! from the file, dispatch the event scheduled for the resumed tick before
//! the tick hook, keep later events pending, continue tick numbering from
//! that clock, and write the advanced state back to a new save.  A custom
//! main gives libguile the main thread it needs in its own process.

use std::fmt::Debug;
use std::path::Path;
use std::process::ExitCode;

use kortr::campaign::Campaign;
use kortr::render::plan::RendererRequest;
use kortr::save::{load_save_file, save_to_file};
use kortr::{MapMode, Rgb, RunOptions, Scenario};

fn main() -> ExitCode {
    match run() {
        Ok(()) => {
            println!("resume integration: ok");
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("resume integration failed: {message}");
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

const MAP: &str = r#"
'(map
  (name "Tiny Coast")
  (language en)
  (size 100 50)
  (names
    (en "Tiny Coast")
    (nl "Kleine Kust")
    (fy "Lytse Kust"))
  (province west
    (name "West")
    (kind land)
    (names (nl "Westen"))
    (polygon 0 0 50 0 50 50 0 50))
  (province east
    (name "East")
    (kind land)
    (names (nl "Oosten"))
    (polygon 50 0 100 0 100 50 50 50)))
"#;

const RULES: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup tick event))
(define (setup)
  (error "setup must not run when resuming a save"))
(define (event name payload)
  (unless (string=? name "coronation")
    (error "unexpected event" name))
  (unless (string=? payload "crowned by rome")
    (error "wrong coronation payload" payload))
  (unless (set-province-owner! "east" "red")
    (error "could not assign east in the coronation event")))
(define (tick n)
  (unless (= n 6)
    (error "expected tick 6"))
  (unless (string=? "Westen" (province-name-in "west" "nl"))
    (error "localized province name missing when resuming"))
  (unless (equal? "red" (province-owner "east"))
    (error "the coronation event did not run before tick 6"))
  (unless (equal? '((7 . "later")) (scheduled-events))
    (error "pending later event missing at tick 6" (scheduled-events))))
"#;

fn write_scenario(directory: &Path) -> Result<(), String> {
    std::fs::create_dir_all(directory)
        .map_err(|error| format!("could not create {}: {error}", directory.display()))?;
    std::fs::write(directory.join("map.scm"), MAP)
        .map_err(|error| format!("could not write map: {error}"))?;
    std::fs::write(directory.join("rules.scm"), RULES)
        .map_err(|error| format!("could not write rules: {error}"))?;
    Ok(())
}

fn run() -> Result<(), String> {
    let root = std::env::temp_dir().join(format!("kortr-resume-test-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    let result = run_checks(&root);
    let _ = std::fs::remove_dir_all(&root);
    result
}

fn run_checks(root: &Path) -> Result<(), String> {
    let directory = root.join("demo");
    write_scenario(&directory)?;
    let scenario = Scenario::open(&directory).map_err(|error| error.to_string())?;

    // Build the starting save at tick 5: red owns west and has a colour.
    let mut saved_campaign = Campaign::new(scenario.map().clone());
    saved_campaign
        .set_realm_color("red", Rgb::new(0x11, 0x22, 0x33))
        .map_err(|error| error.to_string())?;
    saved_campaign
        .set_realm_language("red", "NL_nl")
        .map_err(|error| error.to_string())?;
    let west = saved_campaign
        .map()
        .id_of("west")
        .ok_or_else(|| "map has no west province".to_owned())?;
    let east = saved_campaign
        .map()
        .id_of("east")
        .ok_or_else(|| "map has no east province".to_owned())?;
    saved_campaign
        .set_owner(west, "red")
        .map_err(|error| error.to_string())?;
    saved_campaign.set_tick(5);
    // The coronation event comes due on the resumed tick; a later event must
    // stay pending across the run and the save.
    saved_campaign
        .schedule_event_with_payload(6, "coronation", Some("crowned by rome"))
        .map_err(|error| error.to_string())?;
    saved_campaign
        .schedule_event_with_payload(7, "later", Some("north"))
        .map_err(|error| error.to_string())?;

    let input_save = root.join("in.save");
    save_to_file(&saved_campaign, &input_save).map_err(|error| error.to_string())?;
    let input_text = std::fs::read_to_string(&input_save)
        .map_err(|error| format!("could not read the input save: {error}"))?;
    check(
        input_text.contains("event 6 coronation \"crowned by rome\"\nevent 7 later \"north\"\n"),
        "input save should record pending event payloads in firing order",
    )?;

    let mut expected = saved_campaign.clone();
    expected
        .set_owner(east, "red")
        .map_err(|error| error.to_string())?;
    expected.set_tick(6);
    let due = expected.take_due_events(6);
    check_eq(due, vec!["coronation".to_owned()], "expected due events")?;

    let output_save = root.join("out.save");
    let options = RunOptions {
        ticks: 1,
        renderer: RendererRequest::Auto,
        output: None,
        load: Some(input_save),
        save: Some(output_save.clone()),
        log: None,
        replay: None,
        languages: vec!["fy".to_owned()],
        viewer_realm: Some("red".to_owned()),
        map_mode: MapMode::Political,
    };
    let report = scenario.run(&options).map_err(|error| error.to_string())?;

    check_eq(report.provinces, 2, "province count")?;
    check_eq(report.realms, 1, "realm count")?;
    check_eq(report.owned, 2, "owned provinces after resumed tick")?;
    check_eq(report.ticks, 1, "ticks run in this invocation")?;
    check_eq(report.events_fired, 1, "events fired while resuming")?;
    check_eq(report.map_mode, MapMode::Political, "map mode")?;
    check_eq(report.campaign_tick, 6, "campaign tick after resuming")?;
    check_eq(report.saved, Some(output_save.clone()), "saved path")?;
    check_eq(
        report.scenario.as_str(),
        "Kleine Kust",
        "map name for the realm viewer's language",
    )?;
    check_eq(
        report
            .viewer
            .languages()
            .iter()
            .map(String::as_str)
            .collect::<Vec<_>>(),
        vec!["nl-nl", "fy"],
        "viewer languages: realm language first, then explicit preferences",
    )?;
    check_eq(
        report.state_hash,
        expected.state_hash(),
        "state hash after resumed tick",
    )?;

    let mut reloaded = Campaign::new(scenario.map().clone());
    load_save_file(&mut reloaded, &output_save)
        .map_err(|error| format!("written save did not load: {error}"))?;
    check_eq(reloaded.tick(), 6, "tick in the written save")?;
    check_eq(
        reloaded.state_hash(),
        report.state_hash,
        "written save matches the report hash",
    )?;
    check_eq(reloaded.owner_key(west), Some("red"), "west owner")?;
    check_eq(reloaded.owner_key(east), Some("red"), "east owner")?;
    check_eq(
        reloaded.realm_by_key("red").and_then(|realm| realm.color),
        Some(Rgb::new(0x11, 0x22, 0x33)),
        "realm colour preserved",
    )?;
    check_eq(
        reloaded.realm_language("red"),
        Some("nl-nl"),
        "realm language preserved",
    )?;
    let saved_text = std::fs::read_to_string(&output_save)
        .map_err(|error| format!("could not read the written save: {error}"))?;
    check(
        saved_text.contains("realm-language red nl-nl\n"),
        "written save should record the realm language",
    )?;
    check(
        saved_text.contains("event 7 later \"north\"\n") && !saved_text.contains("coronation"),
        "written save should keep only the pending later event with its payload",
    )?;
    check_eq(
        reloaded.events().len(),
        1,
        "pending event count in the written save",
    )?;
    check_eq(
        reloaded.events()[0].payload.as_deref(),
        Some("north"),
        "pending event payload in the written save",
    )?;
    check(
        report.frame.is_none() && report.render_time.is_none(),
        "no frame is rendered without --out",
    )?;

    Ok(())
}
