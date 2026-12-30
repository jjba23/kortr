// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! End-to-end command log and replay check.
//!
//! A scenario run with `log` set records every state change.  Replaying that
//! log with `replay` rebuilds the same state hash, save file and image without
//! loading the rules or starting Guile: the replay scenario's rules file would
//! raise if it ran.  A resumed run's log replays from a fresh map to the same
//! state too.  A custom main keeps libguile on the main thread in its own
//! process.

use std::fmt::Debug;
use std::path::Path;
use std::process::ExitCode;

use kortr::campaign::Campaign;
use kortr::log::{ReplaySummary, apply_log, apply_log_file};
use kortr::render::plan::RendererRequest;
use kortr::save::save_to_file;
use kortr::{MapMode, OutputOptions, Rgb, RunError, RunOptions, Scenario};

fn main() -> ExitCode {
    match run() {
        Ok(()) => {
            println!("replay integration: ok");
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("replay integration failed: {message}");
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
  (name "Event Coast")
  (size 150 50)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 50 0 50 50 0 50))
  (province b
    (name "B")
    (kind land)
    (polygon 50 0 100 0 100 50 50 50))
  (province c
    (name "C")
    (kind land)
    (polygon 100 0 150 0 150 50 100 50)))
"#;

const RULES: &str = r##"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup tick event))
(define (setup)
  (set-realm-color! "red" "#cb5946")
  (set-realm-language! "red" "NL_nl")
  (schedule-event! 1 "plague")
  (schedule-event! 2 "harvest" "south field")
  (schedule-event! 2 "cancel-me"))
(define (event name . payload)
  (cond
    ((string=? name "plague")
     (unless (null? payload)
       (error "plague should have no payload" payload))
     (set-province-owner! "a" "red")
     (schedule-event! 3 "consequence" "after plague"))
    ((string=? name "harvest")
     (unless (equal? payload '("south field"))
       (error "harvest payload missing" payload))
     (set-province-owner! "b" "red"))
    ((string=? name "consequence")
     (unless (equal? payload '("after plague"))
       (error "consequence payload missing" payload))
     (set-province-owner! "c" "red"))
    (else
     (error "unexpected event" name))))
(define (tick n)
  (when (= n 1)
    (cancel-event! "cancel-me")
    (set-province-owner! "c" "blue")))
"##;

const RULES_RESUME: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup tick event))
(define (setup)
  (error "setup must not run when resuming"))
(define (event name)
  (cond
    ((string=? name "harvest")
     (set-province-owner! "b" "red"))
    ((string=? name "later")
     (error "later must not fire yet"))
    (else
     (error "unexpected event" name))))
(define (tick n)
  (when (= n 5)
    (set-province-owner! "c" "blue")))
"#;

/// Rules that fail if a replay ever loads them.
const RULES_POISON: &str = "(error \"rules must not run on replay\")\n";

const OTHER_MAP: &str = r#"
'(map
  (name "Other Coast")
  (size 150 50)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 50 0 50 50 0 50))
  (province b
    (name "B")
    (kind land)
    (polygon 50 0 100 0 100 50 50 50))
  (province c
    (name "C")
    (kind land)
    (polygon 100 0 150 0 150 50 100 50)))
"#;

fn write_scenario(directory: &Path, map: &str, rules: &str) -> Result<(), String> {
    std::fs::create_dir_all(directory)
        .map_err(|error| format!("could not create {}: {error}", directory.display()))?;
    std::fs::write(directory.join("map.scm"), map)
        .map_err(|error| format!("could not write map: {error}"))?;
    std::fs::write(directory.join("rules.scm"), rules)
        .map_err(|error| format!("could not write rules: {error}"))?;
    Ok(())
}

fn base_options() -> RunOptions {
    RunOptions {
        ticks: 0,
        renderer: RendererRequest::Auto,
        output: None,
        load: None,
        save: None,
        log: None,
        replay: None,
        languages: Vec::new(),
        viewer_realm: None,
        map_mode: MapMode::Political,
    }
}

fn read(path: &Path) -> Result<Vec<u8>, String> {
    std::fs::read(path).map_err(|error| format!("could not read {}: {error}", path.display()))
}

fn read_text(path: &Path) -> Result<String, String> {
    std::fs::read_to_string(path)
        .map_err(|error| format!("could not read {}: {error}", path.display()))
}

fn run() -> Result<(), String> {
    let root = std::env::temp_dir().join(format!("kortr-replay-test-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    let result = run_checks(&root);
    let _ = std::fs::remove_dir_all(&root);
    result
}

fn run_checks(root: &Path) -> Result<(), String> {
    // 1. A normal run records a readable log that replays to the same state,
    // save and image.
    let directory = root.join("demo");
    std::fs::create_dir_all(&directory)
        .map_err(|error| format!("could not create {}: {error}", directory.display()))?;
    write_scenario(&directory, MAP, RULES)?;
    let scenario = Scenario::open(&directory).map_err(|error| error.to_string())?;
    let log_path = root.join("run.log");
    let save_path = root.join("run.save");
    let bmp_path = root.join("run.bmp");

    let mut options = base_options();
    options.ticks = 3;
    options.log = Some(log_path.clone());
    options.save = Some(save_path.clone());
    options.output = Some(OutputOptions {
        width: 150,
        height: 50,
        path: bmp_path.clone(),
    });
    options.languages = vec!["fy".to_owned()];
    options.viewer_realm = Some("red".to_owned());
    options.map_mode = MapMode::Culture;
    let report = scenario
        .run(&options)
        .map_err(|error| format!("logged scenario run failed: {error}"))?;

    check_eq(report.ticks, 3, "ticks run")?;
    check_eq(report.campaign_tick, 3, "campaign tick")?;
    check_eq(report.events_fired, 3, "events fired")?;
    check_eq(report.owned, 3, "owned provinces")?;
    check_eq(report.realms, 2, "realm count")?;
    check_eq(report.logged, Some(log_path.clone()), "logged path")?;
    check_eq(report.replayed, None, "replayed path of a normal run")?;
    check_eq(report.saved, Some(save_path.clone()), "saved path")?;

    // The final state: a, b and c belong to red; blue still exists as a realm
    // without provinces; red has its colour and language; no events remain.
    let mut expected = Campaign::new(scenario.map().clone());
    let a = expected.map().id_of("a").unwrap();
    let b = expected.map().id_of("b").unwrap();
    let c = expected.map().id_of("c").unwrap();
    expected
        .set_realm_color("red", Rgb::new(0xcb, 0x59, 0x46))
        .map_err(|error| error.to_string())?;
    expected
        .set_realm_language("red", "NL_nl")
        .map_err(|error| error.to_string())?;
    expected
        .set_owner(a, "red")
        .map_err(|error| error.to_string())?;
    expected
        .set_owner(b, "red")
        .map_err(|error| error.to_string())?;
    expected
        .set_owner(c, "blue")
        .map_err(|error| error.to_string())?;
    expected
        .set_owner(c, "red")
        .map_err(|error| error.to_string())?;
    expected.set_tick(3);
    check_eq(
        report.state_hash,
        expected.state_hash(),
        "state hash of the run",
    )?;

    let log_text = read_text(&log_path)?;
    let expected_log = "kortr-log 1\n\
                        map \"Event Coast\"\n\
                        size 150 50\n\
                        provinces 3\n\
                        realm-color red \"#cb5946\"\n\
                        realm-language red nl-nl\n\
                        event 1 plague\n\
                        event 2 harvest \"south field\"\n\
                        event 2 cancel-me\n\
                        tick 1\n\
                        owner a red\n\
                        event 3 consequence \"after plague\"\n\
                        event-fired 1 plague\n\
                        cancel-event cancel-me\n\
                        owner c blue\n\
                        tick 2\n\
                        owner b red\n\
                        event-fired 2 harvest\n\
                        tick 3\n\
                        owner c red\n\
                        event-fired 3 consequence\n";
    check_eq(log_text.as_str(), expected_log, "written command log")?;
    check_eq(
        report
            .viewer
            .languages()
            .iter()
            .map(String::as_str)
            .collect::<Vec<_>>(),
        vec!["nl-nl", "fy"],
        "viewer languages of the run",
    )?;

    // Replaying the log needs neither the rules nor Guile: the replay
    // scenario's rules file would raise if it were evaluated.
    let poison = root.join("poison");
    write_scenario(&poison, MAP, RULES_POISON)?;
    let replay_scenario = Scenario::open(&poison).map_err(|error| error.to_string())?;
    let replay_log = root.join("replayed.log");
    let replay_save = root.join("replayed.save");
    let replay_bmp = root.join("replayed.bmp");
    let mut replay_options = base_options();
    replay_options.ticks = 7;
    replay_options.load = Some(root.join("missing.save"));
    replay_options.log = Some(replay_log.clone());
    replay_options.replay = Some(log_path.clone());
    replay_options.save = Some(replay_save.clone());
    replay_options.output = Some(OutputOptions {
        width: 150,
        height: 50,
        path: replay_bmp.clone(),
    });
    replay_options.languages = vec!["fy".to_owned()];
    replay_options.viewer_realm = Some("red".to_owned());
    replay_options.map_mode = MapMode::Culture;
    let replayed = replay_scenario
        .run(&replay_options)
        .map_err(|error| format!("replay run failed: {error}"))?;

    check_eq(replayed.ticks, 0, "ticks run by a replay")?;
    check_eq(replayed.campaign_tick, 3, "campaign tick after replay")?;
    check_eq(replayed.events_fired, 3, "events fired by the replay")?;
    check_eq(replayed.owned, 3, "owned provinces after replay")?;
    check_eq(replayed.realms, 2, "realms after replay")?;
    check_eq(replayed.replayed, Some(log_path.clone()), "replayed path")?;
    check_eq(replayed.logged, None, "ignored log path on replay")?;
    check_eq(
        replayed.saved,
        Some(replay_save.clone()),
        "save path of replay",
    )?;
    check(
        !replay_log.exists(),
        "a replay must not write the ignored log file",
    )?;
    check_eq(
        replayed.state_hash,
        report.state_hash,
        "state hash after replay",
    )?;
    check_eq(
        replayed.scenario,
        report.scenario,
        "scenario name after replay",
    )?;
    check_eq(
        replayed.viewer.languages(),
        report.viewer.languages(),
        "viewer after replay",
    )?;
    check_eq(
        replayed.map_mode,
        report.map_mode,
        "map mode reported by the replay",
    )?;
    check_eq(
        read(&replay_save)?,
        read(&save_path)?,
        "save bytes after replay",
    )?;
    check_eq(
        read(&replay_bmp)?,
        read(&bmp_path)?,
        "BMP bytes after replay",
    )?;

    // The library functions replay the same log directly.
    let mut fresh = Campaign::new(scenario.map().clone());
    let summary = apply_log_file(&mut fresh, &log_path)
        .map_err(|error| format!("apply_log_file failed: {error}"))?;
    check_eq(
        summary,
        ReplaySummary {
            commands: 17,
            events_fired: 3,
        },
        "replay summary",
    )?;
    check_eq(
        fresh.state_hash(),
        report.state_hash,
        "state hash from apply_log_file",
    )?;
    let mut fresh_from_text = Campaign::new(scenario.map().clone());
    let summary = apply_log(&mut fresh_from_text, &log_text)
        .map_err(|error| format!("apply_log failed: {error}"))?;
    check_eq(
        summary,
        ReplaySummary {
            commands: 17,
            events_fired: 3,
        },
        "summary of apply_log",
    )?;
    check_eq(
        fresh_from_text.state_hash(),
        report.state_hash,
        "state hash from apply_log",
    )?;

    // 2. A resumed run logs the loaded state and replays from a fresh map to
    // the same state, including the pending later event.
    let start_save = root.join("start.save");
    let mut start = Campaign::new(scenario.map().clone());
    start
        .set_realm_color("red", Rgb::new(0x11, 0x22, 0x33))
        .map_err(|error| error.to_string())?;
    start
        .set_realm_language("red", "NL_nl")
        .map_err(|error| error.to_string())?;
    start
        .set_owner(a, "red")
        .map_err(|error| error.to_string())?;
    start.set_tick(4);
    start
        .schedule_event(5, "harvest")
        .map_err(|error| error.to_string())?;
    start
        .schedule_event_with_payload(7, "later", Some("from the north"))
        .map_err(|error| error.to_string())?;
    save_to_file(&start, &start_save).map_err(|error| error.to_string())?;

    let resume_dir = root.join("resume");
    write_scenario(&resume_dir, MAP, RULES_RESUME)?;
    let resume_scenario = Scenario::open(&resume_dir).map_err(|error| error.to_string())?;
    let resume_log = root.join("resume.log");
    let resume_save = root.join("resume.save");
    let mut resume_options = base_options();
    resume_options.ticks = 2;
    resume_options.load = Some(start_save);
    resume_options.log = Some(resume_log.clone());
    resume_options.save = Some(resume_save.clone());
    let resumed = resume_scenario
        .run(&resume_options)
        .map_err(|error| format!("resumed run failed: {error}"))?;

    let mut expected_resume = start.clone();
    expected_resume
        .set_owner(b, "red")
        .map_err(|error| error.to_string())?;
    expected_resume
        .set_owner(c, "blue")
        .map_err(|error| error.to_string())?;
    expected_resume.set_tick(6);
    check(
        expected_resume.remove_event(5, "harvest"),
        "the expected campaign should hold the harvest event",
    )?;
    check_eq(resumed.ticks, 2, "ticks run while resuming")?;
    check_eq(resumed.events_fired, 1, "events fired while resuming")?;
    check_eq(resumed.campaign_tick, 6, "campaign tick after resuming")?;
    check_eq(resumed.logged, Some(resume_log.clone()), "resume log path")?;
    check_eq(
        resumed.state_hash,
        expected_resume.state_hash(),
        "state hash after resuming",
    )?;

    let resume_text = read_text(&resume_log)?;
    let expected_resume_log = "kortr-log 1\n\
                               map \"Event Coast\"\n\
                               size 150 50\n\
                               provinces 3\n\
                               realm-color red \"#112233\"\n\
                               realm-language red nl-nl\n\
                               owner a red\n\
                               tick 4\n\
                               event 5 harvest\n\
                               event 7 later \"from the north\"\n\
                               tick 5\n\
                               owner b red\n\
                               event-fired 5 harvest\n\
                               owner c blue\n\
                               tick 6\n";
    check_eq(
        resume_text.as_str(),
        expected_resume_log,
        "resume command log",
    )?;

    let mut resumed_fresh = Campaign::new(scenario.map().clone());
    let summary = apply_log(&mut resumed_fresh, &resume_text)
        .map_err(|error| format!("resume log did not replay: {error}"))?;
    check_eq(
        summary,
        ReplaySummary {
            commands: 11,
            events_fired: 1,
        },
        "resume replay summary",
    )?;
    check_eq(
        resumed_fresh.state_hash(),
        resumed.state_hash,
        "state hash from the resumed log",
    )?;
    let pending: Vec<(u32, &str, Option<&str>)> = resumed_fresh
        .events()
        .iter()
        .map(|event| (event.tick, event.name.as_str(), event.payload.as_deref()))
        .collect();
    check_eq(
        pending,
        vec![(7, "later", Some("from the north"))],
        "pending events after replay",
    )?;

    // The resumed log also replays through Scenario::run without rules.
    let mut resume_replay_options = base_options();
    resume_replay_options.replay = Some(resume_log.clone());
    let resume_replayed = replay_scenario
        .run(&resume_replay_options)
        .map_err(|error| format!("resumed log replay failed: {error}"))?;
    check_eq(
        resume_replayed.state_hash,
        resumed.state_hash,
        "state hash of the resumed log through Scenario::run",
    )?;
    check_eq(
        resume_replayed.campaign_tick,
        6,
        "campaign tick of the resumed log replay",
    )?;
    check_eq(
        resume_replayed.events_fired,
        1,
        "events fired by the resumed log replay",
    )?;

    // 3. Replay errors are log errors with clear messages.
    let other_dir = root.join("other");
    write_scenario(&other_dir, OTHER_MAP, RULES_POISON)?;
    let other_scenario = Scenario::open(&other_dir).map_err(|error| error.to_string())?;
    let mut wrong_map_options = base_options();
    wrong_map_options.replay = Some(log_path.clone());
    let error = other_scenario
        .run(&wrong_map_options)
        .err()
        .ok_or_else(|| "a log for another map was accepted".to_owned())?;
    check(
        matches!(error, RunError::Log(_))
            && error
                .to_string()
                .contains("line 2: log is for map `Event Coast`, but this map is `Other Coast`"),
        format!("wrong-map replay error is unclear: {error}"),
    )?;

    let mut missing_options = base_options();
    missing_options.replay = Some(root.join("missing.log"));
    let error = replay_scenario
        .run(&missing_options)
        .err()
        .ok_or_else(|| "a missing log file was accepted".to_owned())?;
    check(
        matches!(error, RunError::Log(_)) && error.to_string().contains("could not read"),
        format!("missing-log replay error is unclear: {error}"),
    )?;

    // A run that fails must not leave a log file behind.
    let failed_log = root.join("failed.log");
    let mut failed_options = base_options();
    failed_options.ticks = 1;
    failed_options.log = Some(failed_log.clone());
    let error = replay_scenario
        .run(&failed_options)
        .err()
        .ok_or_else(|| "rules that raise were accepted in a normal run".to_owned())?;
    check(
        matches!(error, RunError::Script(_)),
        format!("raising rules produced the wrong error: {error}"),
    )?;
    check(
        !failed_log.exists(),
        "a failed run must not write a log file",
    )?;

    let bad_log = root.join("bad.log");
    std::fs::write(
        &bad_log,
        "kortr-log 1\nmap \"Event Coast\"\nsize 150 50\nprovinces 3\nevent-fired 1 missing\n",
    )
    .map_err(|error| format!("could not write bad log: {error}"))?;
    let mut bad_options = base_options();
    bad_options.replay = Some(bad_log);
    let error = replay_scenario
        .run(&bad_options)
        .err()
        .ok_or_else(|| "a log with a missing fired event was accepted".to_owned())?;
    check(
        matches!(error, RunError::Log(_))
            && error.to_string().contains(
                "line 5: event-fired names event `missing` for tick 1, but it is not pending",
            ),
        format!("bad-event replay error is unclear: {error}"),
    )?;

    Ok(())
}
