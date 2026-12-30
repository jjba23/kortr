// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! End-to-end scheduled events check.
//!
//! The scenario schedules events for future ticks, cancels one, rejects bad
//! schedules, and handles events with the exported `event` procedure.  Events
//! fire in tick order and scheduling order before the `tick` hook for the
//! same tick; an event handler can schedule a new event for a later tick but
//! not for the current one.  A due event without an `event` export is a clear
//! error, and reloading rules resets the event hook too.  A custom main gives
//! libguile the main thread it needs in its own process.

use std::fmt::Debug;
use std::path::Path;
use std::process::ExitCode;

use kortr::campaign::Campaign;
use kortr::render::plan::RendererRequest;
use kortr::save::{load_save, save_text};
use kortr::script::ScriptEngine;
use kortr::{MapMode, RunError, RunOptions, Scenario};

fn main() -> ExitCode {
    match run() {
        Ok(()) => {
            println!("events integration: ok");
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("events integration failed: {message}");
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

const RULES: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:use-module (srfi srfi-1)
  #:export (setup tick event))

(define log '())

(define (setup)
  ;; Scheduling order is not firing order: tick 3 is scheduled before tick 2.
  (unless (schedule-event! 3 "festival")
    (error "could not schedule festival"))
  (unless (schedule-event! 2 "plague" "north wind")
    (error "could not schedule plague"))
  (unless (schedule-event! 3 "harvest" "south field")
    (error "could not schedule harvest"))
  (unless (schedule-event! 2 "cancel-me")
    (error "could not schedule cancel-me"))
  (unless (equal? '((2 . "plague") (2 . "cancel-me") (3 . "festival") (3 . "harvest"))
                  (scheduled-events))
    (error "unexpected pending events" (scheduled-events)))
  (unless (equal? '((2 "plague" "north wind") (2 "cancel-me" #f)
                    (3 "festival" #f) (3 "harvest" "south field"))
                  (scheduled-events-detailed))
    (error "unexpected detailed pending events" (scheduled-events-detailed)))

  ;; Cancelling removes matching events and reports how many went away.
  (unless (= 1 (cancel-event! "cancel-me"))
    (error "cancel-event! did not cancel one event"))
  (unless (= 0 (cancel-event! "cancel-me"))
    (error "second cancel-event! should cancel nothing"))
  (unless (not (cancel-event! "bad name"))
    (error "cancel-event! accepted a bad name"))
  (unless (not (cancel-event! 7))
    (error "cancel-event! accepted a non-string name"))

  ;; Invalid schedules answer #f and leave the queue unchanged.
  (unless (not (schedule-event! 0 "too-early"))
    (error "scheduled an event for the current tick"))
  (unless (not (schedule-event! -1 "negative"))
    (error "scheduled an event for a negative tick"))
  (unless (not (schedule-event! 2 "bad name"))
    (error "scheduled an event with a bad name"))
  (unless (not (schedule-event! 2 7))
    (error "scheduled an event with a non-string name"))
  (unless (not (schedule-event! 2 "plague" 7))
    (error "scheduled an event with a non-string payload"))
  (unless (not (schedule-event! 2 "plague" "a" "b"))
    (error "scheduled an event with extra payload arguments"))
  (unless (not (schedule-event! 0 "plague" "payload"))
    (error "scheduled a payload event for the current tick"))
  (unless (not (schedule-event! "2" "plague"))
    (error "scheduled an event with a non-integer tick"))
  ;; Out-of-range exact integers answer #f like other bad arguments.
  (unless (not (schedule-event! 5000000000 "far"))
    (error "scheduled an event with an out-of-range tick"))
  (unless (not (schedule-event! 100000000000000000000000000000000000000000 "far"))
    (error "scheduled an event with a huge tick"))
  (unless (not (province-data-at "a" 5000000000))
    (error "province-data-at accepted an out-of-range year"))
  (unless (equal? '((2 . "plague") (3 . "festival") (3 . "harvest"))
                  (scheduled-events))
    (error "invalid schedules changed the queue" (scheduled-events)))
  (unless (equal? '((2 "plague" "north wind") (3 "festival" #f)
                    (3 "harvest" "south field"))
                  (scheduled-events-detailed))
    (error "invalid schedules changed detailed events" (scheduled-events-detailed))))

(define (event name . payload)
  (set! log (cons name log))
  (cond
    ((string=? name "plague")
     (unless (equal? payload '("north wind"))
       (error "plague payload missing" payload))
     ;; The clock is already at the event's tick, so the current tick is refused.
     (unless (not (schedule-event! 2 "same-tick"))
       (error "scheduled an event for the current tick inside a handler"))
     ;; A handler can schedule a new event for a later tick; it joins the
     ;; events already queued for that tick, after them.
     (unless (schedule-event! 3 "consequence" "after plague")
       (error "could not schedule consequence"))
     (unless (set-province-owner! "a" "red")
       (error "plague could not claim a")))
    ((string=? name "festival")
     (unless (null? payload)
       (error "festival should have no payload" payload))
     (unless (set-province-owner! "b" "red")
       (error "festival could not claim b")))
    ((string=? name "harvest")
     (unless (equal? payload '("south field"))
       (error "harvest payload missing" payload))
     (unless (set-province-owner! "c" "red")
       (error "harvest could not claim c")))
    ((string=? name "consequence")
     (unless (equal? payload '("after plague"))
       (error "consequence payload missing" payload))
     (unless (equal? "red" (province-owner "c"))
       (error "consequence ran before harvest")))
    (else
     (error "unexpected event" name))))

(define (tick n)
  (cond
    ((= n 1)
     (unless (null? log)
       (error "tick 1 saw events" log))
     (unless (not (province-owner "a"))
       (error "a was claimed before the tick 2 event")))
    ((= n 2)
     (unless (equal? '("plague") log)
       (error "tick 2 saw the wrong events" log))
     (unless (equal? "red" (province-owner "a"))
       (error "the plague event did not run before tick 2")))
    ((= n 3)
     (unless (equal? '("consequence" "harvest" "festival" "plague") log)
       (error "tick 3 saw the wrong events" log))
     (unless (and (equal? "red" (province-owner "b"))
                  (equal? "red" (province-owner "c")))
       (error "tick 3 events did not claim b and c")))
    (else
     (error "unexpected tick" n))))
"#;

const RULES_WITH_EVENT: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup event))
(define (setup)
  (unless (schedule-event! 1 "ping")
    (error "could not schedule ping")))
(define (event name)
  (unless (string=? name "ping")
    (error "unexpected event" name))
  (unless (set-province-owner! "a" "red")
    (error "ping could not claim a")))
"#;

const RULES_WITH_PAYLOAD_EVENT: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup event))
(define (setup)
  (unless (schedule-event! 1 "ping" "hello \"payload\" é")
    (error "could not schedule payload ping")))
(define (event name payload)
  (unless (string=? name "ping")
    (error "unexpected payload event" name))
  (unless (string=? payload "hello \"payload\" é")
    (error "wrong event payload" payload))
  (unless (set-province-owner! "b" "red")
    (error "ping could not claim b")))
"#;

const RULES_ONE_ARG_PAYLOAD: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup event))
(define (setup)
  (unless (schedule-event! 1 "ping" "payload")
    (error "could not schedule payload ping")))
(define (event name)
  (set-province-owner! "a" "red"))
"#;

const RULES_WITHOUT_EVENT: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup))
(define (setup)
  (unless (schedule-event! 1 "ping")
    (error "could not schedule ping")))
"#;

const RULES_QUIET: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup))
(define (setup) #t)
"#;

const RULES_FAILING_HANDLER: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup event))
(define (setup)
  (unless (schedule-event! 2 "first") (error "could not schedule first"))
  (unless (schedule-event! 2 "boom") (error "could not schedule boom"))
  (unless (schedule-event! 2 "last") (error "could not schedule last")))
(define (event name)
  (cond
    ((string=? name "first") "ok")
    ((string=? name "boom") (error "event handler exploded"))
    (else (error "an event after the failing handler must not run"))))
"#;

fn write_scenario(directory: &Path, rules: &str) -> Result<(), String> {
    std::fs::create_dir_all(directory)
        .map_err(|error| format!("could not create {}: {error}", directory.display()))?;
    std::fs::write(directory.join("map.scm"), MAP)
        .map_err(|error| format!("could not write map: {error}"))?;
    std::fs::write(directory.join("rules.scm"), rules)
        .map_err(|error| format!("could not write rules: {error}"))?;
    Ok(())
}

fn run() -> Result<(), String> {
    let root = std::env::temp_dir().join(format!("kortr-events-test-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    let result = run_checks(&root);
    let _ = std::fs::remove_dir_all(&root);
    result
}

fn run_checks(root: &Path) -> Result<(), String> {
    // 1. A full scenario run dispatches events before each tick hook.
    let directory = root.join("demo");
    write_scenario(&directory, RULES)?;
    let scenario = Scenario::open(&directory).map_err(|error| error.to_string())?;
    let save_path = root.join("events.save");
    let options = RunOptions {
        ticks: 3,
        renderer: RendererRequest::Auto,
        output: None,
        load: None,
        save: Some(save_path.clone()),
        log: None,
        replay: None,
        languages: Vec::new(),
        viewer_realm: None,
        map_mode: MapMode::Political,
    };
    let report = scenario
        .run(&options)
        .map_err(|error| format!("event scenario failed: {error}"))?;

    check_eq(report.events_fired, 4, "events fired over three ticks")?;
    check_eq(report.owned, 3, "owned provinces after the events")?;
    check_eq(report.realms, 1, "realm count")?;
    check_eq(report.ticks, 3, "ticks run")?;
    check_eq(report.campaign_tick, 3, "campaign tick")?;

    // The final state is the same one built directly: all three provinces
    // belong to red at tick 3 with an empty event queue.
    let mut expected = Campaign::new(scenario.map().clone());
    for key in ["a", "b", "c"] {
        let province = expected
            .map()
            .id_of(key)
            .ok_or_else(|| format!("map has no {key} province"))?;
        expected
            .set_owner(province, "red")
            .map_err(|error| error.to_string())?;
    }
    expected.set_tick(3);
    check_eq(
        report.state_hash,
        expected.state_hash(),
        "state hash after events",
    )?;

    // Every event fired, so the written save has a version 2 header and no
    // pending event lines.
    let saved_text = std::fs::read_to_string(&save_path)
        .map_err(|error| format!("could not read the save: {error}"))?;
    check(
        saved_text
            .starts_with("kortr-save 2\nmap \"Event Coast\"\nsize 150 50\nprovinces 3\ntick 3\n"),
        "unexpected save header after the event run",
    )?;
    check(
        !saved_text.contains("\nevent "),
        "a fired event must not stay in the save",
    )?;
    let mut reloaded = Campaign::new(scenario.map().clone());
    load_save(&mut reloaded, &saved_text).map_err(|error| format!("save did not load: {error}"))?;
    check_eq(
        reloaded.state_hash(),
        report.state_hash,
        "save hash after events",
    )?;
    check_eq(reloaded.events().len(), 0, "pending events after the run")?;

    // 2. An event hook runs for a due event exactly once.
    let engine = ScriptEngine::new().map_err(|error| error.to_string())?;
    let with_event = root.join("with-event");
    write_scenario(&with_event, RULES_WITH_EVENT)?;
    let mut campaign = Campaign::new(scenario.map().clone());
    engine
        .load_scenario(&mut campaign, &with_event.join("rules.scm"))
        .map_err(|error| format!("load with-event rules failed: {error}"))?;
    let a = campaign
        .map()
        .id_of("a")
        .ok_or_else(|| "map has no a province".to_owned())?;
    check_eq(campaign.events().len(), 1, "pending event after setup")?;
    campaign.set_tick(1);
    check_eq(
        engine
            .dispatch_events(&mut campaign, 1)
            .map_err(|error| format!("dispatch_events failed: {error}"))?,
        1,
        "dispatched events on tick 1",
    )?;
    check_eq(campaign.owner_key(a), Some("red"), "event hook claimed a")?;
    check_eq(
        engine
            .dispatch_events(&mut campaign, 1)
            .map_err(|error| format!("second dispatch_events failed: {error}"))?,
        0,
        "an event fires only once",
    )?;

    // 2b. A payload string reaches a two-argument event hook, and a pending
    // event with a payload survives a save round-trip with the same hash.
    let with_payload = root.join("with-payload");
    write_scenario(&with_payload, RULES_WITH_PAYLOAD_EVENT)?;
    let mut payload_campaign = Campaign::new(scenario.map().clone());
    engine
        .load_scenario(&mut payload_campaign, &with_payload.join("rules.scm"))
        .map_err(|error| format!("load with-payload rules failed: {error}"))?;
    check_eq(
        payload_campaign.events().len(),
        1,
        "payload event after setup",
    )?;
    check_eq(
        payload_campaign.events()[0].payload.as_deref(),
        Some("hello \"payload\" é"),
        "stored event payload",
    )?;
    let payload_save = save_text(&payload_campaign);
    check(
        payload_save.contains("event 1 ping \"hello \\\"payload\\\" é\"\n"),
        format!("payload save line missing: {payload_save}"),
    )?;
    let mut payload_reloaded = Campaign::new(scenario.map().clone());
    load_save(&mut payload_reloaded, &payload_save)
        .map_err(|error| format!("payload save did not load: {error}"))?;
    check_eq(
        payload_reloaded.state_hash(),
        payload_campaign.state_hash(),
        "payload save hash",
    )?;
    check_eq(
        payload_reloaded.events()[0].payload.as_deref(),
        Some("hello \"payload\" é"),
        "reloaded event payload",
    )?;
    payload_reloaded.set_tick(1);
    check_eq(
        engine
            .dispatch_events(&mut payload_reloaded, 1)
            .map_err(|error| format!("payload dispatch_events failed: {error}"))?,
        1,
        "dispatched payload events on tick 1",
    )?;
    let b = payload_reloaded
        .map()
        .id_of("b")
        .ok_or_else(|| "map has no b province".to_owned())?;
    check_eq(
        payload_reloaded.owner_key(b),
        Some("red"),
        "payload event hook claimed b",
    )?;

    // 2c. A payload event sent to a one-argument hook gets a clear hint and
    // stays pending.
    let one_arg = root.join("one-arg-payload");
    write_scenario(&one_arg, RULES_ONE_ARG_PAYLOAD)?;
    let mut one_arg_campaign = Campaign::new(scenario.map().clone());
    engine
        .load_scenario(&mut one_arg_campaign, &one_arg.join("rules.scm"))
        .map_err(|error| format!("load one-arg rules failed: {error}"))?;
    one_arg_campaign.set_tick(1);
    let error = engine
        .dispatch_events(&mut one_arg_campaign, 1)
        .err()
        .ok_or_else(|| "a payload event with a one-argument hook was accepted".to_owned())?;
    check(
        error
            .to_string()
            .contains("must accept two arguments or a rest argument"),
        format!("payload arity error lacks a hint: {error}"),
    )?;
    check_eq(
        one_arg_campaign.events().len(),
        1,
        "a failed payload hook leaves its event pending",
    )?;

    // 3. A due event without an `event` export is a clear error, and
    // loading new rules also drops the previous file's `event` hook.
    let without_event = root.join("without-event");
    write_scenario(&without_event, RULES_WITHOUT_EVENT)?;
    let mut reset = Campaign::new(scenario.map().clone());
    engine
        .load_scenario(&mut reset, &with_event.join("rules.scm"))
        .map_err(|error| format!("load with-event rules for reset failed: {error}"))?;
    check_eq(reset.events().len(), 1, "pending event before reload")?;
    engine
        .load_scenario(&mut reset, &without_event.join("rules.scm"))
        .map_err(|error| format!("load without-event rules failed: {error}"))?;
    // The first file's setup event is still pending (setup does not clear the
    // campaign) and the second setup scheduled another one.
    check_eq(reset.events().len(), 2, "pending events after reload")?;
    reset.set_tick(1);
    let error = engine
        .dispatch_events(&mut reset, 1)
        .err()
        .ok_or_else(|| "a due event without an event hook was accepted".to_owned())?;
    let message = error.to_string();
    check(
        message.contains("scheduled event `ping` for tick 1")
            && message.contains("does not export an `event` procedure"),
        format!("missing event hook error is unclear: {message}"),
    )?;
    check_eq(
        reset.owned_count(),
        0,
        "no stale event hook may claim a province after reload",
    )?;
    check_eq(
        reset.events().len(),
        2,
        "a missing event hook must leave the due events pending",
    )?;

    // 4. A scenario without scheduled events needs no `event` hook, and a
    // quiet save has no event lines.
    let quiet = root.join("quiet");
    write_scenario(&quiet, RULES_QUIET)?;
    let mut plain = Campaign::new(scenario.map().clone());
    engine
        .load_scenario(&mut plain, &quiet.join("rules.scm"))
        .map_err(|error| format!("load quiet rules failed: {error}"))?;
    plain.set_tick(1);
    check_eq(
        engine
            .dispatch_events(&mut plain, 1)
            .map_err(|error| format!("dispatch with no events failed: {error}"))?,
        0,
        "no events are due in the quiet scenario",
    )?;
    let text = save_text(&plain);
    check(
        !text.contains("event ") && text.starts_with("kortr-save 2\n"),
        "save text for a quiet campaign is wrong",
    )?;
    check(
        text.contains("tick 1\n"),
        "save text should record the quiet campaign clock",
    )?;

    // 5. A handler that raises stops the dispatch: events already delivered
    // stay consumed, while the failing event and the later ones stay pending.
    let failing = root.join("failing");
    write_scenario(&failing, RULES_FAILING_HANDLER)?;
    let mut partial = Campaign::new(scenario.map().clone());
    engine
        .load_scenario(&mut partial, &failing.join("rules.scm"))
        .map_err(|error| format!("load failing-handler rules failed: {error}"))?;
    partial.set_tick(2);
    let error = engine
        .dispatch_events(&mut partial, 2)
        .err()
        .ok_or_else(|| "a raising event handler was accepted".to_owned())?;
    check(
        error.to_string().contains("event handler exploded"),
        format!("failing handler error lost its reason: {error}"),
    )?;
    let pending: Vec<(u32, &str)> = partial
        .events()
        .iter()
        .map(|event| (event.tick, event.name.as_str()))
        .collect();
    check_eq(
        pending,
        vec![(2, "boom"), (2, "last")],
        "undelivered events after a failing handler",
    )?;

    // The same failure through Scenario::run is a script error that carries
    // the handler's message.
    let failing_scenario = Scenario::open(&failing).map_err(|error| error.to_string())?;
    let failing_options = RunOptions {
        ticks: 2,
        renderer: RendererRequest::Auto,
        output: None,
        load: None,
        save: None,
        log: None,
        replay: None,
        languages: Vec::new(),
        viewer_realm: None,
        map_mode: MapMode::Political,
    };
    let error = failing_scenario
        .run(&failing_options)
        .err()
        .ok_or_else(|| "a raising event handler was accepted by Scenario::run".to_owned())?;
    check(
        matches!(error, RunError::Script(_))
            && error.to_string().contains("event handler exploded"),
        format!("Scenario::run reported the failing handler wrongly: {error}"),
    )?;

    Ok(())
}
