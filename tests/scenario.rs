// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! End-to-end check of `Scenario::run_with_host` with a non-software backend.
//!
//! A stub Compatibility backend is registered on an integrated adapter.  The
//! test proves that the real scenario path selects it, passes the quality plan
//! to its factory, renders through it, writes the shared BMP output, and
//! refuses an unavailable Native request before running any Scheme rules.
//! A custom main gives libguile the main thread it needs in its own process.

use std::fmt::Debug;
use std::path::Path;
use std::process::ExitCode;
use std::sync::Mutex;
use std::sync::atomic::{AtomicBool, Ordering};

use kortr::campaign::Campaign;
use kortr::render::plan::{AdapterClass, RenderPlan, RenderTier, RendererRequest};
use kortr::render::software::render_software;
use kortr::render::{Frame, FrameError, MapMode, MapRenderer, RendererHost};
use kortr::save::load_save;
use kortr::{OutputOptions, RunError, RunOptions, Scenario};

static SEEN_PLAN: Mutex<Option<RenderPlan>> = Mutex::new(None);
static SEEN_MODE: Mutex<Option<MapMode>> = Mutex::new(None);
static RENDERED: AtomicBool = AtomicBool::new(false);

struct StubCompatibility;

impl MapRenderer for StubCompatibility {
    fn tier(&self) -> RenderTier {
        RenderTier::Compatibility
    }

    fn render(
        &self,
        campaign: &Campaign,
        width: u32,
        height: u32,
        mode: MapMode,
    ) -> Result<Frame, FrameError> {
        RENDERED.store(true, Ordering::SeqCst);
        *SEEN_MODE.lock().unwrap() = Some(mode);
        render_software(campaign, width, height, mode)
    }
}

fn make_stub(plan: RenderPlan) -> Box<dyn MapRenderer> {
    *SEEN_PLAN.lock().unwrap() = Some(plan);
    Box::new(StubCompatibility)
}

fn main() -> ExitCode {
    match run() {
        Ok(()) => {
            println!("scenario integration: ok");
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("scenario integration failed: {message}");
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
  (size 100 50)
  (province west
    (name "West")
    (kind land)
    (polygon 0 0 50 0 50 50 0 50))
  (province east
    (name "East")
    (kind land)
    (polygon 50 0 100 0 100 50 50 50)))
"#;

const RULES: &str = r##"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup tick))
(define (setup)
  (set-realm-color! "red" "#cb5946")
  (set-province-owner! "west" "red"))
(define (tick _tick)
  (set-province-owner! "east" "red"))
"##;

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
    let root = std::env::temp_dir().join(format!("kortr-scenario-test-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    let result = run_checks(&root);
    let _ = std::fs::remove_dir_all(&root);
    result
}

fn run_checks(root: &Path) -> Result<(), String> {
    let directory = root.join("demo");
    write_scenario(&directory, RULES)?;
    let bmp = root.join("out.bmp");
    let save_path = root.join("out.save");

    let scenario = Scenario::open(&directory).map_err(|error| error.to_string())?;
    let mut host = RendererHost::new(AdapterClass::Integrated);
    host.register(RenderTier::Compatibility, make_stub);

    let options = RunOptions {
        ticks: 1,
        renderer: RendererRequest::Auto,
        output: Some(OutputOptions {
            width: 96,
            height: 48,
            path: bmp.clone(),
        }),
        load: None,
        save: Some(save_path.clone()),
        log: None,
        replay: None,
        languages: Vec::new(),
        viewer_realm: None,
        map_mode: MapMode::Culture,
    };
    let report = scenario
        .run_with_host(&options, &host)
        .map_err(|error| format!("scenario run with stub host failed: {error}"))?;

    check_eq(report.scenario.as_str(), "Tiny Coast", "scenario name")?;
    check_eq(report.provinces, 2, "province count")?;
    check_eq(report.realms, 1, "realm count")?;
    check_eq(report.owned, 2, "owned provinces after one tick")?;
    check_eq(report.ticks, 1, "tick count")?;
    check_eq(
        report.events_fired,
        0,
        "events fired without scheduled events",
    )?;
    check_eq(report.campaign_tick, 1, "campaign tick after one tick")?;
    check_eq(report.map_mode, MapMode::Culture, "map mode reported")?;
    check_eq(
        report.render_plan.tier,
        RenderTier::Compatibility,
        "selected renderer tier",
    )?;
    check_eq(
        report.render_plan.quality.id_tile_budget_mb,
        16,
        "integrated compatibility tile budget",
    )?;
    let seen = SEEN_PLAN
        .lock()
        .unwrap()
        .expect("the Compatibility factory was not called");
    check_eq(seen, report.render_plan, "plan received by factory")?;
    check(
        RENDERED.load(Ordering::SeqCst),
        "the Compatibility backend did not render the campaign",
    )?;
    check_eq(
        *SEEN_MODE.lock().unwrap(),
        Some(MapMode::Culture),
        "map mode passed to the backend",
    )?;

    let frame = report
        .frame
        .as_ref()
        .ok_or_else(|| "run report had no frame".to_owned())?;
    check_eq((frame.width, frame.height), (96, 48), "frame size")?;
    let province = frame
        .province_at(24, 24)
        .ok_or_else(|| "stub frame had no province at west".to_owned())?;
    check_eq(
        scenario.map().province(province).map(|p| p.key.as_str()),
        Some("west"),
        "picking west from the stub frame",
    )?;
    check_eq(report.written, Some(bmp.clone()), "written path reported")?;
    let bytes = std::fs::read(&bmp).map_err(|error| format!("could not read BMP: {error}"))?;
    check(
        bytes.starts_with(b"BM") && bytes.len() > 54,
        "written output is not a BMP",
    )?;

    check_eq(report.saved, Some(save_path.clone()), "save path reported")?;
    let save_text = std::fs::read_to_string(&save_path)
        .map_err(|error| format!("could not read save: {error}"))?;
    let mut reloaded = Campaign::new(scenario.map().clone());
    load_save(&mut reloaded, &save_text).map_err(|error| format!("save did not load: {error}"))?;
    check_eq(
        reloaded.tick(),
        1,
        "tick restored from the save written by the scenario run",
    )?;
    check_eq(
        reloaded.state_hash(),
        report.state_hash,
        "state hash of the written save matches the report",
    )?;
    check_eq(reloaded.realm_count(), 1, "realm restored from the save")?;
    check_eq(reloaded.owned_count(), 2, "owners restored from the save")?;

    // An explicit Native request must fail before Guile runs the rules.
    let native_directory = root.join("native");
    write_scenario(
        &native_directory,
        "(error \"rules must not run when the renderer is unavailable\")\n",
    )?;
    let native_scenario = Scenario::open(&native_directory).map_err(|error| error.to_string())?;
    let native_options = RunOptions {
        ticks: 1,
        renderer: RendererRequest::Native,
        output: None,
        load: None,
        save: None,
        log: None,
        replay: None,
        languages: Vec::new(),
        viewer_realm: None,
        map_mode: MapMode::Political,
    };
    let result = native_scenario.run_with_host(&native_options, &host);
    match result {
        Err(RunError::RenderPlan(_)) => {}
        Err(other) => {
            return Err(format!(
                "unavailable native renderer failed at the wrong stage: {other}"
            ));
        }
        Ok(_) => return Err("unavailable native renderer was accepted".to_owned()),
    }

    Ok(())
}
