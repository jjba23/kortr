// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! End-to-end map checker and rules-key probe test.
//!
//! The demo scenario checks clean.  A temporary scenario exercises keys
//! rejected by callbacks in `setup` and in tick 1, an invalid realm key and a
//! rules exception after a rejected province key.  A custom main gives
//! libguile the main thread it needs in its own process.

use std::fmt::Debug;
use std::path::Path;
use std::process::ExitCode;

use kortr::map::Map;
use kortr::scenario::Scenario;
use kortr::{CheckIssue, KeyProblem};

fn main() -> ExitCode {
    match run() {
        Ok(()) => {
            println!("check integration: ok");
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("check integration failed: {message}");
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

const CLEAN_MAP: &str = r#"
'(map
  (name "Probe Coast")
  (size 100 50)
  (province a
    (name "A")
    (kind land)
    (polygon 0 0 50 0 50 50 0 50))
  (province b
    (name "B")
    (kind land)
    (polygon 50 0 100 0 100 50 50 50)))
"#;

const BROKEN_KEY_RULES: &str = r##"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup tick))

(define (setup)
  (set-realm-color! "red" "#cb5946")
  (set-province-owner! "a" "red")
  (province-name "missing")
  (province-owner "bad key")
  (set-realm-color! "bad realm" "#cb5946")
  (province-name-in "missing-lang" 123)
  (province-data-at "missing-year" "not-a-year")
  (set-realm-color! "color realm" "not-a-colour")
  (set-realm-language! "lang realm" "not a tag"))

(define (tick _tick)
  (set-province-owner! "a" "good_realm")
  (province-neighbors "ghost"))
"##;

const ERROR_RULES: &str = r#"
(define-module (kortr scenario)
  #:use-module (kortr engine)
  #:export (setup))

(define (setup)
  (province-kind "missing")
  (error "probe boom"))
"#;

fn write_scenario(directory: &Path, map: &str, rules: Option<&str>) -> Result<(), String> {
    std::fs::create_dir_all(directory)
        .map_err(|error| format!("could not create {}: {error}", directory.display()))?;
    std::fs::write(directory.join("map.scm"), map)
        .map_err(|error| format!("could not write map: {error}"))?;
    if let Some(rules) = rules {
        std::fs::write(directory.join("rules.scm"), rules)
            .map_err(|error| format!("could not write rules: {error}"))?;
    }
    Ok(())
}

fn run() -> Result<(), String> {
    let root = std::env::temp_dir().join(format!("kortr-check-test-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    let result = run_checks(&root);
    let _ = std::fs::remove_dir_all(&root);
    result
}

fn run_checks(root: &Path) -> Result<(), String> {
    // 1. The demo scenario is clean, including its rules script.
    let demo_directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/demo");
    let demo = Scenario::open(&demo_directory).map_err(|error| error.to_string())?;
    let demo_report = demo.check();
    check(
        demo_report.is_ok(),
        format!("demo check should be clean, got: {demo_report}"),
    )?;

    // A static map is also checkable without a scenario directory.
    let clean_map = Map::parse(CLEAN_MAP).map_err(|error| error.to_string())?;
    check(
        clean_map.check().is_ok(),
        format!("static map check failed: {}", clean_map.check()),
    )?;

    // 2. Rules callbacks report missing and invalid province keys plus an
    // invalid realm key, in setup and in tick 1.
    let keys_directory = root.join("broken-keys");
    write_scenario(&keys_directory, CLEAN_MAP, Some(BROKEN_KEY_RULES))?;
    let keys_scenario = Scenario::open(&keys_directory).map_err(|error| error.to_string())?;
    let keys_report = keys_scenario.check();
    let expected = vec![
        CheckIssue::RuleKey {
            callback: "province-name".to_owned(),
            key: "missing".to_owned(),
            problem: KeyProblem::UnknownProvince,
        },
        CheckIssue::RuleKey {
            callback: "province-owner".to_owned(),
            key: "bad key".to_owned(),
            problem: KeyProblem::InvalidProvince,
        },
        CheckIssue::RuleKey {
            callback: "set-realm-color!".to_owned(),
            key: "bad realm".to_owned(),
            problem: KeyProblem::InvalidRealm,
        },
        CheckIssue::RuleKey {
            callback: "province-name-in".to_owned(),
            key: "missing-lang".to_owned(),
            problem: KeyProblem::UnknownProvince,
        },
        CheckIssue::RuleKey {
            callback: "province-data-at".to_owned(),
            key: "missing-year".to_owned(),
            problem: KeyProblem::UnknownProvince,
        },
        CheckIssue::RuleKey {
            callback: "set-realm-color!".to_owned(),
            key: "color realm".to_owned(),
            problem: KeyProblem::InvalidRealm,
        },
        CheckIssue::RuleKey {
            callback: "set-realm-language!".to_owned(),
            key: "lang realm".to_owned(),
            problem: KeyProblem::InvalidRealm,
        },
        CheckIssue::RuleKey {
            callback: "province-neighbors".to_owned(),
            key: "ghost".to_owned(),
            problem: KeyProblem::UnknownProvince,
        },
    ];
    let keys_text = keys_report.to_string();
    check_eq(&keys_report.issues, &expected, "rule key issues")?;
    check(
        keys_text
            .contains("rule key: callback `province-name` uses unknown province key `missing`"),
        format!("unexpected report text: {keys_text}"),
    )?;

    // 3. A rejected key before a rules error reports both the key and the
    // script failure.
    let error_directory = root.join("error-rules");
    write_scenario(&error_directory, CLEAN_MAP, Some(ERROR_RULES))?;
    let error_scenario = Scenario::open(&error_directory).map_err(|error| error.to_string())?;
    let error_report = error_scenario.check();
    check(
        error_report.issues.contains(&CheckIssue::RuleKey {
            callback: "province-kind".to_owned(),
            key: "missing".to_owned(),
            problem: KeyProblem::UnknownProvince,
        }),
        format!("missing rejected key: {error_report}"),
    )?;
    check(
        error_report.issues.iter().any(|issue| {
            matches!(
                issue,
                CheckIssue::RuleScript { message } if message.contains("probe boom")
            )
        }),
        format!("missing rules error: {error_report}"),
    )?;
    let text = error_report.to_string();
    check(
        text.contains("rule script failed:") && text.contains("probe boom"),
        format!("unexpected report text: {text}"),
    )?;

    // 4. A missing rules file is reported as a script failure, not a panic.
    let missing_directory = root.join("missing-rules");
    write_scenario(&missing_directory, CLEAN_MAP, None)?;
    let missing_scenario = Scenario::open(&missing_directory).map_err(|error| error.to_string())?;
    let missing_report = missing_scenario.check();
    check(
        missing_report.issues.iter().any(|issue| {
            matches!(
                issue,
                CheckIssue::RuleScript { message } if message.contains("could not read")
            )
        }),
        format!("missing rules file was not reported: {missing_report}"),
    )?;

    // 5. The CLI prints the summary or every issue and uses exit status 0/1.
    let binary = env!("CARGO_BIN_EXE_kortr");
    let clean = std::process::Command::new(binary)
        .arg("--check")
        .arg(&demo_directory)
        .output()
        .map_err(|error| format!("could not run CLI: {error}"))?;
    check_eq(clean.status.code(), Some(0), "CLI clean exit status")?;
    let clean_stdout = String::from_utf8_lossy(&clean.stdout);
    check(
        clean_stdout.contains("scenario: The Low Countries")
            && clean_stdout.contains("provinces: 89")
            && clean_stdout.contains("check: ok"),
        format!("unexpected CLI clean output: {clean_stdout}"),
    )?;

    let broken = std::process::Command::new(binary)
        .arg("--check")
        .arg(&keys_directory)
        .output()
        .map_err(|error| format!("could not run CLI: {error}"))?;
    check_eq(broken.status.code(), Some(1), "CLI issue exit status")?;
    let broken_stdout = String::from_utf8_lossy(&broken.stdout);
    check(
        broken_stdout.contains("rule key: callback `province-name`")
            && broken_stdout.contains("check: 8 issue(s)"),
        format!("unexpected CLI issue output: {broken_stdout}"),
    )?;

    let conflict = std::process::Command::new(binary)
        .arg("--check")
        .arg(&demo_directory)
        .arg("--ticks")
        .arg("1")
        .output()
        .map_err(|error| format!("could not run CLI: {error}"))?;
    check_eq(conflict.status.code(), Some(2), "CLI conflict exit status")?;
    let conflict_stderr = String::from_utf8_lossy(&conflict.stderr);
    check(
        conflict_stderr.contains("--check cannot be used with run options"),
        format!("unexpected CLI conflict output: {conflict_stderr}"),
    )?;

    Ok(())
}
