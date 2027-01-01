// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

use std::path::PathBuf;
use std::process::ExitCode;

use kortr::render::RendererRequest;
use kortr::render::{MAX_FRAME_PIXELS, MAX_FRAME_SIDE};
use kortr::window::config::{CONFIG_FILE_NAME, WindowConfig};
use kortr::{
    MapMode, OutputOptions, RunOptions, Scenario, ScenarioSession, WindowOptions, is_valid_key,
    is_valid_language_tag, run_window,
};

const USAGE: &str = "\
kortr - a map-first grand strategy engine with a Rust core and Guile Scheme rules

USAGE:
    kortr <SCENARIO_DIR> [OPTIONS]

ARGS:
    <SCENARIO_DIR>       Directory with map.scm and rules.scm

OPTIONS:
    --ticks <N>          Run N Scheme ticks after setup (default: 2)
    --load <FILE>        Resume a saved campaign instead of running setup
    --save <FILE>        Write the campaign state to a save file after the ticks
    --log <FILE>         Write a command log of this run to a text file
    --replay <FILE>      Replay a command log without loading rules or ticking
    --check              Check the map and rules script, then exit
    --out <FILE.bmp>     Render the map after the ticks and write a BMP
    --window             Open the interactive window instead of writing a BMP
    --window-config <F>  Window controls and theme file for --window
                         (default: window.conf in the scenario directory)
    --size <WxH>         Image or window size (default: 1280x720)
    --renderer <NAME>    auto, software, compatibility or native (default: auto)
    --map-mode <NAME>    political, terrain, culture, religion or country
                         (default: political)
    --language <TAG>     Prefer a viewer language; repeat for a fallback order
    --as-realm <REALM>   Prefer the language of the realm being played
    -h, --help           Show this help
    -V, --version        Show the version

With --load the rules file is evaluated without running setup, the save file
supplies the owners, realms, pending events and clock, and --ticks N runs N
more ticks from the saved tick.

--log records every state change (clock, owners, realm colours and languages,
scheduled, cancelled and fired events) in a readable text log.  --replay
rebuilds the state from a log and the map instead of loading rules and
ticking: the rules file is not read, no rules or ticks run and the rules
engine is not started (a program map.scm still uses the map sandbox when the
scenario is opened; static map data needs no Guile).  --ticks, --load and
--log cannot be used with it, while --save, --out, --language, --as-realm
and --map-mode work on the replayed state.

--window opens a native Wayland or X11 window with the software renderer.
On-screen buttons in the lower-left corner pan, zoom, fit the map, advance a
tick when rules are loaded (not in a replay) and switch map modes for mouse
users; Tab and Shift+Tab move keyboard focus between them, Enter or Space
activates the focused button, and Escape clears focus or closes the window.
Drag or use the arrow keys or WASD to pan, scroll or use +/- to zoom around
the cursor, F fits, 1-5 or M switch map modes, Space advances a tick when no
button is focused, and Q closes the window.  A click selects a province, land
or sea, and its name is shown in the lower-right corner; the title shows the
selected and hovered names, the focused or hovered control and the replay
state.  It cannot be combined with --out; --save and --log are written when
the window closes, so they include ticks stepped interactively.

--window-config reads a `kortr-window 1` file that sets every key binding, the
pan and zoom steps, which mouse buttons drag and select, the zoom limit, where
and how big the control cluster and the province label are, and the colours
they use; without it a `window.conf` in the scenario directory is used when
present.  --window-config needs --window and may appear only once.

Localized names are resolved for the viewer: --as-realm puts that realm's
language (set by rules.scm) first, then --language tags in order, then the
map's primary language and default name.

Map modes colour the same geography: political uses realm colours, terrain
shows land and sea, and culture, religion and country derive stable colours
from each province's default map data.

--check checks the scenario without a normal run: gaps, overlaps,
unreachable provinces, missing neighbours and province or realm keys rejected
by the rules script.  It prints one line per issue and exits with status 1
when issues are found, 0 when the map is clean, and 2 for errors.  It cannot
be combined with run options.

In this milestone only the software renderer exists.  auto falls back to it;
native returns an error because no native GPU backend is built yet.

EXAMPLES:
    kortr examples/demo
    kortr examples/demo --ticks 2 --out /tmp/kortr-demo.bmp --size 1280x720
    kortr examples/demo --ticks 2 --map-mode culture --out /tmp/culture.bmp
    kortr examples/demo --ticks 2 --save /tmp/kortr.save
    kortr examples/demo --load /tmp/kortr.save --ticks 1
    kortr examples/demo --ticks 2 --log /tmp/kortr.log
    kortr examples/demo --replay /tmp/kortr.log --out /tmp/replayed.bmp
    kortr examples/demo --check
";

#[derive(Debug)]
enum Action {
    Help,
    Version,
    Run(Box<Cli>),
    Check(PathBuf),
}

#[derive(Debug)]
struct Cli {
    scenario: PathBuf,
    options: RunOptions,
    size: (u32, u32),
    window: bool,
    window_config: Option<PathBuf>,
}

fn main() -> ExitCode {
    match parse_args(std::env::args().skip(1)) {
        Ok(Action::Help) => {
            print!("{USAGE}");
            ExitCode::SUCCESS
        }
        Ok(Action::Version) => {
            println!("kortr {}", env!("CARGO_PKG_VERSION"));
            ExitCode::SUCCESS
        }
        Ok(Action::Run(cli)) => match execute(*cli) {
            Ok(()) => ExitCode::SUCCESS,
            Err(message) => {
                eprintln!("kortr: {message}");
                ExitCode::from(2)
            }
        },
        Ok(Action::Check(directory)) => match execute_check(&directory) {
            Ok(code) => code,
            Err(message) => {
                eprintln!("kortr: {message}");
                ExitCode::from(2)
            }
        },
        Err(message) => {
            eprintln!("kortr: {message}\n\n{USAGE}");
            ExitCode::from(2)
        }
    }
}

fn execute(cli: Cli) -> Result<(), String> {
    if cli.window {
        return execute_window(cli);
    }
    let scenario = Scenario::open(&cli.scenario).map_err(|error| error.to_string())?;
    let report = scenario
        .run(&cli.options)
        .map_err(|error| error.to_string())?;

    println!("scenario: {}", report.scenario);
    println!("provinces: {}", report.provinces);
    println!(
        "realms: {} ({} owned provinces)",
        report.realms, report.owned
    );
    println!("ticks: {}", report.ticks);
    println!("state: {:016x}", report.state_hash);
    println!("map-mode: {}", report.map_mode);
    if report.events_fired > 0 {
        println!("events: {}", report.events_fired);
    }
    println!("renderer: {}", report.render_plan.tier.name());

    if let (Some(path), Some(time), Some(frame)) =
        (&report.written, report.render_time, &report.frame)
    {
        println!(
            "wrote: {} ({}x{}, {:.1} ms)",
            path.display(),
            frame.width,
            frame.height,
            time.as_secs_f64() * 1000.0
        );
    }

    if let Some(path) = &report.saved {
        println!("saved: {}", path.display());
    }

    if let Some(path) = &report.logged {
        println!("logged: {}", path.display());
    }

    if let Some(path) = &report.replayed {
        println!("replayed: {}", path.display());
    }

    Ok(())
}

fn execute_window(cli: Cli) -> Result<(), String> {
    let scenario = Scenario::open(&cli.scenario).map_err(|error| error.to_string())?;
    let mut session = scenario
        .open_session(&cli.options)
        .map_err(|error| error.to_string())?;
    print_session_summary(&session);
    let (config, config_path) = load_window_config(&cli)?;
    println!(
        "window: {}x{} (drag or arrows/WASD pan, wheel or +/- zoom, F fit, 1-5/M map mode, Space tick, Q quit)",
        cli.size.0, cli.size.1
    );
    match config_path {
        Some(path) => println!("window config: {}", path.display()),
        None => println!("window config: built-in defaults"),
    }
    run_window(
        &mut session,
        WindowOptions {
            width: cli.size.0,
            height: cli.size.1,
            config,
        },
    )
    .map_err(|error| error.to_string())?;
    let (saved, logged) = session.finish().map_err(|error| error.to_string())?;
    if let Some(path) = saved {
        println!("saved: {}", path.display());
    }
    if let Some(path) = logged {
        println!("logged: {}", path.display());
    }
    println!(
        "closed: tick {}, state {:016x}",
        session.campaign().tick(),
        session.campaign().state_hash()
    );
    Ok(())
}

/// Read the window controls and theme: the file named by `--window-config`,
/// or `window.conf` beside the scenario's map when there is one, or the
/// built-in defaults.
fn load_window_config(cli: &Cli) -> Result<(WindowConfig, Option<PathBuf>), String> {
    let path = match &cli.window_config {
        Some(path) => Some(path.clone()),
        None => {
            let candidate = cli.scenario.join(CONFIG_FILE_NAME);
            candidate.is_file().then_some(candidate)
        }
    };
    match path {
        Some(path) => {
            let config = WindowConfig::from_file(&path).map_err(|error| error.to_string())?;
            Ok((config, Some(path)))
        }
        None => Ok((WindowConfig::default(), None)),
    }
}

fn print_session_summary(session: &ScenarioSession) {
    let campaign = session.campaign();
    let map = campaign.map();
    println!("scenario: {}", map.name_for(session.viewer()));
    println!("provinces: {}", map.len());
    println!(
        "realms: {} ({} owned provinces)",
        campaign.realm_count(),
        campaign.owned_count()
    );
    println!("ticks: {}", session.ticks_run());
    println!("state: {:016x}", campaign.state_hash());
    println!("map-mode: {}", session.map_mode());
    if session.events_fired() > 0 {
        println!("events: {}", session.events_fired());
    }
    println!("renderer: software");
}

fn execute_check(directory: &std::path::Path) -> Result<ExitCode, String> {
    let scenario = Scenario::open(directory).map_err(|error| error.to_string())?;
    let report = scenario.check();
    println!("scenario: {}", scenario.map().name());
    println!("provinces: {}", scenario.map().len());
    if report.is_ok() {
        println!("check: ok");
        return Ok(ExitCode::SUCCESS);
    }
    for issue in &report.issues {
        println!("{issue}");
    }
    println!("check: {} issue(s)", report.issues.len());
    Ok(ExitCode::from(1))
}

fn parse_args(args: impl Iterator<Item = String>) -> Result<Action, String> {
    let mut scenario: Option<PathBuf> = None;
    let mut ticks = 2u32;
    let mut ticks_given = false;
    let mut renderer = RendererRequest::Auto;
    let mut output_path: Option<PathBuf> = None;
    let mut load_path: Option<PathBuf> = None;
    let mut save_path: Option<PathBuf> = None;
    let mut log_path: Option<PathBuf> = None;
    let mut replay_path: Option<PathBuf> = None;
    let mut languages: Vec<String> = Vec::new();
    let mut viewer_realm: Option<String> = None;
    let mut map_mode = MapMode::Political;
    let mut size = (1280u32, 720u32);
    let mut check = false;
    let mut window = false;
    let mut window_config: Option<PathBuf> = None;
    let mut run_option = false;
    let mut args = args.peekable();

    while let Some(argument) = args.next() {
        if argument.starts_with('-')
            && !matches!(
                argument.as_str(),
                "--check" | "-h" | "--help" | "-V" | "--version"
            )
        {
            run_option = true;
        }
        match argument.as_str() {
            "-h" | "--help" => return Ok(Action::Help),
            "-V" | "--version" => return Ok(Action::Version),
            "--check" => {
                if check {
                    return Err("--check may appear only once".to_owned());
                }
                check = true;
            }
            "--window" => {
                if window {
                    return Err("--window may appear only once".to_owned());
                }
                window = true;
            }
            "--window-config" => {
                let value = next_value(&mut args, "--window-config")?;
                if value.is_empty() {
                    return Err("--window-config needs a file path".to_owned());
                }
                if window_config.is_some() {
                    return Err("--window-config may appear only once".to_owned());
                }
                window_config = Some(PathBuf::from(value));
            }
            "--ticks" => {
                let value = next_value(&mut args, "--ticks")?;
                ticks = value
                    .parse::<u32>()
                    .map_err(|_| format!("--ticks needs a whole number, got `{value}`"))?;
                ticks_given = true;
            }
            "--out" => {
                let value = next_value(&mut args, "--out")?;
                if value.is_empty() {
                    return Err("--out needs a file path".to_owned());
                }
                output_path = Some(PathBuf::from(value));
            }
            "--load" => {
                let value = next_value(&mut args, "--load")?;
                if value.is_empty() {
                    return Err("--load needs a file path".to_owned());
                }
                load_path = Some(PathBuf::from(value));
            }
            "--save" => {
                let value = next_value(&mut args, "--save")?;
                if value.is_empty() {
                    return Err("--save needs a file path".to_owned());
                }
                save_path = Some(PathBuf::from(value));
            }
            "--log" => {
                let value = next_value(&mut args, "--log")?;
                if value.is_empty() {
                    return Err("--log needs a file path".to_owned());
                }
                log_path = Some(PathBuf::from(value));
            }
            "--replay" => {
                let value = next_value(&mut args, "--replay")?;
                if value.is_empty() {
                    return Err("--replay needs a file path".to_owned());
                }
                replay_path = Some(PathBuf::from(value));
            }
            "--size" => {
                let value = next_value(&mut args, "--size")?;
                size = parse_size(&value)?;
            }
            "--renderer" => {
                let value = next_value(&mut args, "--renderer")?;
                renderer = value.parse::<RendererRequest>()?;
            }
            "--map-mode" => {
                let value = next_value(&mut args, "--map-mode")?;
                map_mode = value.parse::<MapMode>()?;
            }
            "--language" => {
                let value = next_value(&mut args, "--language")?;
                if !is_valid_language_tag(&value) {
                    return Err(format!(
                        "--language needs a 1-64 character ASCII tag (letters, digits, `-` or `_`), got `{value}`"
                    ));
                }
                languages.push(value);
            }
            "--as-realm" => {
                let value = next_value(&mut args, "--as-realm")?;
                if !is_valid_key(&value) {
                    return Err(format!(
                        "--as-realm needs a 1-64 character ASCII realm key, got `{value}`"
                    ));
                }
                viewer_realm = Some(value);
            }
            other if other.starts_with('-') => {
                return Err(format!("unknown option `{other}`"));
            }
            positional => {
                if scenario.is_some() {
                    return Err(format!("unexpected extra argument `{positional}`"));
                }
                scenario = Some(PathBuf::from(positional));
            }
        }
    }

    if check {
        if run_option {
            return Err("--check cannot be used with run options".to_owned());
        }
        let scenario = scenario.ok_or_else(|| "missing scenario directory".to_owned())?;
        return Ok(Action::Check(scenario));
    }

    if replay_path.is_some() {
        if ticks_given {
            return Err("--ticks cannot be used with --replay".to_owned());
        }
        if load_path.is_some() {
            return Err("--load cannot be used with --replay".to_owned());
        }
        if log_path.is_some() {
            return Err("--log cannot be used with --replay".to_owned());
        }
    }

    if window && output_path.is_some() {
        return Err("--window cannot be used with --out".to_owned());
    }
    if window_config.is_some() && !window {
        return Err("--window-config needs --window".to_owned());
    }

    let scenario = scenario.ok_or_else(|| "missing scenario directory".to_owned())?;
    let output = output_path.map(|path| OutputOptions {
        width: size.0,
        height: size.1,
        path,
    });

    Ok(Action::Run(Box::new(Cli {
        scenario,
        options: RunOptions {
            ticks,
            renderer,
            output,
            load: load_path,
            save: save_path,
            log: log_path,
            replay: replay_path,
            languages,
            viewer_realm,
            map_mode,
        },
        size,
        window,
        window_config,
    })))
}

fn next_value(args: &mut impl Iterator<Item = String>, option: &str) -> Result<String, String> {
    args.next().ok_or_else(|| format!("{option} needs a value"))
}

fn parse_size(text: &str) -> Result<(u32, u32), String> {
    let (width, height) = text
        .split_once('x')
        .or_else(|| text.split_once('X'))
        .ok_or_else(|| format!("--size needs WIDTHxHEIGHT, got `{text}`"))?;

    let width = width
        .parse::<u32>()
        .map_err(|_| format!("--size width `{width}` is not a whole number"))?;
    let height = height
        .parse::<u32>()
        .map_err(|_| format!("--size height `{height}` is not a whole number"))?;

    if width == 0 || height == 0 {
        return Err("--size width and height must be greater than zero".to_owned());
    }
    if width > MAX_FRAME_SIDE || height > MAX_FRAME_SIDE {
        return Err(format!(
            "--size sides must be at most {MAX_FRAME_SIDE} pixels"
        ));
    }
    if width as u64 * height as u64 > MAX_FRAME_PIXELS as u64 {
        return Err(format!(
            "--size {width}x{height} is too large (maximum {MAX_FRAME_PIXELS} pixels)"
        ));
    }

    Ok((width, height))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn args(values: &[&str]) -> impl Iterator<Item = String> {
        values.iter().map(|value| (*value).to_owned())
    }

    #[test]
    fn parses_save_load_and_viewer_options() {
        let action = parse_args(args(&[
            "demo",
            "--ticks",
            "1",
            "--load",
            "/tmp/in.save",
            "--save",
            "/tmp/out.save",
            "--language",
            "nl-NL",
            "--language",
            "fy",
            "--as-realm",
            "frisia",
            "--map-mode",
            "Culture",
        ]))
        .unwrap();

        let Action::Run(cli) = action else {
            panic!("expected a run action");
        };
        assert_eq!(cli.scenario, PathBuf::from("demo"));
        assert_eq!(cli.options.ticks, 1);
        assert_eq!(cli.options.load, Some(PathBuf::from("/tmp/in.save")));
        assert_eq!(cli.options.save, Some(PathBuf::from("/tmp/out.save")));
        assert_eq!(
            cli.options.languages,
            vec!["nl-NL".to_owned(), "fy".to_owned()]
        );
        assert_eq!(cli.options.viewer_realm.as_deref(), Some("frisia"));
        assert_eq!(cli.options.map_mode, MapMode::Culture);
        assert_eq!(
            parse_args(args(&["demo"]))
                .map(|action| match action {
                    Action::Run(cli) => cli.options.map_mode,
                    _ => MapMode::Religion,
                })
                .unwrap(),
            MapMode::Political,
            "political is the default map mode"
        );
    }

    #[test]
    fn rejects_bad_language_and_realm_options() {
        let error = parse_args(args(&["demo", "--language", "bad tag"])).unwrap_err();
        assert!(error.contains("--language"), "{error}");

        let error = parse_args(args(&["demo", "--language"])).unwrap_err();
        assert!(error.contains("--language needs a value"), "{error}");

        let error = parse_args(args(&["demo", "--as-realm", "bad realm"])).unwrap_err();
        assert!(error.contains("--as-realm"), "{error}");

        let error = parse_args(args(&["demo", "--load", ""])).unwrap_err();
        assert!(error.contains("--load needs a file path"), "{error}");

        let error = parse_args(args(&["demo", "--save", ""])).unwrap_err();
        assert!(error.contains("--save needs a file path"), "{error}");

        let error = parse_args(args(&["demo", "--map-mode", "elevation"])).unwrap_err();
        assert!(error.contains("unknown map mode `elevation`"), "{error}");

        let error = parse_args(args(&["demo", "--map-mode"])).unwrap_err();
        assert!(error.contains("--map-mode needs a value"), "{error}");
    }

    #[test]
    fn parses_log_and_replay_options_and_rejects_conflicts() {
        let Action::Run(cli) = parse_args(args(&["demo", "--log", "/tmp/run.log"])).unwrap() else {
            panic!("expected a run action");
        };
        assert_eq!(cli.options.log, Some(PathBuf::from("/tmp/run.log")));
        assert_eq!(cli.options.replay, None);

        let Action::Run(cli) = parse_args(args(&[
            "demo",
            "--replay",
            "/tmp/run.log",
            "--out",
            "/tmp/out.bmp",
        ]))
        .unwrap() else {
            panic!("expected a run action");
        };
        assert_eq!(cli.options.replay, Some(PathBuf::from("/tmp/run.log")));
        assert_eq!(cli.options.log, None);
        assert!(cli.options.output.is_some());

        let cases: &[(&[&str], &str)] = &[
            (
                &["demo", "--replay", "/tmp/run.log", "--ticks", "2"],
                "--ticks cannot be used with --replay",
            ),
            (
                &["demo", "--replay", "/tmp/run.log", "--load", "/tmp/a.save"],
                "--load cannot be used with --replay",
            ),
            (
                &["demo", "--replay", "/tmp/run.log", "--log", "/tmp/a.log"],
                "--log cannot be used with --replay",
            ),
            (&["demo", "--log"], "--log needs a value"),
            (&["demo", "--replay"], "--replay needs a value"),
            (&["demo", "--log", ""], "--log needs a file path"),
            (&["demo", "--replay", ""], "--replay needs a file path"),
        ];
        for (arguments, needle) in cases {
            let error = parse_args(args(arguments)).unwrap_err();
            assert!(
                error.contains(needle),
                "{arguments:?}: expected {needle:?}, got {error}"
            );
        }
    }

    #[test]
    fn parses_check_mode_and_rejects_run_options() {
        let Action::Check(directory) = parse_args(args(&["demo", "--check"])).unwrap() else {
            panic!("expected a check action");
        };
        assert_eq!(directory, PathBuf::from("demo"));

        let error = parse_args(args(&["demo", "--check", "--ticks", "1"])).unwrap_err();
        assert!(
            error.contains("--check cannot be used with run options"),
            "{error}"
        );
        let error = parse_args(args(&["demo", "--check", "--out", "/tmp/a.bmp"])).unwrap_err();
        assert!(
            error.contains("--check cannot be used with run options"),
            "{error}"
        );
        let error = parse_args(args(&["--check"])).unwrap_err();
        assert!(error.contains("missing scenario directory"), "{error}");
        let error = parse_args(args(&["demo", "--check", "--check"])).unwrap_err();
        assert!(error.contains("--check may appear only once"), "{error}");
    }

    #[test]
    fn parses_window_option_and_rejects_out_or_duplicates() {
        let Action::Run(cli) =
            parse_args(args(&["demo", "--window", "--size", "800x600"])).unwrap()
        else {
            panic!("expected a run action");
        };
        assert!(cli.window);
        assert_eq!(cli.size, (800, 600));
        assert!(cli.options.output.is_none());
        assert_eq!(
            cli.options.ticks,
            RunOptions::default().ticks,
            "window keeps the default tick count"
        );

        let error = parse_args(args(&["demo", "--window", "--out", "/tmp/a.bmp"])).unwrap_err();
        assert!(
            error.contains("--window cannot be used with --out"),
            "{error}"
        );

        let error = parse_args(args(&["demo", "--window", "--window"])).unwrap_err();
        assert!(error.contains("--window may appear only once"), "{error}");

        let error = parse_args(args(&["demo", "--window", "--check"])).unwrap_err();
        assert!(
            error.contains("--check cannot be used with run options"),
            "{error}"
        );
    }

    #[test]
    fn parses_the_window_config_option_and_its_conflicts() {
        let Action::Run(cli) = parse_args(args(&[
            "demo",
            "--window",
            "--window-config",
            "/tmp/theme.conf",
        ]))
        .unwrap() else {
            panic!("expected a run action");
        };
        assert_eq!(
            cli.window_config,
            Some(PathBuf::from("/tmp/theme.conf")),
            "--window-config path"
        );

        let error = parse_args(args(&["demo", "--window-config", "/tmp/theme.conf"])).unwrap_err();
        assert!(error.contains("--window-config needs --window"), "{error}");

        let error = parse_args(args(&[
            "demo",
            "--window",
            "--window-config",
            "/tmp/a.conf",
            "--window-config",
            "/tmp/b.conf",
        ]))
        .unwrap_err();
        assert!(
            error.contains("--window-config may appear only once"),
            "{error}"
        );

        let error = parse_args(args(&["demo", "--window", "--window-config"])).unwrap_err();
        assert!(error.contains("--window-config needs a value"), "{error}");

        let error = parse_args(args(&["demo", "--window", "--window-config", ""])).unwrap_err();
        assert!(
            error.contains("--window-config needs a file path"),
            "{error}"
        );
    }

    #[test]
    fn help_and_version_need_no_scenario() {
        assert!(matches!(
            parse_args(args(&["--help"])).unwrap(),
            Action::Help
        ));
        assert!(matches!(
            parse_args(args(&["--version"])).unwrap(),
            Action::Version
        ));
    }
}
