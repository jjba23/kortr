// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

use std::path::PathBuf;
use std::process::ExitCode;

use kortr::render::RendererRequest;
use kortr::render::{MAX_FRAME_PIXELS, MAX_FRAME_SIDE};
use kortr::{MapMode, OutputOptions, RunOptions, Scenario, is_valid_key, is_valid_language_tag};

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
    --out <FILE.bmp>     Render the map after the ticks and write a BMP
    --size <WxH>         Image size for --out (default: 1280x720)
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

Localized names are resolved for the viewer: --as-realm puts that realm's
language (set by rules.scm) first, then --language tags in order, then the
map's primary language and default name.

Map modes colour the same geography: political uses realm colours, terrain
shows land and sea, and culture, religion and country derive stable colours
from each province's default map data.

In this milestone only the software renderer exists.  auto falls back to it;
native returns an error because no native GPU backend is built yet.

EXAMPLES:
    kortr examples/demo
    kortr examples/demo --ticks 2 --out /tmp/kortr-demo.bmp --size 1280x720
    kortr examples/demo --ticks 2 --map-mode culture --out /tmp/culture.bmp
    kortr examples/demo --ticks 2 --save /tmp/kortr.save
    kortr examples/demo --load /tmp/kortr.save --ticks 1
";

#[derive(Debug)]
enum Action {
    Help,
    Version,
    Run(Cli),
}

#[derive(Debug)]
struct Cli {
    scenario: PathBuf,
    options: RunOptions,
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
        Ok(Action::Run(cli)) => match execute(cli) {
            Ok(()) => ExitCode::SUCCESS,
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

    Ok(())
}

fn parse_args(args: impl Iterator<Item = String>) -> Result<Action, String> {
    let mut scenario: Option<PathBuf> = None;
    let mut ticks = 2u32;
    let mut renderer = RendererRequest::Auto;
    let mut output_path: Option<PathBuf> = None;
    let mut load_path: Option<PathBuf> = None;
    let mut save_path: Option<PathBuf> = None;
    let mut languages: Vec<String> = Vec::new();
    let mut viewer_realm: Option<String> = None;
    let mut map_mode = MapMode::Political;
    let mut size = (1280u32, 720u32);
    let mut args = args.peekable();

    while let Some(argument) = args.next() {
        match argument.as_str() {
            "-h" | "--help" => return Ok(Action::Help),
            "-V" | "--version" => return Ok(Action::Version),
            "--ticks" => {
                let value = next_value(&mut args, "--ticks")?;
                ticks = value
                    .parse::<u32>()
                    .map_err(|_| format!("--ticks needs a whole number, got `{value}`"))?;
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

    let scenario = scenario.ok_or_else(|| "missing scenario directory".to_owned())?;
    let output = output_path.map(|path| OutputOptions {
        width: size.0,
        height: size.1,
        path,
    });

    Ok(Action::Run(Cli {
        scenario,
        options: RunOptions {
            ticks,
            renderer,
            output,
            load: load_path,
            save: save_path,
            languages,
            viewer_realm,
            map_mode,
        },
    }))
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
