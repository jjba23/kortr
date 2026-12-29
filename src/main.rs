// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

use std::path::PathBuf;
use std::process::ExitCode;

use kortr::render::RendererRequest;
use kortr::render::{MAX_FRAME_PIXELS, MAX_FRAME_SIDE};
use kortr::{OutputOptions, RunOptions, Scenario};

const USAGE: &str = "\
kortr - a map-first grand strategy engine with a Rust core and Guile Scheme rules

USAGE:
    kortr <SCENARIO_DIR> [OPTIONS]

ARGS:
    <SCENARIO_DIR>       Directory with map.kortr and rules.scm

OPTIONS:
    --ticks <N>          Run N Scheme ticks after setup (default: 2)
    --out <FILE.bmp>     Render the map after the ticks and write a BMP
    --size <WxH>         Image size for --out (default: 1280x720)
    --renderer <NAME>    auto, software, compatibility or native (default: auto)
    -h, --help           Show this help
    -V, --version        Show the version

In this milestone only the software renderer exists.  auto falls back to it;
native returns an error because no native GPU backend is built yet.

EXAMPLES:
    kortr examples/demo
    kortr examples/demo --ticks 2 --out /tmp/kortr-demo.bmp --size 1280x720
";

enum Action {
    Help,
    Version,
    Run(Cli),
}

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

    Ok(())
}

fn parse_args(args: impl Iterator<Item = String>) -> Result<Action, String> {
    let mut scenario: Option<PathBuf> = None;
    let mut ticks = 2u32;
    let mut renderer = RendererRequest::Auto;
    let mut output_path: Option<PathBuf> = None;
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
            "--size" => {
                let value = next_value(&mut args, "--size")?;
                size = parse_size(&value)?;
            }
            "--renderer" => {
                let value = next_value(&mut args, "--renderer")?;
                renderer = value.parse::<RendererRequest>()?;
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
