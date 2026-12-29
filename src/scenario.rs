// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! One complete run: directory, map, Scheme rules, ticks and optional image.
//!
//! A scenario is a directory with `map.kortr` and `rules.scm`.  [`Scenario`]
//! loads the map, starts Guile, runs the rules, optionally renders a BMP and
//! returns everything a command-line front end needs to report.

use std::fmt;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use crate::campaign::Campaign;
use crate::map::{Map, MapError};
use crate::render::plan::{PlanError, RenderPlan, RendererRequest};
use crate::render::{Frame, FrameError, RendererHost, write_bmp};
use crate::script::{ScriptEngine, ScriptError};

/// An opened scenario directory.
#[derive(Debug, Clone)]
pub struct Scenario {
    map: Map,
    rules: PathBuf,
}

/// Options for one scenario run.
#[derive(Debug, Clone)]
pub struct RunOptions {
    /// Number of ticks to run after `setup`.  Tick numbers start at 1.
    pub ticks: u32,
    /// Renderer request.  With the built-in host, `Auto` resolves to Software
    /// and `Native` returns an error.  A caller-supplied host may offer more
    /// tiers through [`Scenario::run_with_host`].
    pub renderer: RendererRequest,
    /// When set, render a BMP after all ticks.
    pub output: Option<OutputOptions>,
}

impl Default for RunOptions {
    fn default() -> Self {
        Self {
            ticks: 2,
            renderer: RendererRequest::Auto,
            output: None,
        }
    }
}

/// Where and how large to save the map image.
#[derive(Debug, Clone)]
pub struct OutputOptions {
    pub width: u32,
    pub height: u32,
    pub path: PathBuf,
}

/// What a run produced.
#[derive(Debug)]
pub struct RunReport {
    pub scenario: String,
    pub provinces: usize,
    pub realms: usize,
    pub owned: usize,
    pub ticks: u32,
    pub render_plan: RenderPlan,
    pub frame: Option<Frame>,
    pub written: Option<PathBuf>,
    pub render_time: Option<Duration>,
}

/// A failure at any stage of opening or running a scenario.
#[derive(Debug)]
pub enum RunError {
    Map(MapError),
    Script(ScriptError),
    RenderPlan(PlanError),
    Frame(FrameError),
}

impl fmt::Display for RunError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Map(error) => write!(formatter, "{error}"),
            Self::Script(error) => write!(formatter, "{error}"),
            Self::RenderPlan(error) => write!(formatter, "{error}"),
            Self::Frame(error) => write!(formatter, "{error}"),
        }
    }
}

impl std::error::Error for RunError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Map(error) => Some(error),
            Self::Script(error) => Some(error),
            Self::RenderPlan(error) => Some(error),
            Self::Frame(error) => Some(error),
        }
    }
}

impl Scenario {
    /// Open a scenario directory.  The map is read now; `rules.scm` is read
    /// when [`Scenario::run`] starts the rules engine.
    pub fn open(directory: &Path) -> Result<Self, RunError> {
        let map = Map::from_file(&directory.join("map.kortr")).map_err(RunError::Map)?;

        Ok(Self {
            map,
            rules: directory.join("rules.scm"),
        })
    }

    pub fn map(&self) -> &Map {
        &self.map
    }

    pub fn rules_path(&self) -> &Path {
        &self.rules
    }

    /// Run the rules, tick the campaign, choose a renderer and optionally
    /// render a BMP, using the built-in host (software only in this
    /// milestone).  Guile is started once per process, so a process should run
    /// one scenario.
    pub fn run(&self, options: &RunOptions) -> Result<RunReport, RunError> {
        self.run_with_host(options, &RendererHost::built_in())
    }

    /// Run a scenario with a caller-supplied renderer host.
    ///
    /// A windowed host probes real adapters, registers the backends that
    /// passed and passes that host here.  Selection happens before Guile
    /// starts, so an unavailable explicit renderer fails without running any
    /// rules.  The selected backend renders the output frame; BMP writing is
    /// the same shared output step for every tier.
    pub fn run_with_host(
        &self,
        options: &RunOptions,
        host: &RendererHost,
    ) -> Result<RunReport, RunError> {
        let renderer = host
            .select(options.renderer)
            .map_err(RunError::RenderPlan)?;
        let render_plan = renderer.plan();

        let mut campaign = Campaign::new(self.map.clone());
        let engine = ScriptEngine::new().map_err(RunError::Script)?;
        engine
            .load_scenario(&mut campaign, &self.rules)
            .map_err(RunError::Script)?;

        for tick in 1..=options.ticks {
            engine
                .run_tick(&mut campaign, tick)
                .map_err(RunError::Script)?;
        }

        let mut frame = None;
        let mut written = None;
        let mut render_time = None;

        if let Some(output) = &options.output {
            let started = Instant::now();
            let rendered = renderer
                .render(&campaign, output.width, output.height)
                .map_err(RunError::Frame)?;
            write_bmp(&rendered, &output.path).map_err(RunError::Frame)?;
            render_time = Some(started.elapsed());
            frame = Some(rendered);
            written = Some(output.path.clone());
        }

        let provinces = campaign.map().len();
        let realms = campaign.realm_count();
        let owned = campaign.owned_count();
        let scenario = campaign.map().name().to_owned();

        Ok(RunReport {
            scenario,
            provinces,
            realms,
            owned,
            ticks: options.ticks,
            render_plan,
            frame,
            written,
            render_time,
        })
    }
}
