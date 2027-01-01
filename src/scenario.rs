// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! One complete run: directory, map, Scheme rules, ticks and optional image.
//!
//! A scenario is a directory with `map.scm` and `rules.scm`.  [`Scenario`]
//! loads the map, starts Guile, runs the rules, optionally renders a BMP and
//! returns everything a command-line front end needs to report.

use std::fmt;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use crate::campaign::Campaign;
use crate::log::{LogError, apply_log_file, write_log_file};
use crate::map::{Map, MapError, Viewer};
use crate::render::plan::{PlanError, RenderPlan, RendererRequest};
use crate::render::{Frame, FrameError, MapMode, RendererHost, write_bmp};
use crate::save::{SaveError, load_save_file, save_to_file};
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
    /// Number of ticks to run.  Without [`RunOptions::load`] the ticks are
    /// numbered 1..=N after `setup`; with a save they continue from the saved
    /// tick.
    pub ticks: u32,
    /// Renderer request.  With the built-in host, `Auto` resolves to Software
    /// and `Native` returns an error.  A caller-supplied host may offer more
    /// tiers through [`Scenario::run_with_host`].
    pub renderer: RendererRequest,
    /// When set, render a BMP after all ticks.
    pub output: Option<OutputOptions>,
    /// When set, resume the campaign from this save file instead of calling
    /// the scenario's `setup`.  The rules file is still loaded so its `tick`
    /// hook exists.
    pub load: Option<PathBuf>,
    /// When set, write the campaign state to this save file after the ticks.
    pub save: Option<PathBuf>,
    /// When set, record every state change of this run and write the command
    /// log to this file after the ticks.  Recording starts before a save is
    /// loaded, so a resumed run's log replays from a fresh map to the same
    /// state.  Ignored when [`RunOptions::replay`] is set.
    pub log: Option<PathBuf>,
    /// When set, apply this command log to a fresh campaign instead of
    /// loading the rules and running ticks.  The rules file is not read, no
    /// rules run and the rules engine is not started; a program `map.scm`
    /// still uses the map sandbox when the scenario is opened, while static
    /// map data needs no Guile.  `ticks`, `load` and `log` are ignored;
    /// `save`, `output`, `languages`, `viewer_realm` and `map_mode` work on
    /// the replayed state.
    pub replay: Option<PathBuf>,
    /// Preferred viewer languages for localized map and province names, most
    /// preferred first.  An empty list shows the map's default names.
    pub languages: Vec<String>,
    /// When set, the named realm's language is preferred before `languages`,
    /// so names follow the perspective of the realm the viewer is playing.
    /// A missing realm is an error.
    pub viewer_realm: Option<String>,
    /// How the renderer colours provinces.  Political shows realm colours;
    /// Terrain, Culture, Religion and Country colour the same province ID
    /// map from map data.  The default is [`MapMode::Political`].
    pub map_mode: MapMode,
}

impl Default for RunOptions {
    fn default() -> Self {
        Self {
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
    /// The map name for the resolved viewer; the default `map` name when no
    /// languages were requested.
    pub scenario: String,
    pub provinces: usize,
    pub realms: usize,
    pub owned: usize,
    /// Ticks run in this invocation; 0 for a replay run.
    pub ticks: u32,
    /// Events dispatched to the scenario's `event` procedure during this
    /// invocation, across all ticks run.  For a replay, this is the number of
    /// `event-fired` commands applied from the log.
    pub events_fired: u32,
    /// The campaign clock after the run.  Equals `ticks` without a save, the
    /// saved tick plus `ticks` when resuming, and the final tick recorded in
    /// the log for a replay.
    pub campaign_tick: u32,
    /// The map mode used for rendering.
    pub map_mode: MapMode,
    /// The viewer used to resolve localized names, including any realm
    /// language taken from [`RunOptions::viewer_realm`].
    pub viewer: Viewer,
    /// Deterministic hash of the final campaign state; see
    /// [`Campaign::state_hash`].
    pub state_hash: u64,
    pub render_plan: RenderPlan,
    pub frame: Option<Frame>,
    pub written: Option<PathBuf>,
    /// Save file written after the ticks, when [`RunOptions::save`] was set.
    pub saved: Option<PathBuf>,
    /// Command log written after the ticks, when [`RunOptions::log`] was set
    /// and this was not a replay run.
    pub logged: Option<PathBuf>,
    /// Command log applied instead of running rules and ticks, when
    /// [`RunOptions::replay`] was set.
    pub replayed: Option<PathBuf>,
    pub render_time: Option<Duration>,
}

/// A failure at any stage of opening or running a scenario.
#[derive(Debug)]
pub enum RunError {
    Map(MapError),
    Script(ScriptError),
    Save(SaveError),
    Log(LogError),
    RenderPlan(PlanError),
    Frame(FrameError),
    ViewerRealm(String),
    TickOverflow { start: u32, count: u32 },
    ReplayNoTicks,
}

impl fmt::Display for RunError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Map(error) => write!(formatter, "{error}"),
            Self::Script(error) => write!(formatter, "{error}"),
            Self::Save(error) => write!(formatter, "{error}"),
            Self::Log(error) => write!(formatter, "{error}"),
            Self::RenderPlan(error) => write!(formatter, "{error}"),
            Self::Frame(error) => write!(formatter, "{error}"),
            Self::ViewerRealm(realm) => {
                write!(
                    formatter,
                    "viewer realm `{realm}` does not exist in this campaign"
                )
            }
            Self::TickOverflow { start, count } => write!(
                formatter,
                "cannot run {count} ticks from tick {start}: the tick number would exceed {}",
                u32::MAX
            ),
            Self::ReplayNoTicks => {
                formatter.write_str("cannot advance ticks in a replay run (no rules engine loaded)")
            }
        }
    }
}

impl std::error::Error for RunError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Map(error) => Some(error),
            Self::Script(error) => Some(error),
            Self::Save(error) => Some(error),
            Self::Log(error) => Some(error),
            Self::RenderPlan(error) => Some(error),
            Self::Frame(error) => Some(error),
            Self::ViewerRealm(_) | Self::TickOverflow { .. } | Self::ReplayNoTicks => None,
        }
    }
}

impl Scenario {
    /// Open a scenario directory.  The map is read now; `rules.scm` is read
    /// when [`Scenario::run`] starts the rules engine.
    pub fn open(directory: &Path) -> Result<Self, RunError> {
        let map = Map::from_file(&directory.join("map.scm")).map_err(RunError::Map)?;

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

    /// Run setup or load/replay and the requested ticks, resolving the viewer
    /// and keeping the rules engine alive for interactive tick stepping.
    ///
    /// The interactive window uses this session; an explicit renderer request
    /// is selected before Guile starts, so an unavailable native request still
    /// fails without running rules.  Save and log files requested in `options`
    /// are written when [`ScenarioSession::finish`] is called, so they include
    /// ticks stepped in the window.
    pub fn open_session(&self, options: &RunOptions) -> Result<ScenarioSession, RunError> {
        let _ = RendererHost::built_in()
            .select(options.renderer)
            .map_err(RunError::RenderPlan)?;
        let prepared = self.prepare_campaign(options)?;
        let viewer = resolve_viewer(&prepared.campaign, options)?;

        Ok(ScenarioSession {
            campaign: prepared.campaign,
            engine: prepared.engine,
            viewer,
            map_mode: options.map_mode,
            events_fired: prepared.events_fired,
            ticks_run: prepared.ticks_run,
            replayed: prepared.replayed,
            save: options.save.clone(),
            log: options.log.clone().filter(|_| options.replay.is_none()),
        })
    }

    /// Run the rules, tick the campaign, optionally save, choose a renderer
    /// and optionally render a BMP, using the built-in host (software only in
    /// this milestone).  Guile is started once per process, so a process
    /// should run one scenario.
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
    ///
    /// With [`RunOptions::load`] the rules module is evaluated without calling
    /// `setup`, then the save file replaces the campaign state.  Ticks are
    /// numbered from the saved clock, and a save requested with
    /// [`RunOptions::save`] is written after the last tick.
    ///
    /// For each tick the runner sets the clock, dispatches every event
    /// scheduled for that tick to the scenario's `event` procedure in firing
    /// order, then calls the `tick` hook.  Rendering uses
    /// [`RunOptions::map_mode`].
    ///
    /// With [`RunOptions::log`] every state change of a normal run is recorded
    /// and written after the ticks.  With [`RunOptions::replay`] the campaign
    /// is rebuilt from a command log and the map instead: `rules.scm` is not
    /// read and no rules or ticks run.  A program `map.scm` still uses the map
    /// sandbox when the scenario is opened; static map data needs no Guile.
    pub fn run_with_host(
        &self,
        options: &RunOptions,
        host: &RendererHost,
    ) -> Result<RunReport, RunError> {
        let renderer = host
            .select(options.renderer)
            .map_err(RunError::RenderPlan)?;
        let render_plan = renderer.plan();
        let prepared = self.prepare_campaign(options)?;
        let PreparedCampaign {
            campaign,
            engine: _,
            ticks_run,
            events_fired,
            replayed,
        } = prepared;

        let viewer = resolve_viewer(&campaign, options)?;

        let mut saved = None;
        if let Some(path) = &options.save {
            save_to_file(&campaign, path).map_err(RunError::Save)?;
            saved = Some(path.clone());
        }

        let mut logged = None;
        if let Some(path) = &options.log
            && options.replay.is_none()
        {
            write_log_file(&campaign, path).map_err(RunError::Log)?;
            logged = Some(path.clone());
        }

        let mut frame = None;
        let mut written = None;
        let mut render_time = None;

        if let Some(output) = &options.output {
            let started = Instant::now();
            let rendered = renderer
                .render(&campaign, output.width, output.height, options.map_mode)
                .map_err(RunError::Frame)?;
            write_bmp(&rendered, &output.path).map_err(RunError::Frame)?;
            render_time = Some(started.elapsed());
            frame = Some(rendered);
            written = Some(output.path.clone());
        }

        let provinces = campaign.map().len();
        let realms = campaign.realm_count();
        let owned = campaign.owned_count();
        let scenario = campaign.map().name_for(&viewer).to_owned();
        let campaign_tick = campaign.tick();
        let state_hash = campaign.state_hash();

        Ok(RunReport {
            scenario,
            provinces,
            realms,
            owned,
            ticks: ticks_run,
            events_fired,
            campaign_tick,
            map_mode: options.map_mode,
            viewer,
            state_hash,
            render_plan,
            frame,
            written,
            saved,
            logged,
            replayed,
            render_time,
        })
    }

    fn prepare_campaign(&self, options: &RunOptions) -> Result<PreparedCampaign, RunError> {
        let mut campaign = Campaign::new(self.map.clone());
        let mut ticks_run = 0u32;
        let mut events_fired = 0u32;
        let mut replayed = None;

        if let Some(path) = &options.replay {
            let summary = apply_log_file(&mut campaign, path).map_err(RunError::Log)?;
            events_fired = summary.events_fired;
            replayed = Some(path.clone());
            return Ok(PreparedCampaign {
                campaign,
                engine: None,
                ticks_run,
                events_fired,
                replayed,
            });
        }

        if options.log.is_some() {
            campaign.start_recording();
        }
        let engine = ScriptEngine::new().map_err(RunError::Script)?;
        if let Some(path) = &options.load {
            engine
                .load_rules(&mut campaign, &self.rules)
                .map_err(RunError::Script)?;
            load_save_file(&mut campaign, path).map_err(RunError::Save)?;
        } else {
            engine
                .load_scenario(&mut campaign, &self.rules)
                .map_err(RunError::Script)?;
        }

        let start_tick = campaign.tick();
        for offset in 1..=options.ticks {
            let tick = start_tick
                .checked_add(offset)
                .ok_or(RunError::TickOverflow {
                    start: start_tick,
                    count: options.ticks,
                })?;
            let fired = step_tick(&engine, &mut campaign, tick).map_err(RunError::Script)?;
            events_fired = events_fired.saturating_add(u32::try_from(fired).unwrap_or(u32::MAX));
        }
        ticks_run = options.ticks;

        Ok(PreparedCampaign {
            campaign,
            engine: Some(engine),
            ticks_run,
            events_fired,
            replayed,
        })
    }
}

struct PreparedCampaign {
    campaign: Campaign,
    engine: Option<ScriptEngine>,
    ticks_run: u32,
    events_fired: u32,
    replayed: Option<PathBuf>,
}

/// A live campaign after setup, load or replay and its initial ticks.
///
/// Unlike [`RunReport`], a session keeps the rules engine and the campaign so
/// an interactive window can step further ticks.  Presentation choices such
/// as the camera and highlights belong to the window; the map mode lives here
/// because it is shared state between the CLI and the window.
pub struct ScenarioSession {
    campaign: Campaign,
    engine: Option<ScriptEngine>,
    viewer: Viewer,
    map_mode: MapMode,
    events_fired: u32,
    ticks_run: u32,
    replayed: Option<PathBuf>,
    save: Option<PathBuf>,
    log: Option<PathBuf>,
}

impl ScenarioSession {
    pub fn campaign(&self) -> &Campaign {
        &self.campaign
    }

    pub fn viewer(&self) -> &Viewer {
        &self.viewer
    }

    pub fn map_mode(&self) -> MapMode {
        self.map_mode
    }

    pub fn set_map_mode(&mut self, mode: MapMode) {
        self.map_mode = mode;
    }

    pub fn ticks_run(&self) -> u32 {
        self.ticks_run
    }

    pub fn events_fired(&self) -> u32 {
        self.events_fired
    }

    pub fn replayed(&self) -> Option<&Path> {
        self.replayed.as_deref()
    }

    /// True when a rules engine is loaded and the window can step ticks.
    pub fn can_advance(&self) -> bool {
        self.engine.is_some()
    }

    /// Step one more tick through the loaded rules.  A replay session has no
    /// rules engine and returns an error.
    pub fn advance_tick(&mut self) -> Result<usize, RunError> {
        let Some(engine) = &self.engine else {
            return Err(RunError::ReplayNoTicks);
        };
        let next = self
            .campaign
            .tick()
            .checked_add(1)
            .ok_or(RunError::TickOverflow {
                start: self.campaign.tick(),
                count: 1,
            })?;
        let fired = step_tick(engine, &mut self.campaign, next).map_err(RunError::Script)?;
        self.ticks_run = self.ticks_run.saturating_add(1);
        self.events_fired = self
            .events_fired
            .saturating_add(u32::try_from(fired).unwrap_or(u32::MAX));
        Ok(fired)
    }

    /// Write the requested save and log files from the current campaign state.
    pub fn finish(&self) -> Result<(Option<PathBuf>, Option<PathBuf>), RunError> {
        let mut saved = None;
        if let Some(path) = &self.save {
            save_to_file(&self.campaign, path).map_err(RunError::Save)?;
            saved = Some(path.clone());
        }
        let mut logged = None;
        if let Some(path) = &self.log {
            write_log_file(&self.campaign, path).map_err(RunError::Log)?;
            logged = Some(path.clone());
        }
        Ok((saved, logged))
    }
}

/// Combine optional realm perspective with the viewer's explicit language
/// preferences.  The realm's language comes first; an unknown realm is an
/// error rather than silently ignored.
/// Set the clock, dispatch due events and run one tick hook.  The scenario
/// runner and the checker probe share this order.
pub(crate) fn step_tick(
    engine: &ScriptEngine,
    campaign: &mut Campaign,
    tick: u32,
) -> Result<usize, ScriptError> {
    campaign.set_tick(tick);
    let fired = engine.dispatch_events(campaign, tick)?;
    engine.run_tick(campaign, tick)?;
    Ok(fired)
}

fn resolve_viewer(campaign: &Campaign, options: &RunOptions) -> Result<Viewer, RunError> {
    let mut languages: Vec<String> = Vec::new();
    if let Some(realm_key) = &options.viewer_realm {
        let realm = campaign
            .realm_by_key(realm_key)
            .ok_or_else(|| RunError::ViewerRealm(realm_key.clone()))?;
        if let Some(language) = realm.language.as_deref() {
            languages.push(language.to_owned());
        }
    }
    languages.extend(options.languages.iter().cloned());
    Ok(Viewer::new(languages))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::map::{Point, ProvinceDraft, ProvinceKind};

    fn tiny_campaign() -> Campaign {
        let draft = ProvinceDraft::new(
            "a",
            "A",
            ProvinceKind::Land,
            vec![vec![
                Point::new(0, 0),
                Point::new(10, 0),
                Point::new(10, 10),
                Point::new(0, 10),
            ]],
        );
        Campaign::new(Map::from_provinces("Tiny", 10, 10, vec![draft]).unwrap())
    }

    #[test]
    fn resolves_viewer_languages_with_realm_perspective() {
        let mut campaign = tiny_campaign();
        campaign.set_realm_language("north", "NL_nl").unwrap();

        let mut options = RunOptions {
            languages: vec!["EN".to_owned(), "nl-nl".to_owned()],
            viewer_realm: Some("north".to_owned()),
            ..RunOptions::default()
        };
        let viewer = resolve_viewer(&campaign, &options).unwrap();
        assert_eq!(viewer.languages(), &["nl-nl", "en"]);

        campaign.ensure_realm("silent").unwrap();
        options.viewer_realm = Some("silent".to_owned());
        let viewer = resolve_viewer(&campaign, &options).unwrap();
        assert_eq!(viewer.languages(), &["en", "nl-nl"]);

        options.viewer_realm = Some("missing".to_owned());
        let error = resolve_viewer(&campaign, &options).unwrap_err();
        assert!(error.to_string().contains("viewer realm `missing`"));
    }
}
