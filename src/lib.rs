// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Kortr is a game engine for map-centred grand strategy games.
//!
//! Rust owns the map, the campaign state, file formats and pixels.  GNU Guile
//! Scheme owns the game rules: who owns a province, what a tick does and how
//! realms look.  See `docs/architecture.org` for the design and the renderer
//! fallback plan.

pub mod campaign;
pub mod check;
pub mod log;
pub mod map;
pub mod render;
pub mod save;
mod scanline;
pub mod scenario;
pub mod script;
mod sexp;
pub mod window;

pub use campaign::{Campaign, CampaignError, Realm, RealmId, Rgb, ScheduledEvent};
pub use check::{CheckIssue, CheckReport, KeyProblem, MAX_CHECK_SAMPLES, check_map};
pub use log::{
    Command, CommandLog, LOG_FORMAT_VERSION, LogError, ReplaySummary, apply_log, apply_log_file,
    write_log_file,
};
pub use map::{
    Bounds, Division, EMPTY_PROVINCE_ID, HistoricalEra, LocalizedName, MAX_PROVINCES, Map,
    MapError, Point, Province, ProvinceData, ProvinceDraft, ProvinceHole, ProvinceId, ProvinceKind,
    Viewer, is_valid_key, is_valid_language_tag, normalize_language_tag,
};
pub use render::{
    Frame, FrameError, MapMode, MapRenderer, RenderPlan, RenderTier, RendererHost, RendererRequest,
    SelectedRenderer,
};
pub use save::{SaveError, load_save, load_save_file, save_text, save_to_file};
pub use scenario::{OutputOptions, RunError, RunOptions, RunReport, Scenario, ScenarioSession};
pub use window::{WindowError, WindowOptions, run_window};
