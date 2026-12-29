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
pub mod map;
pub mod render;
pub mod scenario;
pub mod script;

pub use campaign::{Campaign, CampaignError, Realm, RealmId, Rgb};
pub use map::{
    Bounds, EMPTY_PROVINCE_ID, MAX_PROVINCES, Map, MapError, Point, Province, ProvinceDraft,
    ProvinceId, ProvinceKind,
};
pub use render::{
    Frame, FrameError, MapRenderer, RenderPlan, RenderTier, RendererHost, RendererRequest,
    SelectedRenderer,
};
pub use scenario::{OutputOptions, RunError, RunOptions, RunReport, Scenario};
