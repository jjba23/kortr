// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Presentation: choosing a renderer tier, registering backends and drawing.
//!
//! `plan` holds the hardware policy, which is independent of any graphics API.
//! [`MapRenderer`] is the contract every backend implements, and
//! [`RendererHost`] is the seam between policy and drawing:
//!
//! 1. A host registers each backend that passed its probe (context creation
//!    and a test frame).
//! 2. [`RendererHost::select`] picks a tier with [`RenderPlan::select`] and
//!    hands the resulting plan to that tier's factory.
//! 3. The caller renders through the returned [`SelectedRenderer`].
//!
//! `Scenario` uses [`RendererHost::built_in`], which registers only the
//! software backend in this milestone.  GPU backends register here later
//! without edits to `Scenario` or the command line.  Unit tests register a
//! stub Compatibility backend to prove the seam, the fallback and quality
//! delivery without needing a GPU.

pub mod frame;
pub mod mode;
pub mod plan;
pub mod software;
pub mod view;

use std::collections::BTreeMap;

use crate::campaign::Campaign;

pub use frame::{Frame, FrameError, MAX_FRAME_PIXELS, MAX_FRAME_SIDE, encode_bmp, write_bmp};
pub use mode::MapMode;
pub use plan::{
    AdapterClass, AntiAliasing, PlanError, Quality, RenderPlan, RenderTier, RendererRequest,
};
pub use software::{Highlights, SoftwareRenderer, render_software, render_software_view};
pub use view::{Camera, MAX_ZOOM};

/// A renderer backend.  A backend draws a campaign into a frame; it never
/// changes campaign state.
pub trait MapRenderer {
    /// The tier this backend implements.
    fn tier(&self) -> RenderTier;

    /// Draw the current campaign into a CPU-readable [`Frame`] at the
    /// requested size and with the requested [`MapMode`].  Backends receive
    /// their [`RenderPlan`] when they are created, so they use the quality
    /// settings chosen for them.  Offscreen export and picking read this
    /// frame regardless of the backend tier.
    fn render(
        &self,
        campaign: &Campaign,
        width: u32,
        height: u32,
        mode: MapMode,
    ) -> Result<Frame, FrameError>;
}

/// Builds a backend for the selected tier after policy has chosen its plan.
pub type RendererFactory = fn(RenderPlan) -> Box<dyn MapRenderer>;

/// The backends a host can offer, together with the adapter class it found.
///
/// Register a tier only after its backend has passed a real probe.  The
/// built-in host registers the software tier on a CPU adapter.
#[derive(Clone)]
pub struct RendererHost {
    adapter: AdapterClass,
    factories: BTreeMap<RenderTier, RendererFactory>,
}

impl RendererHost {
    /// An empty host for `adapter`.  Register the backends that are ready.
    pub fn new(adapter: AdapterClass) -> Self {
        Self {
            adapter,
            factories: BTreeMap::new(),
        }
    }

    /// The host used by `Scenario` and the command line in this milestone.
    pub fn built_in() -> Self {
        let mut host = Self::new(AdapterClass::Cpu);
        host.register(RenderTier::Software, make_software_renderer);
        host
    }

    /// Offer `tier` using `factory`.  Registering a tier twice replaces its
    /// factory.
    pub fn register(&mut self, tier: RenderTier, factory: RendererFactory) -> &mut Self {
        self.factories.insert(tier, factory);
        self
    }

    /// Tiers this host can instantiate, in ascending order.
    pub fn available(&self) -> Vec<RenderTier> {
        self.factories.keys().copied().collect()
    }

    pub fn adapter(&self) -> AdapterClass {
        self.adapter
    }

    /// Choose a tier by policy, then create its backend with the chosen plan.
    ///
    /// `Auto` falls through registered tiers in the ladder order.  An explicit
    /// `Native` request fails when no native backend is registered.  A backend
    /// factory is only called for the tier policy selected.
    pub fn select(&self, request: RendererRequest) -> Result<SelectedRenderer, PlanError> {
        let available = self.available();
        let plan = RenderPlan::select(request, self.adapter, &available)?;
        let factory = self
            .factories
            .get(&plan.tier)
            .ok_or(PlanError { request })?;

        Ok(SelectedRenderer {
            plan,
            renderer: factory(plan),
        })
    }
}

fn make_software_renderer(_plan: RenderPlan) -> Box<dyn MapRenderer> {
    Box::new(SoftwareRenderer)
}

/// The chosen plan and its live backend.
pub struct SelectedRenderer {
    plan: RenderPlan,
    renderer: Box<dyn MapRenderer>,
}

impl SelectedRenderer {
    pub fn plan(&self) -> RenderPlan {
        self.plan
    }

    pub fn tier(&self) -> RenderTier {
        self.renderer.tier()
    }

    pub fn renderer(&self) -> &dyn MapRenderer {
        self.renderer.as_ref()
    }

    pub fn render(
        &self,
        campaign: &Campaign,
        width: u32,
        height: u32,
        mode: MapMode,
    ) -> Result<Frame, FrameError> {
        self.renderer.render(campaign, width, height, mode)
    }
}

#[cfg(test)]
mod tests {
    use std::sync::Mutex;

    use super::*;
    use crate::Rgb;
    use crate::map::{Map, Point, ProvinceDraft, ProvinceKind};

    static SEEN_PLAN: Mutex<Option<RenderPlan>> = Mutex::new(None);

    struct StubCompatibility;

    impl MapRenderer for StubCompatibility {
        fn tier(&self) -> RenderTier {
            RenderTier::Compatibility
        }

        fn render(
            &self,
            _campaign: &Campaign,
            width: u32,
            height: u32,
            _mode: MapMode,
        ) -> Result<Frame, FrameError> {
            Ok(Frame::solid(width, height, Rgb::new(1, 2, 3)))
        }
    }

    fn make_stub(plan: RenderPlan) -> Box<dyn MapRenderer> {
        *SEEN_PLAN.lock().unwrap() = Some(plan);
        Box::new(StubCompatibility)
    }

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
    fn host_selects_a_backend_and_passes_its_quality_plan() {
        let mut host = RendererHost::new(AdapterClass::Integrated);
        host.register(RenderTier::Compatibility, make_stub);

        let selected = host.select(RendererRequest::Auto).unwrap();
        assert_eq!(selected.tier(), RenderTier::Compatibility);
        assert_eq!(selected.plan().tier, RenderTier::Compatibility);
        assert_eq!(selected.plan().quality.id_tile_budget_mb, 16);
        assert!(!selected.plan().quality.post_processing);
        assert_eq!(selected.plan().quality.anti_aliasing, AntiAliasing::Off);

        let frame = selected
            .render(&tiny_campaign(), 4, 3, MapMode::Political)
            .unwrap();
        assert_eq!((frame.width, frame.height), (4, 3));
        assert_eq!(frame.pixel(0, 0), Some(Rgb::new(1, 2, 3)));

        let seen = SEEN_PLAN.lock().unwrap().expect("factory was not called");
        assert_eq!(seen, selected.plan());
    }

    #[test]
    fn compatibility_request_falls_back_to_registered_software() {
        let mut host = RendererHost::new(AdapterClass::Discrete);
        host.register(RenderTier::Software, make_software_renderer);

        let selected = host
            .select(RendererRequest::Compatibility)
            .expect("compatibility should fall back to software");
        assert_eq!(selected.tier(), RenderTier::Software);
        assert_eq!(selected.plan().quality.id_tile_budget_mb, 0);
    }

    #[test]
    fn built_in_host_offers_software_and_refuses_native() {
        let host = RendererHost::built_in();
        assert_eq!(host.available(), vec![RenderTier::Software]);

        let selected = host.select(RendererRequest::Auto).unwrap();
        assert_eq!(selected.tier(), RenderTier::Software);
        assert_eq!(selected.renderer().tier(), RenderTier::Software);

        assert!(host.select(RendererRequest::Native).is_err());
    }
}
