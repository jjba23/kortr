// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

//! Renderer tiers, the fallback ladder and quality profiles.
//!
//! The policy is deliberately separate from the graphics API.  A windowed
//! host probes adapters, passes the tiers it actually initialised, and gets a
//! plan back.  Kortr 0.1 ships only the software tier, so that is the only tier
//! the host puts in the available list.  The other two are the contracts the
//! GPU backends must meet:
//!
//! | Tier | Typical hardware | What it may do |
//! |------|------------------|----------------|
//! | [`RenderTier::Native`] | discrete GPU, modern integrated GPU | tiled 16-bit province ID map + palette lookups, optional terrain relief, normals, gradient borders, MSAA and post effects |
//! | [`RenderTier::Compatibility`] | old integrated GPU, OpenGL 3.3 / GLES 3.0 | the same ID map + palette lookups, crisp borders, FXAA off, no compute or post effects |
//! | [`RenderTier::Software`] | no usable GPU, safe mode, headless CI | CPU scanline fills, palette lookups and borders into a frame buffer |
//!
//! `auto` tries Native, then Compatibility, then Software.  A host should only
//! put a tier in `available` after it has created its context and drawn a test
//! frame.  An explicit `Native` request never silently becomes Software; an
//! explicit `Compatibility` request may fall back to Software.

use std::fmt;
use std::str::FromStr;

/// One renderer implementation, from the least to the most demanding.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum RenderTier {
    /// CPU rasteriser.  Works with no graphics device at all.
    Software,
    /// OpenGL 3.3 / OpenGL ES 3.0 class renderer: simple shaders, no compute.
    Compatibility,
    /// Vulkan, Metal or Direct3D 12 class renderer: the full quality profile.
    Native,
}

impl RenderTier {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Software => "software",
            Self::Compatibility => "compatibility (OpenGL 3.3 / GLES 3.0)",
            Self::Native => "native (Vulkan / Metal / Direct3D 12)",
        }
    }
}

/// What the user asked for on the command line or in a settings file.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RendererRequest {
    Auto,
    Software,
    Compatibility,
    Native,
}

impl RendererRequest {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Auto => "auto",
            Self::Software => "software",
            Self::Compatibility => "compatibility",
            Self::Native => "native",
        }
    }
}

impl FromStr for RendererRequest {
    type Err = String;

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        match text.to_ascii_lowercase().as_str() {
            "auto" => Ok(Self::Auto),
            "software" | "cpu" => Ok(Self::Software),
            "compatibility" | "gl" | "gles" => Ok(Self::Compatibility),
            "native" | "vulkan" | "metal" | "dx12" => Ok(Self::Native),
            other => Err(format!(
                "unknown renderer `{other}` (use auto, software, compatibility or native)"
            )),
        }
    }
}

/// The class of adapter a host found.  A CPU-only host reports `Cpu`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AdapterClass {
    Cpu,
    Integrated,
    Discrete,
}

/// Anti-aliasing mode in a quality profile.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AntiAliasing {
    Off,
    Fxaa,
    Msaa4,
}

/// Optional visual work for a tier and adapter.
///
/// The baseline every GPU tier must draw is flat fills, province borders and
/// realm borders from a province ID map and lookup tables.  Everything marked
/// `true` or higher than `Off` is an upgrade, never a requirement for the map
/// to be readable or the game to run.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Quality {
    /// Multiplies the presentation resolution before scaling to the window.
    pub render_scale: f32,
    /// Darkens slopes from a height map (hill shading).
    pub terrain_relief: bool,
    /// Normal-mapped terrain lighting.
    pub normal_maps: bool,
    /// Soft, distance-field realm borders instead of one-texel crisp borders.
    pub gradient_borders: bool,
    pub anti_aliasing: AntiAliasing,
    /// Bloom and colour grading over the finished map.
    pub post_processing: bool,
    /// Upper bound for province ID tiles held in GPU memory.
    pub id_tile_budget_mb: u32,
}

impl Quality {
    /// The quality profile for a tier and adapter.
    pub const fn for_tier(tier: RenderTier, adapter: AdapterClass) -> Self {
        match (tier, adapter) {
            (RenderTier::Software, _) => Self {
                render_scale: 1.0,
                terrain_relief: false,
                normal_maps: false,
                gradient_borders: false,
                anti_aliasing: AntiAliasing::Off,
                post_processing: false,
                id_tile_budget_mb: 0,
            },
            (RenderTier::Compatibility, _) => Self {
                render_scale: 1.0,
                terrain_relief: false,
                normal_maps: false,
                gradient_borders: false,
                anti_aliasing: AntiAliasing::Off,
                post_processing: false,
                id_tile_budget_mb: 16,
            },
            (RenderTier::Native, AdapterClass::Discrete) => Self {
                render_scale: 1.0,
                terrain_relief: true,
                normal_maps: true,
                gradient_borders: true,
                anti_aliasing: AntiAliasing::Msaa4,
                post_processing: true,
                id_tile_budget_mb: 128,
            },
            (RenderTier::Native, AdapterClass::Integrated | AdapterClass::Cpu) => Self {
                render_scale: 1.0,
                terrain_relief: false,
                normal_maps: false,
                gradient_borders: false,
                anti_aliasing: AntiAliasing::Fxaa,
                post_processing: false,
                id_tile_budget_mb: 32,
            },
        }
    }
}

/// A tier and the quality settings it should use.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct RenderPlan {
    pub tier: RenderTier,
    pub quality: Quality,
}

/// No renderer on the request's ladder could be selected.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlanError {
    pub request: RendererRequest,
}

impl fmt::Display for PlanError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.request {
            RendererRequest::Native => formatter.write_str(
                "native renderer was requested, but no native backend is available in this build",
            ),
            other => write!(
                formatter,
                "{} renderer was requested, but no renderer on its fallback ladder is available",
                other.name()
            ),
        }
    }
}

impl std::error::Error for PlanError {}

impl RenderPlan {
    /// Walk the request's fallback ladder and return the first tier that the
    /// host says it has initialised.
    ///
    /// * `Auto`: Native, Compatibility, Software.
    /// * `Native`: Native only.  Asking for the best tier must not hide a
    ///   missing backend behind a silent downgrade.
    /// * `Compatibility`: Compatibility, Software.
    /// * `Software`: Software only.
    ///
    /// `available` must contain only tiers that passed a real context and test
    /// frame.  Order does not matter; the ladder decides.
    pub fn select(
        request: RendererRequest,
        adapter: AdapterClass,
        available: &[RenderTier],
    ) -> Result<Self, PlanError> {
        let ladder: &[RenderTier] = match request {
            RendererRequest::Auto => &[
                RenderTier::Native,
                RenderTier::Compatibility,
                RenderTier::Software,
            ],
            RendererRequest::Native => &[RenderTier::Native],
            RendererRequest::Compatibility => &[RenderTier::Compatibility, RenderTier::Software],
            RendererRequest::Software => &[RenderTier::Software],
        };

        let tier = ladder
            .iter()
            .copied()
            .find(|tier| available.contains(tier))
            .ok_or(PlanError { request })?;

        Ok(Self {
            tier,
            quality: Quality::for_tier(tier, adapter),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn auto_walks_the_ladder_in_order() {
        let any_adapter = AdapterClass::Discrete;

        let all = [
            RenderTier::Software,
            RenderTier::Compatibility,
            RenderTier::Native,
        ];
        assert_eq!(
            RenderPlan::select(RendererRequest::Auto, any_adapter, &all)
                .unwrap()
                .tier,
            RenderTier::Native
        );

        assert_eq!(
            RenderPlan::select(
                RendererRequest::Auto,
                any_adapter,
                &[RenderTier::Software, RenderTier::Compatibility]
            )
            .unwrap()
            .tier,
            RenderTier::Compatibility
        );

        assert_eq!(
            RenderPlan::select(RendererRequest::Auto, any_adapter, &[RenderTier::Software])
                .unwrap()
                .tier,
            RenderTier::Software
        );
    }

    #[test]
    fn auto_never_fails_when_software_is_available() {
        let plan = RenderPlan::select(
            RendererRequest::Auto,
            AdapterClass::Cpu,
            &[RenderTier::Software],
        )
        .unwrap();
        assert_eq!(plan.tier, RenderTier::Software);
        assert!(!plan.quality.terrain_relief);
        assert!(!plan.quality.post_processing);
        assert_eq!(plan.quality.id_tile_budget_mb, 0);
    }

    #[test]
    fn explicit_requests_keep_their_promises() {
        let plan = RenderPlan::select(
            RendererRequest::Native,
            AdapterClass::Discrete,
            &[RenderTier::Software],
        );
        assert_eq!(
            plan,
            Err(PlanError {
                request: RendererRequest::Native
            })
        );

        let plan = RenderPlan::select(
            RendererRequest::Compatibility,
            AdapterClass::Integrated,
            &[RenderTier::Software],
        )
        .unwrap();
        assert_eq!(plan.tier, RenderTier::Software);

        let plan = RenderPlan::select(
            RendererRequest::Software,
            AdapterClass::Discrete,
            &[RenderTier::Native, RenderTier::Software],
        )
        .unwrap();
        assert_eq!(plan.tier, RenderTier::Software);
    }

    #[test]
    fn good_gpus_get_more_work_and_integrated_gpus_stay_light() {
        let discrete = Quality::for_tier(RenderTier::Native, AdapterClass::Discrete);
        assert!(discrete.terrain_relief);
        assert!(discrete.normal_maps);
        assert!(discrete.gradient_borders);
        assert!(discrete.post_processing);
        assert_eq!(discrete.anti_aliasing, AntiAliasing::Msaa4);
        assert_eq!(discrete.id_tile_budget_mb, 128);

        let integrated = Quality::for_tier(RenderTier::Native, AdapterClass::Integrated);
        assert!(!integrated.terrain_relief);
        assert!(!integrated.normal_maps);
        assert!(!integrated.gradient_borders);
        assert!(!integrated.post_processing);
        assert_eq!(integrated.anti_aliasing, AntiAliasing::Fxaa);
        assert_eq!(integrated.id_tile_budget_mb, 32);

        let compatibility = Quality::for_tier(RenderTier::Compatibility, AdapterClass::Discrete);
        assert_eq!(compatibility.id_tile_budget_mb, 16);
        assert_eq!(compatibility.anti_aliasing, AntiAliasing::Off);
    }

    #[test]
    fn request_names_parse() {
        assert_eq!("auto".parse(), Ok(RendererRequest::Auto));
        assert_eq!("Vulkan".parse(), Ok(RendererRequest::Native));
        assert_eq!("gles".parse(), Ok(RendererRequest::Compatibility));
        assert!("metal-ish".parse::<RendererRequest>().is_err());
    }
}
