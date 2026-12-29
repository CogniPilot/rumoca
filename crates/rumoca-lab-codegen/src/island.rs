//! Project harbor surveys, navigation, contact and island finishes.
use crate::{materials, models::material, water_ops::survey};
use anyhow::{Context, Result, ensure};
use rumoca_compile::Session;
use std::fmt::Write;

pub(crate) fn load_walkway(session: &mut Session, repo: &std::path::Path) -> Result<()> {
    let library = repo.join("modelica/Rumoca");
    let pack = repo.join("modelica/packs/RumPakStd");
    for file in [
        "Collision/package.mo",
        "Marine/Sailing/Shore.mo",
        "Marine/Harbor/Bathymetry.mo",
    ] {
        crate::models::load(session, &library.join(file))?;
    }
    crate::models::load(session, &pack.join("Entities/Microduck/ObstacleContact.mo"))?;
    let harbor = pack.join("Worlds/Ocean/Harbor");
    for name in [
        "StartSites",
        "Walkway",
        "WalkingSurface",
        "BeachTowel",
        "Cavern",
        "Swash",
        "IslandContact",
        "WreckPassage",
        "KeeperHouse",
        "KeeperStructure",
        "FishView",
        "FishSweep",
        "SwimmerFrame",
    ] {
        crate::models::load(session, &harbor.join(format!("{name}.mo")))?;
    }
    Ok(())
}

pub(crate) fn controls() -> impl Iterator<Item = (String, String)> {
    [
        ("Walkway", "walkway", "Plan Path Anchor Footing Exit Stair Ramp Access Patch Flight Chord Plank Door"),
        ("WalkingSurface", "walking", "Roof Footprint Berth Segment Section Closest Probe Start DeckContact Support Fall Equipment World Local Plane Taxi Heading Ground Tangent"),
        ("Cavern", "cave", "Shell Tip Rock Face Column Ceiling Texture Visibility"),
        ("Swash", "swash", "Bank Probe Bracket Sample"),
        ("BeachTowel", "towel", "Layout Origin Vertex Patch Probe Contact"),
        ("IslandContact", "rail", "Layout BoxBounds CapsuleBounds Cell Nearby Relative Capsule Wall Index Guard Edge Curb Solid Clearance Post Bay Point Rope"),
        ("WreckPassage", "wreck", "Lane Segment Near Sample Window Aim Transit Budget Particle"),
        ("KeeperHouse", "keeper", "Layout Stairs Attic Spiral Dormer Chimney Hearth Slab Floor Wall Column Fixture Interior Tread Runner Cloth"),
        ("KeeperStructure", "keeper", "Plate Flight Shell Upright Tier"),
        ("FishView", "fish", "Scope Echo Scale Body Sphere"),
        ("FishSweep", "sweep", "Path Bracket Bisect Probe Floor Earlier Axis Search Advance Grid Patch Visible Clip"),
        ("SwimmerFrame", "swimmer", "Joint Extent Row Bounds Overlap Vertex Relative Sweep WakeFrame WakeRegion WakeRange WakePanel WakeAxes WakeSlope"),
    ]
    .into_iter()
    .flat_map(|(package, prefix, models)| {
        models.split_whitespace().map(move |name| {
            (
                format!("RumPakStd.Worlds.Ocean.Harbor.{package}.{name}"),
                format!("{prefix}{name}"),
            )
        })
    })
}

const KERNELS: &[(&str, &[&str])] = &[
    (
        "IslandFinish",
        &[
            "Colony",
            "Calix",
            "Polyp",
            "Leaf",
            "FlamePosition",
            "FlameColor",
            "Sediment",
            "WreckTint",
            "WreckGrain",
            "WreckSlope",
        ],
    ),
    (
        "PierView",
        &["PierDeck", "PierPiles", "PierCrest", "Fender"],
    ),
];

pub(crate) fn render(
    session: &mut Session,
    path: &str,
    env: &mut minijinja::Environment<'_>,
    glsl: &mut String,
) -> Result<()> {
    for &(package, kernels) in KERNELS {
        for &name in kernels {
            let class = format!("Rumoca.Rendering.{package}.Reef{name}");
            let (plan, inputs, fields) = material(session, &class, path)?;
            let code = materials::emit(&plan, &format!("reef{name}"), &inputs, &fields, false)?;
            env.add_global(format!("Reef{name}"), code);
        }
    }
    let template = rumoca_adapter_threejs::ISLAND;
    let source = env.render_str(template, minijinja::context!())?;
    writeln!(glsl, "{source}")?;
    Ok(())
}

pub(crate) fn pier_layout(session: &mut Session, projections: &mut String) -> Result<()> {
    let flat = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(
            "Rumoca.Rendering.PierView.Survey",
        )
        .map_err(anyhow::Error::msg)?;
    let waterplane = survey::<2>(&flat, "waterplane").context("landing samples")?;
    let decks = survey::<5>(&flat, "decks").context("deck panels")?;
    let posts = survey::<4>(&flat, "posts").context("jetty piles")?;
    let binding = |name: &str| {
        flat.variables
            .get(&rumoca_core::VarName::new(name))
            .and_then(|v| v.binding.as_ref())
            .with_context(|| format!("missing pier {name}"))
    };
    let gangway = crate::ground_lights::survey_row::<4>(binding("gangway")?).context("gangway")?;
    let fenders = crate::ground_lights::survey_row::<6>(binding("fenders")?).context("fenders")?;
    ensure!(
        waterplane.len() == 3 && decks.len() == 2 && posts.len() == 2,
        "incomplete pier survey"
    );
    let layout = serde_json::json!({
        "waterplane":waterplane,"decks":decks,"posts":posts,"gangway":gangway,"fenders":fenders
    });
    writeln!(projections, "export const pierLayout = {layout};")?;
    Ok(())
}
