//! Optional mesh authoring tools consume these projections outside the player.
use crate::{Outputs, flight, materials, models};
use anyhow::{Context, Result};
use rumoca_compile::Session;
use std::fmt::Write;

pub(super) fn render(outputs: &Outputs) -> Result<()> {
    let mut session = Session::default();
    project(
        &mut session,
        outputs,
        "RumPakStd.SwimmerRigs",
        &["Humpback", "GreatWhite", "MantaRay"],
        &["Joint", "SpineSkin", "DiscSkin"],
        "swimmers",
    )?;
    project(
        &mut session,
        outputs,
        "RumPakStd.Entities.HerringGull.Visual",
        &["Rig", "Plumage"],
        &[
            "Skin",
            "Contour",
            "Wing",
            "Vane",
            "Bill",
            "Eye",
            "Leg",
            "Digit",
            "Web",
            "SurfaceNormal",
        ],
        "gull",
    )?;
    for world in ["City", "CoastalDrive"] {
        models::load(
            &mut session,
            &outputs
                .root
                .join(format!("modelica/packs/RumPakStd/Worlds/{world}/Layout.mo")),
        )?;
    }
    project(
        &mut session,
        outputs,
        "RumPakStd.Worlds.City.Fixtures",
        &["Stair", "Hardware", "Surfaces"],
        &[
            "District",
            "Tread",
            "Rail",
            "Flight",
            "Rotation",
            "Junction",
            "Sign",
            "Signal",
            "Street",
            "Beam",
            "Approach",
            "Divider",
            "Block",
            "Facade",
            "Frontage",
            "Storefront",
            "SideWindow",
            "Furniture",
            "Tree",
            "Planting",
        ],
        "city",
    )?;
    project(
        &mut session,
        outputs,
        "RumPakStd.Worlds.CoastalDrive.Scenery",
        &["SurfMesh"],
        &[
            "Palm",
            "Stem",
            "Frond",
            "Leaf",
            "Blade",
            "District",
            "Buildings",
            "Window",
            "Plots",
            "Parcel",
            "Clearance",
            "Cottage",
            "Soil",
            "SurfaceTile",
            "Boundary",
            "Shoreline",
            "SurfExtent",
            "Footprint",
            "RoadPlan",
            "RoadFrame",
            "RoadKnot",
            "RoadPoint",
            "RoadChord",
            "RoadStrip",
        ],
        "coastal",
    )
}

fn project(
    session: &mut Session,
    outputs: &Outputs,
    package: &str,
    tables: &[&str],
    models: &[&str],
    name: &str,
) -> Result<()> {
    let file = format!("modelica/packs/{}.mo", package.replace('.', "/"));
    models::load(session, &outputs.root.join(file))?;
    let target = outputs.root.join(models::MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    let mut source = format!("// Generated from {package} by Rumoca.\n");
    materials::browser_intrinsics(&mut source);
    for table in tables {
        let data = flight::recording_table(session, &format!("{package}.{table}"))?;
        writeln!(source, "export const {table} = Object.freeze({data});")?;
    }
    for model in models {
        let class = format!("{package}.{model}");
        let (plan, inputs, fields) = models::material(session, &class, path)?;
        flight::function(&mut source, &plan, model, &inputs, &fields)?;
    }
    outputs.write(
        &format!("packages/lab/authoring/generated/{name}.mjs"),
        source,
    )
}
