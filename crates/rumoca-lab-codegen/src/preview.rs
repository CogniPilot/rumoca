//! Shared material bindings for standalone previews and Lab scenes.
use crate::{
    Host, Outputs, materials,
    models::{MATERIAL_PLAN, material},
};
use anyhow::{Context, Result};
use rumoca_compile::Session;

pub(super) const STUDIO: &[(&str, &[&str])] = &[
    ("CartonFinish", &["Sheet", "Print", "Ink", "Film", "Seal"]),
    (
        "MovingStudio",
        &[
            "Deck",
            "Paint",
            "Relief",
            "Enamel",
            "Tooth",
            "Gloss",
            "Grid",
            "Reflection",
            "Mirror",
        ],
    ),
    (
        "MovingFloor",
        &[
            "Footprint",
            "Joint",
            "Grout",
            "Tile",
            "Floor",
            "Step",
            "StepShade",
            "Projection",
            "Bands",
            "Blur",
            "Tap",
            "Shadow",
        ],
    ),
];

const CITY: &[(&str, &[&str])] = &[("CityFinish", &["Sky", "Tree", "Pane", "Glass"])];

pub(crate) fn render(session: &mut Session, outputs: &Outputs) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let target = target.to_str().context("non-Unicode material plan")?;
    for (prefix, kernels, file) in [
        ("Studio", STUDIO, "moving-materials"),
        ("City", CITY, "city-materials"),
    ] {
        if outputs.host == Host::Training && prefix != "Studio" {
            continue;
        }
        let mut env = minijinja::Environment::new();
        env.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
        for (package, name) in kernels
            .iter()
            .flat_map(|&(group, names)| names.iter().map(move |&name| (group, name)))
        {
            let class = format!("Rumoca.Rendering.{package}.{prefix}{name}");
            let (plan, inputs, fields) = material(session, &class, target)?;
            let symbol = format!("{}{name}", prefix.to_ascii_lowercase());
            let code = materials::emit(&plan, &symbol, &inputs, &fields, false)?;
            rumoca_adapter_threejs::bind_preview(&mut env, &symbol, &inputs, &fields, code)?;
        }
        let source = if prefix == "Studio" {
            let mut source = rumoca_adapter_threejs::render(&env, "moving-materials.mjs")?;
            studio_controls(session, outputs, &mut source)?;
            source
        } else {
            rumoca_adapter_threejs::city_preview(&env)?
        };
        outputs.write(&format!("packages/lab/viewer/generated/{file}.mjs"), source)?;
    }
    Ok(())
}

fn studio_controls(session: &mut Session, outputs: &Outputs, source: &mut String) -> Result<()> {
    for model in [
        "modelica/Rumoca/GUI/MovingStudio.mo",
        "modelica/packs/RumPakStd/Worlds/MovingCompany/Course.mo",
        "modelica/packs/RumPakStd/Worlds/MovingCompany/ReplayRig.mo",
    ] {
        let path = outputs.root.join(model);
        session.add_document(&path.to_string_lossy(), &std::fs::read_to_string(&path)?)?;
    }
    source.push('\n');
    for (class, binding) in [
        (
            "RumPakStd.Worlds.MovingCompany.Course.Catalog",
            "courseCatalog",
        ),
        (
            "RumPakStd.Worlds.MovingCompany.ReplayRig.Tracks",
            "replayTracks",
        ),
    ] {
        let table = crate::flight::recording_table(session, class)?;
        source.push_str(&format!("export const {binding}=Object.freeze({table});\n"));
    }
    let lanes = ["Lane", "FlightPlan", "Block", "Pickup"]
        .into_iter()
        .map(|name| ("RumPakStd.Worlds.MovingCompany.Course", name));
    let audio = ["Support", "Listen"]
        .into_iter()
        .map(|name| ("RumPakStd.Worlds.MovingCompany.ReplayRig", name));
    let views = [
        "Overview",
        "Robot",
        "Stairs",
        "Head",
        "Hand",
        "Lift",
        "Grip",
        "Handle",
        "Box",
        "Orbit",
        "Viewport",
        "Lens",
        "Grid",
        "Cell",
        "Pick",
        "FleetView",
    ]
    .into_iter()
    .map(|name| ("Rumoca.GUI.MovingStudio", name));
    let geometry = ["CartonPosition", "Tread", "RobotPart"]
        .into_iter()
        .map(|name| ("Rumoca.Rendering.MovingStudio", name));
    crate::gui::control_functions(
        &outputs.root,
        session,
        source,
        views.chain(geometry).chain(lanes).chain(audio),
    )
}
