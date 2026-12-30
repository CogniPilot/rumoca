//! Shared material bindings for standalone previews and Lab scenes.
use crate::{
    Host, Outputs, materials,
    models::{MATERIAL_PLAN, material},
};
use anyhow::{Context, Result};
use rumoca_compile::Session;

pub(super) const STUDIO: &[(&str, &[&str])] = &[
    ("CartonFinish", &["Sheet", "Print", "Tape", "Ink", "Film"]),
    (
        "MovingStudio",
        &[
            "Deck",
            "Stock",
            "Paint",
            "Relief",
            "Enamel",
            "Tooth",
            "Gloss",
            "Grid",
            "Reflection",
        ],
    ),
    (
        "MovingFloor",
        &[
            "Footprint",
            "Joint",
            "GridLines",
            "Grout",
            "Tile",
            "Floor",
            "Step",
            "StepShade",
            "Projection",
            "Bands",
            "Blur",
            "Shadow",
        ],
    ),
];

const CITY: &[(&str, &[&str])] = &[(
    "CityFinish",
    &["Sky", "Tree", "Pane", "Room", "Corner", "Glass"],
)];

pub(crate) fn render(session: &mut Session, outputs: &Outputs) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let target = target.to_str().context("non-Unicode material plan")?;
    for (prefix, kernels, template, file) in [
        (
            "Studio",
            STUDIO,
            rumoca_adapter_threejs::MOVING_STOCK,
            "moving-materials",
        ),
        (
            "City",
            CITY,
            rumoca_adapter_threejs::CITY_STOCK,
            "city-materials",
        ),
    ] {
        if outputs.host == Host::Training && prefix != "Studio" {
            continue;
        }
        let mut env = minijinja::Environment::new();
        env.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
        for &(package, kernels) in kernels {
            for &name in kernels {
                let class = format!("Rumoca.Rendering.{package}.{prefix}{name}");
                let (plan, inputs, fields) = material(session, &class, target)?;
                let code = materials::emit(
                    &plan,
                    &format!("{}{name}", prefix.to_ascii_lowercase()),
                    &inputs,
                    &fields,
                    false,
                )?;
                env.add_global(name, code);
            }
        }
        let mut source = env.render_str(template, minijinja::context!())?;
        if prefix == "Studio" {
            studio_controls(session, outputs, &mut source)?;
        }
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
