//! Bind the harbor's scalar projections to stock materials and sampled textures.
use std::collections::BTreeMap;
use std::fmt::Write;

pub(crate) fn render(
    session: &mut rumoca_compile::Session,
    path: &str,
    env: &minijinja::Environment<'_>,
    glsl: &mut String,
) -> anyhow::Result<()> {
    let mut stages = BTreeMap::new();
    for name in [
        "FluxSite",
        "SkinLight",
        "BedShadow",
        "BedFlux",
        "ShoreFluxSite",
        "ShoreFlux",
        "Seagrass",
        "Mote",
        "MoteOpacity",
        "Palm",
        "SwimPose",
        "SwimBlend",
        "MistPoint",
        "MistColor",
        "CurtainColor",
        "BedZone",
        "Sediment",
        "RockPlane",
        "DeepBed",
        "BeachSite",
        "PaleSand",
        "Pavement",
        "ShoreBlend",
        "LampRefract",
        "ReliefNormal",
    ] {
        let package = match name {
            "LampRefract" => "SubmergedLamp",
            "ReliefNormal" => "RasterMaterial",
            _ => "HarborField",
        };
        let model = format!("Rumoca.Rendering.{package}.{name}");
        let (plan, inputs, fields) = crate::models::material(session, &model, path)?;
        let code =
            crate::materials::emit(&plan, &format!("harbor{name}"), &inputs, &fields, false)?;
        stages.insert(name, code);
    }
    let template = rumoca_adapter_threejs::HARBOR;
    let source = env.render_str(template, minijinja::context!(stages))?;
    writeln!(glsl, "{source}")?;
    Ok(())
}
