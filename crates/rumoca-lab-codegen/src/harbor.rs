//! Bind the harbor's scalar projections to stock materials and sampled textures.
pub(crate) fn bind(
    session: &mut rumoca_compile::Session,
    path: &str,
    env: &mut minijinja::Environment<'_>,
) -> anyhow::Result<()> {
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
        "TerrainPoint",
        "BedZone",
        "Sediment",
        "RockPlane",
        "DeepBed",
        "BeachSite",
        "PaleSand",
        "Pavement",
        "ShoreBlend",
        "LampRefract",
    ] {
        let package = match name {
            "LampRefract" => "SubmergedLamp",
            _ => "HarborField",
        };
        let model = format!("Rumoca.Rendering.{package}.{name}");
        projection(session, path, env, &model, &format!("harbor{name}"))?;
    }
    Ok(())
}

pub(crate) fn projection(
    session: &mut rumoca_compile::Session,
    path: &str,
    env: &mut minijinja::Environment<'_>,
    model: &str,
    symbol: &str,
) -> anyhow::Result<()> {
    let (plan, inputs, fields) = crate::models::material(session, model, path)?;
    let code = crate::materials::emit(&plan, symbol, &inputs, &fields, false)?;
    rumoca_adapter_threejs::bind_preview(env, symbol, &inputs, &fields, code)
}
