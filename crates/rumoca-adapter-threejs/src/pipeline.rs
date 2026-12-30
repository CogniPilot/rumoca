//! Resource order for passes that sample other fields between Modelica calls.
use anyhow::{Context, Result, ensure};
use minijinja::{Environment, Value, context};
use std::fmt::Write;

pub(super) fn kernel(env: &Environment<'_>, name: &str) -> Result<Value> {
    env.globals()
        .find(|(key, _)| *key == name)
        .map(|(_, code)| code)
        .with_context(|| format!("missing material {name}"))
}

fn kernels(env: &Environment<'_>, names: &[&str]) -> Result<Vec<Value>> {
    names.iter().map(|name| kernel(env, name)).collect()
}

// A source is a named resource or a vector channel selection. Expand vector
// channels for the scalar ABI. Texture and derivative operations take vectors.
fn channels(sources: &[&str]) -> Result<Vec<String>> {
    let mut ports = Vec::new();
    for source in sources {
        // Read a shader identifier, followed by at most one vector swizzle.
        let width = source
            .bytes()
            .take_while(|c| c.is_ascii_alphanumeric() || *c == b'_')
            .count();
        let (name, suffix) = source.split_at(width);
        ensure!(name.starts_with(char::is_alphabetic), "invalid port {name}");
        let lanes = match suffix {
            "" => "",
            _ => suffix
                .strip_prefix('.')
                .filter(|lanes| (1..=4).contains(&lanes.len()))
                .filter(|lanes| lanes.chars().all(|c| "xyzwrgba".contains(c)))
                .with_context(|| format!("invalid channel selection {source}"))?,
        };
        if lanes.is_empty() {
            ports.push(name.to_owned());
        } else {
            ports.extend(lanes.chars().map(|c| format!("{name}.{c}")));
        }
    }
    Ok(ports)
}

fn call(output: &str, function: &str, sources: &[&str]) -> Result<Value> {
    Ok(context!(output, function, inputs => channels(sources)?, width => 4))
}

fn sample(output: &str, width: u8, function: &str, coordinate: &str) -> Value {
    context!(output, function, inputs => [coordinate], width)
}

/// Specialize the terrain draws before shipping them. Each stage includes only
/// the checked functions that read its own attributes and texture resources.
pub fn terrain_programs(env: &Environment<'_>) -> Result<serde_json::Value> {
    let mut programs = serde_json::Map::new();
    for (name, shape, position, pixel) in [
        ("sky", "dome", None, "ShoreSky"),
        ("ground", "mesh", None, "ShoreSand"),
        ("water", "grid", Some("ShoreSurface"), "ShoreSea"),
        ("spray", "drops", Some("ShoreSurface"), "ShoreDisc"),
        ("breaker", "profile", Some("ShoreCrest"), "ShoreCover"),
        ("wash", "profile", Some("ShoreWash"), "ShoreCover"),
    ] {
        let mut pair = serde_json::Map::new();
        for (key, vertex) in [("vertexShader", true), ("fragmentShader", false)] {
            let survey = if vertex {
                position.is_some()
            } else {
                matches!(shape, "mesh" | "grid")
            };
            let motion = position == Some("ShoreCrest");
            let mut names = Vec::new();
            if survey {
                names.extend(["ShoreIndex", "ShoreLine"]);
            }
            names.extend(if vertex { position } else { Some(pixel) });
            if vertex && matches!(shape, "grid" | "profile") {
                names.push("ShoreCoordinate");
            }
            match (vertex, shape) {
                (true, "profile") if motion => names.extend(["ShorePacket", "ShoreMotion"]),
                (true, "drops") => names.extend(["ShoreLaunch", "ShoreDiameter"]),
                (false, "grid") => names.extend(["ShoreEye", "ShoreStencil"]),
                (false, "mesh" | "profile" | "drops") => names.push("ShoreEye"),
                _ => {}
            }
            let functions = kernels(env, &names)?;
            let source = env
                .render_str(
                    crate::STAGE,
                    context!(
                        part => "terrain", vertex, shape, survey, motion, position, pixel, functions
                    ),
                )
                .with_context(|| format!("binding {name} {key}"))?;
            pair.insert(key.into(), source.into());
        }
        programs.insert(name.into(), pair.into());
    }
    Ok(programs.into())
}

/// Bind the two camera images to the same water field used to draw the surface.
pub fn bind_waterline(env: &Environment<'_>, out: &mut String) -> Result<()> {
    let functions = kernels(env, &["PortIntersection", "PortMeniscus", "PortPixel"])?;
    let uniforms = [
        ("sampler2D", "air"),
        ("sampler2D", "sea"),
        ("vec3", "positionEye"),
        ("vec3", "forward"),
        ("vec3", "right"),
        ("vec3", "up"),
        ("float", "aspect"),
        ("float", "slope"),
        ("float", "nearPlane"),
        ("vec4", "cameraPort"),
    ];
    let operations = [
        call(
            "port",
            "earthPortIntersection",
            &[
                "tc.xy",
                "slope",
                "aspect",
                "nearPlane",
                "positionEye.xyz",
                "forward.xyz",
                "right.xyz",
                "up.xyz",
                "cameraPort.xyzw",
            ],
        )?,
        sample("swellHeight", 1, "heightAt", "port.xy"),
        sample("chopHeight", 1, "shortWaveHeight", "port.xy"),
        call(
            "edge",
            "earthPortMeniscus",
            &["tc.xy", "port.z", "swellHeight", "chopHeight"],
        )?,
        context!(output=>"wet",width=>4,function=>"texture2D",inputs=>["sea","edge.xy"]),
        context!(output=>"dry",width=>4,function=>"texture2D",inputs=>["air","edge.xy"]),
        sample("widthPx", 1, "fwidth", "edge.z"),
        call(
            "result",
            "earthPortPixel",
            &["wet.rgb", "dry.rgb", "edge.zw", "widthPx"],
        )?,
    ];
    for (suffix, vertex) in [("Vertex", true), ("Fragment", false)] {
        let source = env.render_str(
            crate::STAGE,
            context!(
                part=>"pass", geometry=>"quad", vertex, kernel=>false, log_depth=>false,
                display=>true, tonemap=>true, uniforms, functions, operations,
            ),
        )?;
        writeln!(
            out,
            "export const Waterline{suffix}Stage = {};",
            serde_json::to_string(&source)?
        )?;
    }
    Ok(())
}

fn sky_samples() -> Result<Vec<Value>> {
    Ok(vec![
        call(
            "alignment",
            "evSkyAlignment",
            &["direction.xyz", "sunDir.xyz", "moonDir.xyz"],
        )?,
        call(
            "site",
            "evVeilPoint",
            &["direction.xyz", "cloudTravel.xy", "layers.z", "alignment.w"],
        )?,
        context!(enabled => "site.w", sampler => "vaporAt",
            taps => [("lunar","direction",10), ("broad","site",0), ("medium","site",11),
                ("small","site",12), ("fine","site",6)]),
        call(
            "skyColor",
            "evSkyRadiance",
            &[
                "direction.z",
                "sunDir.z",
                "alignment.xyzw",
                "layers.z",
                "lunar",
                "broad",
                "medium",
                "small",
                "fine",
            ],
        )?,
    ])
}

/// Render the two channels of the Modelica depth encoder into the camera image.
pub fn depth_image(env: &Environment<'_>, kernel: &str) -> Result<String> {
    let operations = [
        context!(output => "pixel", width => 4, function => "texture2D", inputs => ["depthImage","tc"]),
        context!(output => "result", width => 2, function => "sensorDepthPixel",
            inputs => channels(&["pixel.r", "nearPlane", "farPlane"])?),
    ];
    let uniforms = [
        ("sampler2D", "depthImage"),
        ("float", "nearPlane"),
        ("float", "farPlane"),
    ];
    Ok(env.render_str(crate::STAGE, context!(
        part => "pass", geometry => "quad", vertex => false, kernel => false, log_depth => false,
        display => false, uniforms, functions => [kernel], operations,
    ))?)
}

enum Target {
    Linear,
    Display,
    ToneMapped,
}

/// The atlas stores linear radiance and transmission. Only the dome uses the
/// display transform. The same texture is sampled by reflective surfaces.
pub fn ocean_dome(env: &mut Environment<'_>, out: &mut String) -> Result<()> {
    let functions = kernels(
        env,
        &[
            "AtlasRay",
            "VaporLookup",
            "CloudSample",
            "CloudOctaves",
            "CloudEdge",
            "DropletSite",
            "CloudDetail",
            "IceScatter",
            "FairProbe",
            "FairScatter",
            "FairComposite",
            "StormTransfer",
            "StormResolve",
        ],
    )?;
    let atlas = env.render_str(crate::STAGE, context!(part => "radiance", functions))?;
    env.add_global("radiance", atlas);
    emit_pair(
        env,
        out,
        "OceanMap",
        "quad",
        &["radiance"],
        &[sample("result", 4, "radianceAt", "tc")],
        Target::Linear,
    )?;
    emit_pair(
        env,
        out,
        "OceanDome",
        "mesh",
        &["SkyLookup", "Astronomy", "DomeStars"],
        &[
            sample("direction", 3, "normalize", "local"),
            sample("sky", 4, "sunlitSky", "direction"),
            sample("stars", 3, "nightSky", "direction"),
            call("result", "earthDomeStars", &["sky.rgba", "stars.rgb"])?,
        ],
        Target::ToneMapped,
    )
}

pub(super) fn emit(env: &Environment<'_>, glsl: &mut String) -> Result<()> {
    emit_pair(
        env,
        glsl,
        "CloudCapture",
        "quad",
        &["CloudView"],
        &[sample("result", 2, "shadowCapture", "tc")],
        Target::Linear,
    )?;
    emit_pair(
        env,
        glsl,
        "CloudIntegrate",
        "view",
        &["CloudView"],
        &[
            sample("direction", 3, "normalize", "sight"),
            sample("result", 4, "banks", "direction"),
        ],
        Target::Linear,
    )?;
    emit_pair(
        env,
        glsl,
        "CloudLayer",
        "volume",
        &["volumeDepth", "CloudView", "layerKernels"],
        &[],
        Target::Display,
    )?;
    let mut reflection = vec![call("direction", "evReflectionRay", &["tc.xy"])?];
    reflection.extend(sky_samples()?);
    reflection.push(sample("deck", 4, "banks", "direction.xyz"));
    reflection.push(call(
        "result",
        "evReflectionColor",
        &["skyColor.rgba", "deck.rgba"],
    )?);
    emit_pair(
        env,
        glsl,
        "SkyReflection",
        "quad",
        &["CloudView", "domeKernels"],
        &reflection,
        Target::Linear,
    )?;

    reflected_meshes(env, glsl)?;
    let mut dome = vec![call(
        "direction",
        "evDomeRay",
        &["local.xyz", "sunDir.xyz"],
    )?];
    dome.extend(sky_samples()?);
    dome.push(sample("night", 3, "nightSky", "direction.xyz"));
    dome.push(sample("pixel", 1, "fwidth", "direction.w"));
    dome.push(call(
        "result",
        "evDomePixel",
        &[
            "skyColor.rgba",
            "night.rgb",
            "direction.w",
            "pixel",
            "sunDir.z",
            "eye.z",
            "direction.z",
            "opticalRange",
        ],
    )?);
    emit_pair(
        env,
        glsl,
        "SkyDome",
        "mesh",
        &["CloudView", "domeKernels", "Astronomy"],
        &dome,
        Target::Display,
    )
}

fn reflected_meshes(env: &Environment<'_>, out: &mut String) -> Result<()> {
    for (name, projection, material, groups) in [
        (
            "River",
            "RiverView",
            "RiverTint",
            &["RiverView", "RiverTint", "CloudView"][..],
        ),
        (
            "SurveyWater",
            "SurveyWaterView",
            "WaterPixel",
            &["SurveyWaterView", "WaterPixel"][..],
        ),
    ] {
        let functions = kernels(env, groups)?;
        let atmosphere = name == "River";
        for (suffix, vertex) in [("Vertex", true), ("Fragment", false)] {
            let source = env.render_str(
                crate::STAGE,
                context!(
                    part=>"pass", geometry=>"world", vertex, kernel=>false, display=>true,
                    functions, log_depth=>atmosphere, atmosphere, projection, material,
                ),
            )?;
            writeln!(
                out,
                "export const {name}{suffix}Stage = {};",
                serde_json::to_string(&source)?
            )?;
        }
    }
    Ok(())
}

fn emit_pair(
    env: &Environment<'_>,
    out: &mut String,
    name: &str,
    geometry: &str,
    groups: &[&str],
    operations: &[Value],
    target: Target,
) -> Result<()> {
    let functions = kernels(env, groups)?;
    let display = !matches!(target, Target::Linear);
    let tonemap = matches!(target, Target::ToneMapped);
    for (suffix, vertex) in [("Vertex", true), ("Fragment", false)] {
        let source = env
            .render_str(
                crate::STAGE,
                context!(
                    part => "pass", geometry, vertex, kernel => false, log_depth => false,
                    display, tonemap, functions, operations,
                ),
            )
            .with_context(|| format!("binding {name}{suffix}"))?;
        writeln!(
            out,
            "export const {name}{suffix}Stage = {};",
            serde_json::to_string(&source)?
        )?;
    }
    Ok(())
}

pub fn bind_instances(env: &Environment<'_>, out: &mut String) -> Result<()> {
    let functions = kernels(
        env,
        &[
            "CruiserNearby",
            "CruiserBracket",
            "CruiserRefine",
            "CruiserWaterContact",
            "CruiserLit",
            "CruiserGlare",
        ],
    )?;
    let uniforms = [
        ("vec4", "cruiserPose", "pose"),
        ("vec2", "cruiserTilt", "tilt"),
        ("vec4", "cruiserAim", "aim"),
    ];
    let coverage = context!(
        name => "cruiserWaterExcluded",
        gate => call("","earthCruiserNearby",&["point.xy","pose.xy"])?,
        start => call("","earthCruiserBracket",&["point.xyz","pose.xyzw","tilt.xy"])?,
        step => call("","earthCruiserRefine",&["point.xyz","pose.xyzw","tilt.xy","state.xyz"])?,
        reduce => call("","earthCruiserWaterContact",&["point.xyz","ray.xyz","pose.xyzw","tilt.xy","state.zw"])?
    );
    let radiance = context!(
        name => "lampScatter",
        gate => call("","earthCruiserLit",&["point.xy","pose.xy","aim.zw","under"])?,
        reduce => call("","earthCruiserGlare",&["point.xyz","pose.xyzw","tilt.xy",
            "aim.xyzw","searchlightPivot.xyz","under","daylight"])?
    );
    let code = env.render_str(
        crate::STAGE,
        context!(part => "instances", functions, uniforms,
        count => "cruiserCount", capacity => 5, origin => "searchlightPivot", coverage, radiance),
    )?;
    writeln!(
        out,
        "export const cruiserHullGLSL = {};",
        serde_json::to_string(&code)?
    )?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_resource_channels_can_be_bound() -> Result<()> {
        assert_eq!(
            channels(&["point.xy", "eye.z"])?,
            ["point.x", "point.y", "eye.z"]
        );
        for invalid in ["dot(p,p)", "a.b*c", "a+3", "a.x.y", "a.", "a.xxxyz", "0.5"] {
            assert!(channels(&[invalid]).is_err());
        }
        Ok(())
    }

    #[test]
    fn sampled_passes_require_all_resources() -> Result<()> {
        let mut env = Environment::new();
        env.set_undefined_behavior(minijinja::UndefinedBehavior::Strict);
        let mut out = String::new();
        assert!(emit(&env, &mut out).is_err());
        for kernel in [
            "CloudView",
            "volumeDepth",
            "layerKernels",
            "RiverView",
            "RiverTint",
            "SurveyWaterView",
            "WaterPixel",
            "domeKernels",
            "Astronomy",
            "CruiserNearby",
            "CruiserBracket",
            "CruiserRefine",
            "CruiserWaterContact",
            "CruiserLit",
            "CruiserGlare",
            "PortIntersection",
            "PortMeniscus",
            "PortPixel",
        ] {
            env.add_global(kernel, kernel);
        }
        env.add_global("bisections", 8);
        emit(&env, &mut out)?;
        bind_instances(&env, &mut out)?;
        bind_waterline(&env, &mut out)?;
        assert_eq!(out.matches("void main()").count(), 16);
        assert!(out.contains("earthPortPixel(wet.r,wet.g,wet.b,dry.r,dry.g,dry.b"));
        assert!(out.contains("evSkyAlignment(direction.x,direction.y,direction.z"));
        assert!(out.contains("earthCruiserRefine("));
        assert!(out.contains("n<8;"));
        Ok(())
    }
}
