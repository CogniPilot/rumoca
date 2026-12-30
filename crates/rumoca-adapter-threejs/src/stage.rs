//! Map checked material ports to draw resources. The generated parameter order
//! follows the compiler even when a Modelica declaration is reordered.
use anyhow::{Context, Result, ensure};
use minijinja::{Environment, context};
use std::{collections::BTreeMap, fmt::Write};

#[derive(Clone, Copy)]
enum Source {
    Builtin(&'static str),
    Attribute(&'static str),
    Uniform(&'static str),
    EnabledBy(&'static str, &'static str),
    Variant(&'static str),
}

use Source::{Attribute, Builtin, EnabledBy, Uniform, Variant};

struct Pass {
    export: &'static str,
    geometry: &'static str,
    target: &'static str,
    inputs: &'static [(Source, &'static str)],
    outputs: &'static str,
    sampler: Option<&'static str>,
    display: bool,
    log_depth: bool,
}

fn layout(model: &str) -> Option<Pass> {
    Some(match model {
        "HeatRegion" => Pass {
            export: "Jet",
            geometry: "mesh",
            target: "lookup",
            inputs: &[
                (Uniform("eye"), "eyeX eyeY eyeZ"),
                (Builtin("local"), "x y z"),
                (Builtin("gl_FragCoord"), "pixelX pixelY"),
                (Uniform("corner"), "left bottom"),
                (Uniform("extent"), "width height"),
                (Uniform("clock"), "age"),
                (Uniform("power"), "power"),
            ],
            outputs: "u v visible",
            sampler: Some("backdrop"),
            display: false,
            log_depth: true,
        },
        "Flare" => Pass {
            export: "Solar",
            geometry: "screen",
            target: "rgb",
            inputs: &[
                (Builtin("gl_FragCoord"), "px py"),
                (Uniform("extent"), "width height"),
                (Uniform("principal"), "principalX principalY"),
                (EnabledBy("source", "pitch"), "sourceX sourceY pitch"),
                (Uniform("solarSine"), "sunUp"),
                (Builtin("texel"), "r g b"),
            ],
            outputs: "red green blue",
            sampler: Some("solarSample"),
            display: false,
            log_depth: false,
        },
        "WaterHorizon" => Pass {
            export: "WaterHorizon",
            geometry: "far",
            target: "rgba",
            inputs: &[(Uniform("sourceENU"), "_ _ sunUp")],
            outputs: "red green blue opacity",
            sampler: None,
            display: true,
            log_depth: false,
        },
        "ParticleVertex" => Pass {
            export: "ParticleVertex",
            geometry: "billboard",
            target: "offset",
            inputs: &[
                (Builtin("position"), "x y"),
                (Attribute("params"), "layer size _ angle"),
                (Builtin("viewDepth"), "depth"),
                (Builtin("projectionScale"), "projection"),
                (Builtin("uv"), "_ v"),
            ],
            outputs: "right up atlasV",
            sampler: None,
            display: false,
            log_depth: true,
        },
        "ParticleCoverage" => Pass {
            export: "ParticleCoverage",
            geometry: "billboard",
            target: "alpha",
            inputs: &[
                (Builtin("texel"), "_ _ _ alpha"),
                (Builtin("opacity"), "strength"),
            ],
            outputs: "opacity",
            sampler: Some("atlas"),
            display: true,
            log_depth: true,
        },
        _ => return surface_layout(model).or_else(|| light_layout(model)),
    })
}

fn surface_layout(model: &str) -> Option<Pass> {
    let mut pass = Pass {
        export: "BowSheetVertex",
        geometry: "sheet",
        target: "profile",
        inputs: &[
            (Attribute("bank"), "bank"),
            (Uniform("power"), "leftPower rightPower"),
            (Uniform("phase"), "leftPhase rightPhase"),
        ],
        outputs: "strength drift",
        sampler: None,
        display: false,
        log_depth: false,
    };
    match model {
        "BowBank" => return Some(pass),
        "BowPixel" => {
            pass.export = "BowSheetFragment";
            pass.inputs = &[
                (Builtin("coord"), "u v"),
                (Builtin("profile"), "strength drift"),
                (Variant("SLENDER_BOW"), "slender"),
                (Builtin("worldPoint"), "east north up"),
                (Builtin("cameraPosition"), "eyeE eyeN eyeU"),
                (Uniform("sunDir"), "sunE sunN sunU"),
                (Uniform("storm"), "storm"),
                (Builtin("dx"), "dxE dxN dxU"),
                (Builtin("dy"), "dyE dyN dyU"),
            ];
        }
        "ParcelVertex" => {
            return Some(Pass {
                export: "VesselSprayVertex",
                geometry: "ribbon",
                target: "exposure",
                inputs: &[
                    (Builtin("position"), "x y"),
                    (Attribute("origin"), "originE originN originU birth"),
                    (Attribute("launch"), "launchE launchN launchU radius"),
                    (Attribute("water"), "level exposure"),
                    (Uniform("clock"), "clock_s"),
                    (Variant("BOW_DROPLETS"), "bow"),
                    (Uniform("pixels"), "pixels"),
                    (Builtin("projectionMatrix[1][1]"), "scale"),
                    (Builtin("cameraPosition"), "eyeE eyeN eyeU"),
                    (Uniform("sunDir"), "sunE sunN sunU"),
                    (Uniform("storm"), "storm"),
                    (Builtin("viewMatrix[0]"), "ex ey ez"),
                    (Builtin("viewMatrix[1]"), "nx ny nz"),
                    (Builtin("viewMatrix[2]"), "ux uy uz"),
                    (Builtin("viewMatrix[3]"), "tx ty tz"),
                ],
                outputs: "right up depth visible alpha red green blue mist",
                ..pass
            });
        }
        "ParcelPixel" => {
            pass.export = "VesselSprayFragment";
            pass.geometry = "ribbon";
            pass.inputs = &[
                (Builtin("coord"), "x y"),
                (Builtin("tint"), "lightR lightG lightB alpha"),
                (Builtin("parcel"), "speedE speedN mist"),
                (Builtin("radius"), "radius"),
                (Builtin("footprint"), "pixel"),
                (Variant("BOW_DROPLETS"), "bow"),
            ];
        }
        _ => return None,
    }
    pass.target = "translucent";
    pass.outputs = "red green blue opacity";
    pass.display = true;
    Some(pass)
}

fn light_layout(model: &str) -> Option<Pass> {
    Some(match model {
        "LampProjection" => Pass {
            export: "LampGlareVertex",
            geometry: "instances",
            target: "position",
            inputs: &[
                (Builtin("origin"), "lampX lampY lampZ reach"),
                (Builtin("cameraPosition"), "eyeX eyeY eyeZ"),
                (Builtin("axis"), "beamX beamY beamZ cutoff"),
                (Builtin("light"), "sourceR sourceG sourceB"),
                (Builtin("position"), "cornerX cornerY"),
                (Builtin("view"), "viewX viewY viewZ"),
            ],
            outputs: "red green blue visible distance_m axisCos deltaX deltaY x y z",
            sampler: None,
            display: false,
            log_depth: true,
        },
        "GlarePixel" => Pass {
            export: "LampGlareFragment",
            geometry: "instances",
            target: "rgb",
            inputs: &[
                (Builtin("source"), "distance_m axisCos coneCos"),
                (Uniform("sun"), "_ _ solarSine"),
                (Builtin("delta"), "deltaX deltaY"),
                (Builtin("tint"), "tintR tintG tintB"),
            ],
            outputs: "red green blue",
            sampler: None,
            display: true,
            log_depth: true,
        },
        "AirfieldVertex" => Pass {
            export: "AirfieldVertex",
            geometry: "point",
            target: "size",
            inputs: &[
                (Builtin("view"), "eyeX eyeY eyeZ"),
                (Builtin("cameraPosition"), "cameraX _ cameraZ"),
                (Builtin("position"), "x _ z"),
                (Attribute("lamp"), "axisX axisZ power circuit"),
                (Uniform("seconds"), "seconds"),
                (Uniform("sunHeight"), "sunHeight"),
                (Uniform("visibility"), "visibility"),
                (Uniform("pixels"), "pixels"),
                (Builtin("gl_Position"), "_ _ clipZ clipW"),
            ],
            outputs: "depth diameter radiance",
            sampler: None,
            display: false,
            log_depth: true,
        },
        "AirfieldFragment" => Pass {
            export: "AirfieldFragment",
            geometry: "point",
            target: "masked",
            inputs: &[
                (Builtin("gl_PointCoord"), "u v"),
                (Builtin("vertexColor"), "tintR tintG tintB radiance"),
            ],
            outputs: "red green blue coverage",
            sampler: None,
            display: true,
            log_depth: true,
        },
        "CruiserLight" => Pass {
            export: "CruiserLight",
            geometry: "mapped",
            target: "masked",
            inputs: &[
                (Uniform("lensInHull"), "x y z"),
                (Builtin("localPoint"), "endX endY endZ"),
                (Builtin("uvPort"), "_ position"),
            ],
            outputs: "red green blue coverage",
            sampler: None,
            display: false,
            log_depth: false,
        },
        "CruiserShadow" => Pass {
            export: "CruiserShadow",
            geometry: "spot",
            target: "rgb",
            inputs: &[
                (Builtin("spotColor"), "r g b a"),
                (Builtin("spotLight.position"), "x y z"),
                (Builtin("geometryPosition"), "hitX hitY hitZ"),
            ],
            outputs: "red green blue",
            sampler: None,
            display: false,
            log_depth: false,
        },
        _ => return None,
    })
}

struct Bindings<'a> {
    arguments: Vec<String>,
    declarations: Vec<(&'a str, &'a str, &'a str)>,
    enabled: Option<String>,
    variant: Option<&'a str>,
}

impl Pass {
    fn bindings(&self, inputs: &str) -> Result<Bindings<'_>> {
        let mut ports = BTreeMap::new();
        let mut declarations = Vec::new();
        let mut enable_port = None;
        let mut variant = None;
        for &(source, channels) in self.inputs {
            let width = channels.split_whitespace().count();
            ensure!((1..=4).contains(&width), "invalid binding {channels}");
            let ty = ["float", "vec2", "vec3", "vec4"]
                .get(width - 1)
                .context("invalid binding width")?;
            if let EnabledBy(_, gate) = source {
                enable_port = Some(gate);
            }
            let (storage, name) = match source {
                Builtin(name) => (None, name),
                Attribute(name) => (Some("attribute"), name),
                Uniform(name) | EnabledBy(name, _) => (Some("uniform"), name),
                Variant(flag) => {
                    ensure!(width == 1 && variant.is_none(), "expected a single variant");
                    variant = Some(flag);
                    (None, "variantValue")
                }
            };
            if let Some(kind) = storage {
                declarations.push((kind, *ty, name));
            }
            let lanes = if width == 1 {
                [""; 4]
            } else {
                [".x", ".y", ".z", ".w"]
            };
            for (port, suffix) in channels
                .split_whitespace()
                .zip(lanes)
                .filter(|(p, _)| *p != "_")
            {
                ensure!(
                    ports.insert(port, format!("{name}{suffix}")).is_none(),
                    "duplicate input {port}"
                );
            }
        }
        let enabled = enable_port
            .map(|name| ports.get(name).cloned().context("unbound visibility port"))
            .transpose()?;
        let mut arguments = Vec::new();
        for port in inputs.split_whitespace() {
            arguments.push(
                ports
                    .remove(port)
                    .with_context(|| format!("unbound input {port}"))?,
            );
        }
        ensure!(ports.is_empty(), "unknown inputs {ports:?}");
        Ok(Bindings {
            arguments,
            declarations,
            enabled,
            variant,
        })
    }
}

pub(super) fn bind(
    env: &Environment<'_>,
    out: &mut String,
    model: &str,
    inputs: &str,
    outputs: &str,
    function: &str,
) -> Result<()> {
    let Some(pass) = layout(model) else {
        return Ok(());
    };
    ensure!(
        outputs == pass.outputs,
        "expected outputs {}, found {outputs}",
        pass.outputs
    );
    let Bindings {
        arguments,
        declarations,
        enabled,
        variant,
    } = pass.bindings(inputs)?;
    if pass.geometry == "spot" {
        let hook = env.render_str(crate::STAGE, context!(part => "cookie", model, arguments))?;
        writeln!(
            out,
            "export const {}Stage = {};",
            pass.export,
            serde_json::to_string(function)?
        )?;
        writeln!(
            out,
            "export const {}Lookup = {};",
            pass.export,
            serde_json::to_string(&hook)?
        )?;
        return Ok(());
    }
    let vertex_kernel = matches!(
        pass.target,
        "size" | "offset" | "position" | "profile" | "exposure"
    );
    for vertex in [true, false] {
        let pair = matches!(pass.geometry, "screen" | "far" | "mesh" | "mapped");
        if !pair && vertex != vertex_kernel {
            continue;
        }
        let suffix = match (pair, vertex) {
            (true, true) => "Vertex",
            (true, false) => "Fragment",
            _ => "",
        };
        let source = env.render_str(crate::STAGE, context!(
            part => "pass", vertex, enabled, variant, kernel => vertex == vertex_kernel, function, model, arguments, declarations,
            instance_buffer => "lampData", slots => 12, transform => "beamToHull",
            geometry => pass.geometry, target => pass.target, sampler => pass.sampler,
            display => pass.display, log_depth => pass.log_depth,
        ))?;
        writeln!(
            out,
            "export const {}{suffix}Stage = {};",
            pass.export,
            serde_json::to_string(&source)?
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use minijinja::UndefinedBehavior;

    #[test]
    fn ports_follow_the_compiler_and_reject_drift() -> Result<()> {
        let pass = layout("AirfieldFragment").expect("point layout");
        let ports = pass.bindings("tintB u v radiance tintG tintR")?;
        assert_eq!(
            ports.arguments,
            [
                "vertexColor.z",
                "gl_PointCoord.x",
                "gl_PointCoord.y",
                "vertexColor.w",
                "vertexColor.y",
                "vertexColor.x"
            ]
        );
        assert!(pass.bindings("u v tintR tintG tintB").is_err());
        assert!(pass.bindings("u v tintR tintG tintB renamed").is_err());
        assert!(pass.bindings("u v tintR tintG tintB radiance u").is_err());
        let env = Environment::new();
        assert!(
            bind(
                &env,
                &mut String::new(),
                "AirfieldFragment",
                "u v tintR tintG tintB radiance",
                "red green blue",
                ""
            )
            .is_err()
        );
        Ok(())
    }

    #[test]
    fn strict_stage_bindings_use_the_compiled_kernel() -> Result<()> {
        let mut env = Environment::new();
        env.set_undefined_behavior(UndefinedBehavior::Strict);
        env.add_global("SprayRadius", "radiusKernel");
        let mut bundle = String::new();
        for model in [
            "AirfieldVertex",
            "LampProjection",
            "GlarePixel",
            "AirfieldFragment",
            "HeatRegion",
            "Flare",
            "ParticleVertex",
            "ParticleCoverage",
            "WaterHorizon",
            "CruiserLight",
            "CruiserShadow",
            "BowBank",
            "BowPixel",
            "ParcelVertex",
            "ParcelPixel",
        ] {
            let pass = layout(model).expect("draw stage");
            let inputs = pass
                .inputs
                .iter()
                .flat_map(|(_, group)| group.split_whitespace())
                .filter(|port| *port != "_")
                .collect::<Vec<_>>()
                .join(" ");
            bind(
                &env,
                &mut bundle,
                model,
                &inputs,
                pass.outputs,
                "checkedKernel",
            )?;
        }
        assert_eq!(bundle.matches("checkedKernel").count(), 15);
        assert_eq!(bundle.matches("void main()").count(), 18);
        assert!(bundle.contains("earthBowPixel(coord.x,coord.y,profile.x,profile.y,variantValue"));
        assert!(bundle.contains("viewMatrix[3].z"));
        assert!(bundle.contains("earthParcelPixel(coord.x,coord.y,tint.x"));
        assert!(bundle.contains("earthAirfieldVertex(view.x,view.y,view.z"));
        Ok(())
    }
}
