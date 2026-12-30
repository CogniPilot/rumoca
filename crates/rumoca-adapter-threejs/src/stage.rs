//! Map checked material ports to draw resources. The generated parameter order
//! follows the compiler even when a Modelica declaration is reordered.
use crate::pipeline::kernel;
use anyhow::{Context, Result, ensure};
use minijinja::{Environment, context};
use std::{collections::BTreeMap, fmt::Write};

mod film;
mod harbor;
mod optics;
mod studio;
mod water;
pub use harbor::{harbor_materials, marine_materials};
pub use water::{bind_ocean_kernel, ocean_stages};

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
        _ => {
            return surface_layout(model)
                .or_else(|| light_layout(model))
                .or_else(|| point_layout(model))
                .or_else(|| finish_layout(model));
        }
    })
}

fn finish_layout(model: &str) -> Option<Pass> {
    let mut pass = Pass {
        export: "BeaconFragment",
        geometry: "beam",
        target: "rgba",
        inputs: &[
            (Builtin("coord"), "axial side"),
            (Uniform("strength"), "strength"),
        ],
        outputs: "red green blue alpha",
        sampler: None,
        display: false,
        log_depth: false,
    };
    match model {
        "BeaconPaint" => {}
        "BeaconPoint" => {
            pass.export = "BeaconVertex";
            pass.target = "position";
            pass.inputs = &[
                (Builtin("uv"), "u v"),
                (Builtin("modelViewMatrix[3]"), "x y z"),
                (Builtin("0."), "eyeX"),
                (Builtin("0."), "eyeY"),
                (Builtin("0."), "eyeZ"),
                (Builtin("axis"), "axisX axisY axisZ"),
            ];
            pass.outputs = "viewX viewY viewZ axial side";
        }
        "WreckLayer" => {
            pass.export = "WreckFragment";
            pass.geometry = "quad";
            pass.target = "alpha";
            pass.inputs = &[(Uniform("transparency"), "transparency")];
            pass.outputs = "opacity";
            pass.sampler = Some("image");
        }
        "RegulatorBubble" => {
            pass.export = "RegulatorBubble";
            pass.geometry = "material";
            pass.target = "opacity";
            pass.inputs = &[
                (Builtin("diffuseColor"), "_ _ _ opacity"),
                (Builtin("vViewPosition"), "viewX viewY viewZ"),
                (Builtin("normal"), "normalX normalY normalZ"),
            ];
            pass.outputs = "alpha";
        }
        _ => return None,
    }
    Some(pass)
}

fn point_layout(model: &str) -> Option<Pass> {
    let mut pass = Pass {
        export: "BubbleVertex",
        geometry: "point",
        target: "diameter",
        inputs: &[],
        outputs: "pixelSize brightness",
        sampler: None,
        display: false,
        log_depth: true,
    };
    match model {
        "BubblePoint" => {
            pass.inputs = &[
                (Attribute("strength"), "strength"),
                (Builtin("view"), "_ _ viewZ"),
                (Uniform("viewportHeight"), "cssHeight"),
                (Builtin("projectionMatrix[1][1]"), "projection"),
            ]
        }
        "SiltPoint" => {
            pass.export = "SiltVertex";
            pass.inputs = &[
                (Attribute("grain"), "grain"),
                (Builtin("cameraPosition"), "eyeX eyeY eyeZ"),
                (Uniform("surface"), "surface"),
                (Uniform("time"), "clock_s"),
            ];
        }
        "SiltPixel" | "BubblePixel" => {
            pass.export = if model == "SiltPixel" {
                "SiltFragment"
            } else {
                "BubbleFragment"
            };
            pass.target = "masked";
            pass.inputs = &[
                (Builtin("gl_PointCoord"), "u v"),
                (Builtin("vertexColor"), "_ _ _ brightness"),
            ];
            pass.outputs = "red green blue alpha";
        }
        "WindowAlpha" => {
            pass.export = "SubseaWindow";
            pass.geometry = "material";
            pass.target = "opacity";
            pass.inputs = &[
                (Builtin("diffuseColor"), "_ _ _ base"),
                (Builtin("normal"), "nx ny nz"),
                (Builtin("vViewPosition"), "viewX viewY viewZ"),
            ];
            pass.outputs = "alpha";
        }
        _ => return None,
    }
    Some(pass)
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
            target: "cookie",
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
    fn sources(&self) -> impl Iterator<Item = &(Source, &'static str)> {
        const ILLUMINATED_POINT: &[(Source, &str)] = &[
            (Builtin("worldPoint"), "x y z"),
            (Uniform("pixels"), "pixels"),
            (Uniform("ambientLight"), "ambient"),
            (Uniform("leftPosition"), "leftX leftY leftZ"),
            (Uniform("leftAim"), "leftAimX leftAimY leftAimZ"),
            (Uniform("leftBeam"), "leftAngle leftReach"),
            (Uniform("rightPosition"), "rightX rightY rightZ"),
            (Uniform("rightAim"), "rightAimX rightAimY rightAimZ"),
            (Uniform("rightBeam"), "rightAngle rightReach"),
        ];
        let shared = if self.target == "diameter" {
            ILLUMINATED_POINT
        } else {
            &[]
        };
        self.inputs.iter().chain(shared)
    }

    fn bindings(&self, inputs: &str) -> Result<Bindings<'_>> {
        Bindings::new(self.sources(), inputs)
    }
}

impl<'a> Bindings<'a> {
    fn new(
        sources: impl Iterator<Item = &'a (Source, &'static str)>,
        inputs: &str,
    ) -> Result<Self> {
        let mut ports = BTreeMap::new();
        let mut declarations = Vec::new();
        let mut enable_port = None;
        let mut variant = None;
        for &(source, channels) in sources {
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

type Interface = (&'static [(Source, &'static str)], &'static str);

fn basin_interface(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "earthBasinStencil" => (
            &[
                (Builtin("point.x"), "east"),
                (Builtin("-point.z"), "north"),
                (Uniform("origin"), "originE originN"),
                (Uniform("basin"), "period"),
            ],
            "lowE lowN highE highN weightE weightN gain stationU stationV",
        ),
        "earthBasinPoint" => (
            &[
                (Builtin("point.x"), "east"),
                (Builtin("-point.z"), "north"),
                (Builtin("a"), "a0 a1 a2 a3"),
                (Builtin("b"), "b0 b1 b2 b3"),
                (Builtin("c"), "c0 c1 c2 c3"),
                (Builtin("d"), "d0 d1 d2 d3"),
                (Builtin("s.weightE"), "weightE"),
                (Builtin("s.weightN"), "weightN"),
                (Builtin("s.gain"), "gain"),
                (Builtin("row"), "firstHi firstLo lastHi lastLo"),
                (Uniform("heightScale"), "scaleA scaleB"),
                (Uniform("frameMix"), "blend"),
                (Uniform("amp"), "amplitude"),
                (Uniform("wave"), "ke kn omega phase"),
                (Uniform("time"), "clock_s"),
            ],
            "elevation wake",
        ),
        "earthBasinDeck" => (
            &[
                (Builtin("hullPoint"), "x _ z"),
                (Uniform("deckUv"), "x0 z0 scaleX scaleZ"),
            ],
            "u v inside",
        ),
        "earthBasinMirror" => (
            &[
                (Builtin("dx"), "ax ay az"),
                (Builtin("dy"), "bx by bz"),
                (Builtin("surfacePoint"), "x y z"),
                (Uniform("eye"), "eyeX eyeY eyeZ"),
                (Builtin("mirrorMatrix[0]"), "xx yx _ wx"),
                (Builtin("mirrorMatrix[2]"), "xz yz _ wz"),
                (Builtin("mirrorMatrix[3]"), "x0 y0 _ w0"),
                (Uniform("contours"), "contours"),
            ],
            "u v fresnel",
        ),
        "earthBasinWater" => (
            &[
                (Builtin("radiance"), "hallR hallG hallB"),
                (Builtin("projection.z"), "fresnel"),
                (Builtin("float(gl_FrontFacing)"), "front"),
                (Builtin("contours"), "contours"),
                (Builtin("level"), "wake"),
                (Builtin("fwidth(level)"), "pixel"),
                (Builtin("address.z"), "inside"),
                (Builtin("mask"), "deck"),
                (Uniform("deckHeight"), "scale"),
                (Builtin("hullPoint.y"), "water"),
            ],
            "red green blue opacity display",
        ),
        _ => anyhow::bail!("unknown basin projection {symbol}"),
    })
}

fn survey_interface(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "evMastRay" => (
            &[
                (Builtin("tc"), "u v"),
                (Builtin("mode"), "mode"),
                (Builtin("choice"), "selected"),
                (Builtin("att[0]"), "xx yx zx"),
                (Builtin("att[1]"), "xy yy zy"),
                (Builtin("att[2]"), "xz yz zz"),
            ],
            "x y z index panorama",
        ),
        "evMastLookup" => (
            &[
                (Builtin("ray"), "forward port up"),
                (Builtin("camera"), "camera"),
            ],
            "u v weight",
        ),
        "evMastSample" => (
            &[
                (Builtin("sum"), "priorR priorG priorB priorWeight"),
                (Builtin("color"), "r g b"),
                (Builtin("tap.z"), "weight"),
            ],
            "red green blue total",
        ),
        "evPanoramaColor" => (&[(Builtin("sum"), "r g b total")], "red green blue alpha"),
        "evEchoSplat" => (
            &[
                (Builtin("position"), "u v"),
                (Attribute("center"), "centerX centerY centerZ"),
                (Attribute("beam"), "x y z"),
                (Attribute("heading"), "heading"),
                (Builtin("modelViewMatrix[0]"), "xx yx zx"),
                (Builtin("modelViewMatrix[1]"), "xy yy zy"),
                (Builtin("modelViewMatrix[2]"), "xz yz zz"),
                (Builtin("modelViewMatrix[3]"), "x0 y0 z0"),
            ],
            "right up depth along across red green blue",
        ),
        "evEchoPixel" => (
            &[(Builtin("coord"), "u v"), (Builtin("tint"), "r g b")],
            "red green blue alpha",
        ),
        _ => anyhow::bail!("unknown preview projection {symbol}"),
    })
}

// Pass-local resources (including earlier sample results) are already declared
// by the stage. Expand their channels through the same checked input binder.
macro_rules! sample_ports {
    ($fields:literal; $($source:literal => $ports:literal),+ $(,)?) => {
        (&[$((Builtin($source), $ports)),+], $fields)
    };
}
pub(super) use sample_ports;

fn projector_interface(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "earthLampClip" => sample_ports!("x y z"; "tc" => "u v", "depthSample" => "depth"),
        "earthLampSight" => sample_ports!("dx dy dz distance_m"; "surface" => "x y z w"),
        "earthLampSunPath" => sample_ports!(
            "ds jitter count";
            "viewRay.w" => "distance_m", "ray.z" => "rayUp", "seaLevel" => "sea",
            "origin.z" => "eyeUp", "float(shaftSteps)" => "steps", "gl_FragCoord" => "pixelX pixelY"
        ),
        "earthLampSunProbe" => sample_ports!(
            "east north depth distance_m u v receiver inside";
            "origin" => "x y z", "ray" => "dx dy dz", "path" => "ds jitter", "float(i)" => "index",
            "seaLevel" => "sea", "waterRay" => "rayE rayN rayUp",
            "wreckProjection[0]" => "xx yx zx", "wreckProjection[1]" => "xy yy zy",
            "wreckProjection[2]" => "xz yz zz", "wreckProjection[3]" => "x0 y0 z0"
        ),
        "earthLampFluxSite" => sample_ports!(
            "u v mip"; "entry" => "east north", "causticShift" => "shiftX shiftY"
        ),
        "earthLampShaft" => sample_ports!(
            "scatter"; "q.distance_m" => "distance_m", "q.depth" => "depth", "flux" => "flux",
            "q.receiver" => "receiver", "blocker" => "blocker"
        ),
        "earthLampShaftColor" => sample_ports!(
            "red green blue"; "ray" => "dx dy dz", "waterRay" => "waterX waterY waterZ",
            "sunStrength" => "sun", "path.x" => "ds", "scatter" => "scatter"
        ),
        "earthLampEnvelope" => sample_ports!(
            "first last"; "origin" => "x y z", "ray" => "dx dy dz", "viewRay.w" => "distance_m"
        ),
        "earthLampIntegral" => sample_ports!(
            "glow"; "origin" => "x y z", "ray" => "dx dy dz", "span" => "first last",
            "center" => "cx cy cz", "radii" => "rx ry rz", "weight" => "weight", "side" => "side"
        ),
        "earthLampHullColor" => {
            sample_ports!("red green blue"; "glow" => "glow", "frame" => "frame")
        }
        "earthLampFrustum" => sample_ports!(
            "first last"; "origin" => "x y z", "ray" => "dx dy dz", "viewRay.w" => "distance_m",
            "cone" => "slope range_m"
        ),
        "earthLampQuadrature" => sample_ports!(
            "closest width lo hi"; "origin" => "x y z", "ray" => "dx dy dz", "span" => "first last"
        ),
        "earthLampProbe" => sample_ports!(
            "px py pz distance_m weight u v receiver";
            "origin" => "x y z", "ray" => "dx dy dz", "path" => "closest width lo hi",
            "float(i)" => "index", "float(steps)" => "steps", "float(slot)" => "slot",
            "lampProjection[slot]" => "scaleX scaleY scaleZ translateZ"
        ),
        "earthLampScatter" => sample_ports!(
            "red green blue"; "q.px" => "x", "q.py" => "y", "q.pz" => "z", "ray" => "dx dy dz",
            "cone" => "_ range_m cosOuter cosInner", "strength[slot]" => "power",
            "q.receiver" => "receiver", "blocker" => "blocker", "q.distance_m" => "path",
            "q.weight" => "weight", "lampColor[slot]" => "r g b"
        ),
        "earthLampExposure" => sample_ports!(
            "red green blue"; "gl_FragCoord" => "x y", "frame" => "frame", "rgb" => "r g b"
        ),
        _ => anyhow::bail!("unknown projector binding {symbol}"),
    })
}

fn surface_interface(symbol: &str) -> Option<Interface> {
    building_interface(symbol)
        .or_else(|| vegetation_interface(symbol))
        .or_else(|| material_interface(symbol))
}

/// Lit building faces: the city pane, facade finish, window light and room light.
fn building_interface(symbol: &str) -> Option<Interface> {
    Some(match symbol {
        "earthCityPane" => preview_interface("cityPane").ok()?,
        "earthFacadeFinish" => sample_ports!(
            "red green blue"; "vUv" => "u v", "bayDx" => "ux vx", "bayDy" => "uy vy",
            "viewTime" => "seconds", "sun.y" => "sunUp", "lit" => "litR litG litB"
        ),
        "earthWindowLight" => sample_ports!(
            "red green blue";
            "viewTime" => "seconds",
            "site.originX" => "x", "site.originY" => "y", "site.originZ" => "z",
            "distance_m" => "rangeM", "roughnessFactor" => "rough",
            "site.widthM" => "widthM", "site.heightM" => "heightM",
            "texCoord.y" => "v", "site.pixelV" => "pixelV",
            "lit" => "litR litG litB", "texel" => "roomR roomG roomB", "sky" => "skyR skyG skyB",
            "ray.viewCos" => "viewCos", "s.facing" => "lightCos", "ray.elevation" => "reflectedUp",
            "ray.solarCosine" => "reflectedSun", "ray.solarHeight" => "sunUp"
        ),
        "earthRoomLight" => sample_ports!(
            "red green blue"; "point" => "x y z", "n" => "nx ny nz",
            "fixture" => "lightX lightY lightZ radius", "radiance" => "lightR lightG lightB",
            "lamp" => "r g b"
        ),
        "earthRoomGlow" => sample_ports!(
            "red green blue"; "totalEmissiveRadiance" => "r g b", "sourceENU.z" => "sunUp"
        ),
        _ => return None,
    })
}

/// Trees and grass blades: their range, motion and pixel coverage masks.
fn vegetation_interface(symbol: &str) -> Option<Interface> {
    Some(match symbol {
        "earthTreeRange" => sample_ports!(
            "nearTree gain fadeStart fadeEnd"; "treeEye" => "eyeX eyeY eyeZ",
            "instanceMatrix[3]" => "originX originY originZ"
        ),
        "earthTileCoverage" => sample_ports!(
            "keepPixel"; "gl_FragCoord" => "pixelX pixelY", "tileCoverage" => "low high"
        ),
        "earthTreeMask" => sample_ports!(
            "keepPixel"; "gl_FragCoord" => "pixelX pixelY",
            "treeCoverage" => "coverage", "treeDetail" => "detail"
        ),
        "earthBladeMotion" => (
            &[
                (Builtin("treeTime"), "seconds"),
                (Builtin("treeWind"), "windEast windNorth"),
                (Builtin("position"), "x y z"),
                (Builtin("uv"), "rise stiffness"),
                (Builtin("treeEye"), "eyeX eyeY eyeZ"),
                (Uniform("depositState"), "_ pack _ _"),
                (Uniform("seasonState"), "_ _ winter snowline"),
            ],
            "pointX pointY pointZ",
        ),
        "earthTreeMotion" => (
            &[
                (Uniform("treeTime"), "seconds"),
                (Uniform("treeWind"), "windEast windNorth"),
                (Uniform("treeMotion"), "role"),
                (Builtin("position"), "x y z"),
                (Builtin("instanceMatrix[3]"), "originX originY originZ"),
                (Builtin("instanceMatrix[1].y"), "height"),
                (Builtin("instanceMatrix[0]"), "axisXX _ axisXZ"),
                (Builtin("instanceMatrix[2]"), "axisZX _ axisZZ"),
                (Uniform("treeEye"), "eyeX eyeY eyeZ"),
            ],
            "pointX pointZ coverage",
        ),
        _ => return None,
    })
}

/// Surface materials: weather and season cover, local lighting, reflection,
/// finish and emission, and the airframe footprint.
fn material_interface(symbol: &str) -> Option<Interface> {
    Some(match symbol {
        "earthFilmBlend" => sample_ports!(
            "red green blue"; "lit" => "r g b", "finish" => "finishR finishG finishB",
            "s.reflective" => "reflective", "puddle" => "pool"
        ),
        "earthSeasonCover" => sample_ports!(
            "red green blue cover";
            "world" => "x y z", "surfaceClass" => "exposure", "surfaceEvergreen" => "evergreen",
            "diffuseColor" => "r g b", "depositState.y" => "pack",
            "seasonState" => "spring autumn winter snowline"
        ),
        "earthDeposit" => sample_ports!(
            "red green blue roughness metallic normalX normalY normalZ reflection";
            "world" => "x _ z", "pixel" => "pixel", "n" => "nx ny nz",
            "diffuseColor" => "r g b", "roughnessFactor" => "rough", "metalnessFactor" => "metal",
            "surfaceClass" => "exposure", "depositState" => "water _ rain seconds",
            "seasonal.w" => "pack"
        ),
        "earthLocalSurface" => sample_ports!(
            "red green blue baseR baseG baseB viewX viewY viewZ facing sunUp path fill haze reflective";
            "0." => "airOverlay",
            "point" => "x y z", "eye" => "eyeX eyeY eyeZ", "waterLevel" => "tide",
            "float(hasWater)" => "water", "n" => "nx ny nz", "sun" => "sunX sunY sunZ",
            "getShadowMask()" => "visibility", "diffuseColor" => "r g b opacity", "metalnessFactor" => "metal",
            "roughnessFactor" => "rough", "0." => "emission", "viewTime" => "waveTime",
            "separateLighting" => "separateLighting", "opticalRange" => "opticalRange",
            "fabric" => "fabricOpacity fabricHeight", "ink" => "printRed printGreen printBlue printCoverage"
        ),
        "earthReflectionRay" => sample_ports!(
            "rx ry rz viewCos solarCosine lunarCosine elevation solarHeight";
            "s.viewX" => "viewX", "s.viewY" => "viewY", "s.viewZ" => "viewZ",
            "n" => "nx ny nz", "float(gl_FrontFacing)" => "front", "sun" => "sunX sunY sunZ",
            "0." => "upX", "1." => "upY", "0." => "upZ"
        ),
        "earthSurfaceFinish" => sample_ports!(
            "outRed outGreen outBlue outAlpha";
            "s.baseR" => "red", "s.baseG" => "green", "s.baseB" => "blue",
            "lit" => "litRed litGreen litBlue", "sky" => "skyRed skyGreen skyBlue",
            "metalnessFactor" => "metal", "roughnessFactor" => "rough", "diffuseColor.a" => "opacity",
            "ray.viewCos" => "viewCos", "s.facing" => "lightCos", "ray.elevation" => "reflectedUp",
            "ray.solarCosine" => "reflectedSun", "ray.solarHeight" => "sunUp"
        ),
        "earthSurfaceEmission" => sample_ports!(
            "red green blue";
            "lit" => "litR litG litB", "diffuseColor" => "baseR baseG baseB",
            "totalEmissiveRadiance" => "glowR glowG glowB", "lamp" => "lampR lampG lampB",
            "s.path" => "path", "s.fill" => "fill", "s.haze" => "haze"
        ),
        "earthAirframeFootprint" => sample_ports!(
            "u v right left above below visible"; "clipPoint" => "clipX clipY"
        ),
        _ => return None,
    })
}

fn preview_interface(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        name if name.starts_with("harbor") || name.starts_with("reef") => {
            return harbor::interface(name);
        }
        name if name.starts_with("studio") => return studio::interface(name),
        name if name.starts_with("earthGrid") => return tile_interface(name),
        name if name.starts_with("earthLamp") => return projector_interface(name),
        name if name.starts_with("earthBasin") => return basin_interface(name),
        "citySky" => (&[(Builtin("local"), "x y z")], "red green blue"),
        "cityTree" => (
            &[
                (Uniform("cityWindTime"), "seconds"),
                (Uniform("cityTreeHeight"), "bottom height"),
                (Uniform("cityLeafFlutter"), "leaf"),
                (Builtin("position"), "x y z"),
                (Builtin("modelMatrix[3]"), "originX _ originZ"),
                (Builtin("modelMatrix[0]"), "axisXX _ axisXZ"),
                (Builtin("modelMatrix[2]"), "axisZX _ axisZZ"),
            ],
            "pointX pointZ",
        ),
        "cityPane" => (
            &[
                (Builtin("texCoord"), "u v"),
                (Builtin("uvDx"), "ux vx"),
                (Builtin("uvDy"), "uy vy"),
                (Builtin("eyePoint"), "viewX viewY viewZ"),
                (Builtin("viewDx"), "dxX dxY dxZ"),
                (Builtin("viewDy"), "dyX dyY dyZ"),
                (Builtin("worldPoint"), "worldX worldY worldZ"),
                (Builtin("worldDx"), "wxX wxY wxZ"),
                (Builtin("worldDy"), "wyX wyY wyZ"),
            ],
            "texU texV originX originY originZ incidence lookY widthM heightM pixelV",
        ),
        "cityGlass" => (
            &[
                (Builtin("site.originX"), "x"),
                (Builtin("site.originY"), "y"),
                (Builtin("site.originZ"), "z"),
                (Builtin("site.incidence"), "incidence"),
                (Builtin("site.lookY"), "lookY"),
                (Builtin("texel"), "roomR roomG roomB"),
            ],
            "red green blue",
        ),
        "evSwellVertex" => (
            &[
                (Builtin("position"), "u v"),
                (Uniform("patchRadius"), "radius"),
                (Attribute("waveCenter"), "centerX centerY"),
                (Attribute("waveSwell"), "amplitude waveX waveY phase"),
                (Builtin("isGrid"), "grid"),
            ],
            "x y z slopeX slopeY",
        ),
        "evSwellGrid" => (
            &[
                (Builtin("texCoord"), "u v"),
                (Builtin("lineStrength"), "major"),
            ],
            "alpha",
        ),
        "evSwellPixel" => (
            &[
                (Builtin("texCoord"), "u v"),
                (Builtin("worldPoint"), "x y z"),
                (Builtin("gradient"), "slopeX slopeY"),
                (Builtin("cameraPosition"), "eyeX eyeY eyeZ"),
            ],
            "red green blue alpha",
        ),
        "evFleetSurface" => (
            &[
                (Builtin("worldCoord"), "x y"),
                (Builtin("footprint"), "pixelX pixelY"),
                (Builtin("diffuseColor"), "r g b"),
            ],
            "red green blue",
        ),
        "evPoseColumn" => (
            &[
                (Builtin("a"), "fromX fromY fromZ fromW"),
                (Builtin("b"), "toX toY toZ toW"),
                (Uniform("trainingBlend"), "blend"),
            ],
            "x y z w",
        ),
        _ => return survey_interface(symbol),
    })
}

/// Bind each scalar port by name so declaration order is free to change.
pub fn bind_preview(
    env: &mut Environment<'_>,
    symbol: &str,
    inputs: &str,
    outputs: &str,
    code: String,
) -> Result<()> {
    bind_checked(
        env,
        symbol,
        inputs,
        outputs,
        code,
        preview_interface(symbol)?,
    )
}

fn bind_checked(
    env: &mut Environment<'_>,
    symbol: &str,
    inputs: &str,
    outputs: &str,
    code: String,
    (sources, fields): Interface,
) -> Result<()> {
    ensure!(
        outputs == fields,
        "{symbol} expected outputs {fields}, found {outputs}"
    );
    let bound = Bindings::new(sources.iter(), inputs).with_context(|| symbol.to_owned())?;
    env.add_global(
        symbol.to_owned(),
        context!(
            function => symbol, code, inputs => bound.arguments, declarations => bound.declarations
        ),
    );
    Ok(())
}

pub fn city_preview(env: &Environment<'_>) -> Result<String> {
    let mut out = env.render_str(
        crate::STAGE,
        context!(
            part => "deform", export => "CityTree", op => kernel(env,"cityTree")?
        ),
    )?;
    preview_pairs(
        env,
        &mut out,
        "cityPane",
        &[
            ("CitySky", "mesh", "citySky"),
            ("CityWindow", "projected", "cityGlass"),
        ],
    )?;
    Ok(out)
}

pub fn training_preview(env: &Environment<'_>, out: &mut String) -> Result<()> {
    for (part, export, name) in [
        ("albedo", "FleetSurface", "evFleetSurface"),
        ("palette", "TrainingSkin", "evPoseColumn"),
    ] {
        out.push_str(&env.render_str(
            crate::STAGE,
            context!(part, export, op => kernel(env,name)?),
        )?);
    }
    preview_pairs(
        env,
        out,
        "evSwellVertex",
        &[
            ("TrainingWave", "patch", "evSwellPixel"),
            ("TrainingGrid", "lattice", "evSwellGrid"),
        ],
    )
}

pub fn basin_preview(env: &Environment<'_>, out: &mut String) -> Result<()> {
    let stencil = kernel(env, "earthBasinStencil")?;
    let point = kernel(env, "earthBasinPoint")?;
    let mask = kernel(env, "earthBasinDeck")?;
    let reflection = kernel(env, "earthBasinMirror")?;
    let pixel = kernel(env, "earthBasinWater")?;
    let taps = [
        ("a", "lowE", "lowN"),
        ("b", "highE", "lowN"),
        ("c", "lowE", "highN"),
        ("d", "highE", "highN"),
    ];
    for (suffix, vertex) in [("Vertex", true), ("Fragment", false)] {
        let source = env.render_str(
            crate::STAGE,
            context!(
                part => "heightfield", vertex, stencil, point, mask, reflection, pixel, taps,
                grid => "field", profile => "train", coverage => "deckMap", image => "mirrored",
                transform => "worldToHull", projector => "mirrorMatrix"
            ),
        )?;
        writeln!(
            out,
            "export const Basin{suffix}Stage = {};",
            serde_json::to_string(&source)?
        )?;
    }
    Ok(())
}

pub fn submerged_lamp(
    env: &Environment<'_>,
    out: &mut String,
    layout: serde_json::Value,
) -> Result<()> {
    for key in ["slots", "tileSize", "maxShafts", "maxSteps"] {
        ensure!(
            layout[key].as_u64().is_some_and(|value| value > 0),
            "invalid lamp layout {key}"
        );
    }
    writeln!(out, "export const lampLayout = Object.freeze({layout});")?;
    for (kind, vertex) in [("Vertex", true), ("Fragment", false)] {
        let source = env.render_str(
            crate::STAGE,
            context!(
                part => "pass", geometry => "quad", vertex, kernel => false,
                log_depth => false, display => true, lamps => layout,
            ),
        )?;
        writeln!(
            out,
            "export const SubmergedLamp{kind}Stage = {};",
            serde_json::to_string(&source)?
        )?;
    }
    Ok(())
}

pub fn survey_preview(env: &Environment<'_>, out: &mut String) -> Result<()> {
    preview_pairs(
        env,
        out,
        "evEchoSplat",
        &[("Sonar", "ellipse", "evEchoPixel")],
    )?;
    let images = ["im0", "im1", "im2", "im3"];
    for (name, geometry) in [("Mast", "quad"), ("TrainingLine", "segments")] {
        for (suffix, vertex) in [("Vertex", true), ("Fragment", false)] {
            let source = env.render_str(crate::STAGE, context!(
                part => "pass", geometry, vertex, kernel => false, log_depth => false,
                display => geometry == "segments", pose => "poseMatrix", color => "color",
                images, sampler => "stitched", orientation => "att", mode => "pass", choice => "selected",
                projection => kernel(env,"evMastRay")?, lookup => kernel(env,"evMastLookup")?,
                accumulate => kernel(env,"evMastSample")?, resolve => kernel(env,"evPanoramaColor")?,
            ))?;
            writeln!(
                out,
                "export const {name}{suffix}Stage = {};",
                serde_json::to_string(&source)?
            )?;
        }
    }
    out.push_str(&env.render_str(
        crate::STAGE,
        context!(
            part => "include", export => "submergedLampFragment",
            source => "SubmergedLampFragmentStage", slot => "ocean_light_field"
        ),
    )?);
    Ok(())
}

fn preview_pairs(
    env: &Environment<'_>,
    out: &mut String,
    projection: &str,
    programs: &[(&str, &str, &str)],
) -> Result<()> {
    let projection = kernel(env, projection)?;
    for &(name, geometry, pixel) in programs {
        let tail = if matches!(geometry, "patch" | "lattice" | "ellipse") {
            "Stage"
        } else {
            ""
        };
        for (suffix, vertex) in [("Vertex", true), ("Fragment", false)] {
            let source = env.render_str(crate::STAGE, context!(
                part => "pass", geometry, vertex, log_depth => false, kernel => false, display => true,
                projection, pixel => kernel(env,pixel)?, sampler => "roomMap"
            ))?;
            writeln!(
                out,
                "export const {name}{suffix}{tail} = {};",
                serde_json::to_string(&source)?
            )?;
        }
    }
    Ok(())
}

pub fn bind_material(
    stages: &mut Environment<'_>,
    glsl: &mut String,
    model: &'static str,
    inputs: &str,
    outputs: &str,
    function: String,
) -> Result<()> {
    let symbol = format!("earth{model}");
    if let Some(ports) = surface_interface(&symbol).or_else(|| harbor::finish_interface(model)) {
        bind_checked(stages, &symbol, inputs, outputs, function, ports)?;
        if model == "TreeMotion" {
            glsl.push_str(&stages.render_str(
                crate::STAGE,
                context!(part => "deform", export => model, op => kernel(stages, &symbol)?,
                         view => kernel(stages, "earthTreeRange")?,
                         blade => kernel(stages, "earthBladeMotion")?,
                         mask => kernel(stages, "earthTreeMask")?),
            )?);
        }
        return Ok(());
    }
    bind(stages, glsl, model, inputs, outputs, &function)
        .with_context(|| format!("binding material {model}"))?;
    if model == "CloudInterval" {
        writeln!(
            glsl,
            "export const {model} = {};",
            serde_json::to_string(&function)?
        )?;
    }
    stages.add_global(model, function);
    Ok(())
}

fn bind(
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
    if matches!(pass.geometry, "material" | "spot") {
        out.push_str(&env.render_str(
            crate::STAGE,
            context!(
                part => pass.target, export => pass.export, model, arguments, function,
            ),
        )?);
        return Ok(());
    }
    let vertex_kernel = matches!(
        pass.target,
        "size" | "diameter" | "offset" | "position" | "profile" | "exposure"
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

fn coastal_interface(name: &str) -> Result<Interface> {
    Ok(match name {
        "Profile" => sample_ports!(
            "nx ny span amplitude age strength ragged facing duration run sizeM";
            "point" => "x y", "axis" => "spanX spanY", "swellCenter" => "originX originY",
            "swell" => "swell phase waveX waveY", "shoreWind" => "wind", "bearing" => "bearing",
            "tm" => "clock_s"
        ),
        "TransectUV" => sample_ports!(
            "u v";
            "point" => "x y", "origin" => "cx cy", "columns" => "columns"
        ),
        "ShoreBounds" => sample_ports!(
            "dx dy enabledFlag";
            "point" => "x y", "surfControl" => "cx cy enabled"
        ),
        "Transect" => sample_ports!(
            "x y inland enabledFlag";
            "bounds" => "dx dy", "surfControl" => "cx cy", "strip" => "startX startY spanX spanY"
        ),
        "BoreSurface" => sample_ports!(
            "height";
            "cycle.age" => "age", "cycle.sizeM" => "size_m", "cycle.span" => "span",
            "cycle.duration" => "duration", "site.z" => "inland", "cycle.run" => "run"
        ),
        "WindShoulder" => sample_ports!(
            "enabledFlag u v s t gain lod";
            "point" => "x y", "meshCenter" => "cx cy", "surfControl.w" => "enabled",
            "whitecapBounds" => "patchX patchY available", "referenceWind" => "wind",
            "bearing" => "bearing"
        ),
        "WindRise" => sample_ports!(
            "height";
            "beach" => "beach", "taps.gain" => "gain", "activity" => "activity",
            "behind" => "behind"
        ),
        "SheetVertex" => sample_ports!(
            "up visible depth highMark remaining u v edge back power";
            "position" => "x y z", "incident" => "incident", "shortWave" => "shortWave",
            "tide" => "tide", "shore.z" => "travel", "shore.w" => "limit", "tm" => "clock_s",
            "shore" => "shoreX shoreY", "beachCenter" => "centerX centerY",
            "cycle.age" => "phase", "cycle.facing" => "facing", "cycle.strength" => "strength",
            "harbor" => "harbor", "cycle.amplitude" => "amplitude", "cycle.span" => "span",
            "cycle.duration" => "duration", "cycle.nx" => "nx", "cycle.ny" => "ny"
        ),
        "SheetGrain" => sample_ports!(
            "broadX broadY visible bias";
            "uvFoam" => "u v", "travel.x" => "travel", "travel.z" => "highMark",
            "travel.w" => "remaining", "sheet.y" => "fade"
        ),
        "SheetCoverage" => sample_ports!(
            "u v";
            "coarse" => "x y", "grain" => "grainX grainY"
        ),
        "SheetDrain" => sample_ports!(
            "nx ny u v s t";
            "sheetPoint" => "x y", "beachCenter" => "cx cy", "uvFoam" => "foamX foamY",
            "grain" => "grainX grainY", "coverage" => "coverage", "travel.x" => "travel",
            "sheet.z" => "back"
        ),
        "SheetCover" => sample_ports!(
            "bubbles sand cover whiteShare";
            "sheet.x" => "edge", "sheet.z" => "back", "sheet.w" => "power", "travel.y" => "depth",
            "travel.z" => "highMark", "coverage" => "coverage", "cells" => "cells",
            "lace" => "lace"
        ),
        "SheetSky" => sample_ports!(
            "u v gloss specular";
            "sheetPoint" => "x y z", "cameraPosition" => "eyeX eyeY eyeZ", "drain.nx" => "nx",
            "drain.ny" => "ny", "grain" => "grainX grainY", "sunDir" => "sunX sunY sunZ",
            "layer.y" => "sand"
        ),
        "SheetPixel" => sample_ports!(
            "red green blue alpha";
            "layer" => "bubbles sand cover share", "ray.z" => "gloss", "ray.w" => "specular",
            "sky" => "skyR skyG skyB", "sunDir.z" => "sunUp", "storm" => "storm",
            "coarse.z" => "fade", "under" => "under"
        ),
        "RockVertex" => sample_ports!(
            "up u v";
            "position" => "x y", "incident" => "incident", "shortWave" => "shortWave",
            "swell.z" => "waveX", "swell.w" => "waveY", "tm" => "clock_s",
            "froth" => "depth froth"
        ),
        "RockGrain" => sample_ports!(
            "u v s t";
            "flow" => "x y", "grain" => "r b"
        ),
        "RockPixel" => sample_ports!(
            "red green blue alpha";
            "cover" => "depth froth", "grain.x" => "r", "cells" => "cells", "lace" => "lace",
            "sunDir.z" => "sunUp", "storm" => "storm", "under" => "under"
        ),
        _ => return breaker_interface(name),
    })
}

fn breaker_interface(name: &str) -> Result<Interface> {
    Ok(match name {
        "BreakSection" => sample_ports!(
            "u age weight strike lip sizeM frame visible";
            "position" => "x y seed", "coastDrops" => "drops", "cycle.age" => "phase",
            "cycle.strength" => "strength", "cycle.facing" => "facing", "cycle.sizeM" => "scale",
            "harbor" => "harbor"
        ),
        "BreakLaunch" => sample_ports!(
            "east north launchX launchY rise";
            "shore" => "px py", "cycle.nx" => "nx", "cycle.ny" => "ny", "cycle.run" => "run",
            "section.sizeM" => "sizeM", "cycle.ragged" => "ragged", "section.age" => "age",
            "section.lip" => "lip", "section.strike" => "strike", "position.x" => "seedX",
            "position.z" => "seedZ", "coastDrops" => "drops", "tm" => "clock_s",
            "pose" => "poseX poseY", "frame" => "frame"
        ),
        "BreakPoint" => sample_ports!(
            "up normalX normalY normalZ coverage flowX flowY";
            "frame" => "frame", "section.lip" => "lip", "section.sizeM" => "sizeM",
            "lip.rise" => "z", "u" => "u", "position.y" => "seedY", "cycle.ragged" => "ragged",
            "cycle.nx" => "nx", "cycle.ny" => "ny", "pose.w" => "poseW", "pose.z" => "poseZ",
            "tide" => "tide", "incident" => "incident", "windSea" => "windSea", "lift" => "lift",
            "weight" => "weight"
        ),
        "BreakDrop" => sample_ports!(
            "coverage diameter";
            "weight" => "weight", "frame" => "frame", "section.age" => "age",
            "position.z" => "seed", "section.sizeM" => "sizeM", "gl_Position.w" => "clipW",
            "occluded" => "occluded"
        ),
        "DropPixel" => sample_ports!(
            "red green blue alpha";
            "gl_PointCoord" => "u v", "sunDir.z" => "sunUp", "storm" => "storm",
            "surf.w" => "weight", "under" => "under"
        ),
        "FoldSeam" => sample_ports!(
            "height";
            "surface" => "up", "u" => "u", "weight" => "weight"
        ),
        "WindCell" => sample_ports!(
            "x y cellX cellY windX windY radius visible";
            "instance" => "id", "lattice" => "columns rows", "bearing" => "bearing",
            "foamTravel.z" => "driftX", "foamTravel.w" => "driftY",
            "cameraPosition" => "eyeX eyeY eyeZ", "tide" => "tide",
            "whitecapBounds.z" => "available"
        ),
        "WindStrip" => sample_ports!(
            "u x y along age fade";
            "cell.x" => "centerX", "cell.y" => "centerY", "cell.cellX" => "cellX",
            "cell.cellY" => "cellY", "wind" => "windX windY", "cell.radius" => "radius",
            "cameraPosition" => "eyeX eyeY eyeZ", "tide" => "tide",
            "position" => "seedX seedY seedZ", "coastDrops" => "drops", "tm" => "clock_s"
        ),
        "WindWindow" => sample_ports!(
            "ax ay bx by cx cy dx dy ex ey";
            "strip.x" => "x", "strip.y" => "y", "whitecapBounds" => "patchX patchY",
            "wind" => "windX windY"
        ),
        "WindArc" => sample_ports!(
            "ax ay bx by lod";
            "uv" => "u v", "wind" => "windX windY", "foamPatchNearWidth" => "nearWidth",
            "foamPatchCurvature" => "curvature"
        ),
        "WindTap" => sample_ports!(
            "activity";
            "center" => "center", "first" => "first", "last" => "last"
        ),
        "WindPeak" => sample_ports!(
            "px py source shift u v s t";
            "strip.x" => "x", "strip.y" => "y", "wind" => "windX windY", "tapA" => "left",
            "tapB" => "nearLeft", "tapC" => "middle", "tapD" => "nearRight", "tapE" => "right",
            "whitecapBounds" => "patchX patchY", "islandBedBounds" => "baseX baseY width height"
        ),
        "WindFrame" => sample_ports!(
            "frame weight";
            "peak.px" => "x", "peak.py" => "y", "wind" => "windX windY",
            "peak.source" => "source", "peak.shift" => "shift", "strip.fade" => "fade",
            "boat" => "boatX boatY", "tide" => "tide", "bed" => "bed", "sea" => "r g b a"
        ),
        "WindLaunch" => sample_ports!(
            "east north rise weight breadth normalScale launchX launchY visible";
            "peak.px" => "x", "peak.py" => "y", "wind" => "windX windY", "strip.along" => "along",
            "strip.age" => "age", "u" => "u", "frame" => "frame", "seq.y" => "baseWeight",
            "peak.source" => "source", "pose" => "poseX poseY", "referenceWind" => "wind",
            "tm" => "clock_s", "position.z" => "seed", "coastDrops" => "drops"
        ),
        "WindPoint" => sample_ports!(
            "up normalX normalY normalZ coverage flowX flowY";
            "incident" => "incident", "windSea" => "windSea", "lift" => "lift",
            "lip.rise" => "rise", "wind" => "windX windY", "pose.w" => "poseW",
            "pose.z" => "poseZ", "lip.breadth" => "breadth", "lip.normalScale" => "normalScale",
            "weight" => "weight", "strip.along" => "along", "cell.cellX" => "cellX", "u" => "u",
            "frame" => "frame", "tm" => "clock_s"
        ),
        "WindDrop" => sample_ports!(
            "coverage diameter";
            "position.z" => "seed", "gl_Position.w" => "clipW", "wave.coverage" => "weight",
            "occluded" => "occluded"
        ),
        _ => anyhow::bail!("unknown coastal kernel {name}"),
    })
}

/// Resolve the shared survey and wind texture passes against checked material
/// ports. Each compiled function is emitted only where its samples are used.
pub fn coastal_stages(
    env: &Environment<'_>,
    kernels: BTreeMap<&str, (String, String, String)>,
) -> Result<BTreeMap<&'static str, String>> {
    let mut bound = BTreeMap::new();
    for (name, (inputs, outputs, code)) in kernels {
        let (sources, expected) = coastal_interface(name)?;
        ensure!(
            outputs == expected,
            "{name} expected outputs {expected}, found {outputs}"
        );
        let ports = Bindings::new(sources.iter(), &inputs).with_context(|| name.to_owned())?;
        bound.insert(
            name,
            context!(function => format!("coast{name}"), inputs => ports.arguments, code),
        );
    }
    let mut stages = BTreeMap::new();
    for stage in [
        "cycle",
        "rise",
        "washVertex",
        "washFragment",
        "rockVertex",
        "rockFragment",
        "fold",
        "spray",
        "breaker",
        "spill",
    ] {
        let source = env
            .render_str(crate::STAGE, context!(part => "coast", stage, k => bound))
            .with_context(|| format!("coast binding {stage}"))?;
        ensure!(!source.trim().is_empty(), "missing coast binding {stage}");
        stages.insert(stage, source);
    }
    Ok(stages)
}

fn tile_interface(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "earthGridTileVertex" => sample_ports!(
            "east north"; "point" => "x y", "center" => "eyeE eyeN", "waterLevel" => "spacing extent"
        ),
        "earthGridLaceGrain" => sample_ports!("u v"; "point" => "east north"),
        "earthGridLaceNetwork" => sample_ports!("x y"; "uv" => "u v", "grain" => "_ g b"),
        "earthGridLaceCoverage" => sample_ports!(
            "coverage"; "grain.b" => "grain", "coverage" => "network", "strength" => "strength"
        ),
        "earthGridBreakerResidue" => sample_ports!(
            "x y residue"; "point" => "east north", "swellCenter" => "originE originN",
            "depth" => "depth", "windSpeed" => "windSpeed", "swell" => "amplitude offset waveE waveN"
        ),
        "earthGridLightSample" => sample_ports!(
            "u v lod"; "entry" => "east north", "whitecapBounds" => "patchE patchN",
            "foamPatchNearWidth" => "width", "foamPatchCurvature" => "curvature"
        ),
        "earthGridRefractedEntry" => sample_ports!(
            "x y"; "entry" => "east north", "swellCenter" => "originE originN", "depthBelow" => "depth",
            "swell" => "amplitude offset waveE waveN", "tap" => "u v", "whitecapBounds.z" => "scale",
            "slopes" => "slopeE slopeN"
        ),
        "earthGridFacetNoise" => sample_ports!("along across"; "p" => "x y"),
        "earthGridRippleAdvection" => sample_ports!(
            "along across warpX warpY"; "p" => "x y", "referenceWind" => "referenceWind", "tm" => "clock_s"
        ),
        "earthGridWindFacets" => sample_ports!(
            "slopeX slopeY"; "frame" => "along across warpX warpY",
            "dx" => "dxX dxY", "dy" => "dyX dyY", "speed" => "speed"
        ),
        "earthGridWaterOptics" => (&[], "indexWater"),
        "earthGridDielectric" => sample_ports!("reflected"; "cosine" => "cosine", "eta" => "eta"),
        "earthGridSunGlint" => sample_ports!(
            "intensity"; "n" => "nx ny nz", "eye" => "eyeX eyeY eyeZ",
            "sunDir" => "sunX sunY sunZ", "slopeVariance" => "slopeVariance"
        ),
        "earthGridHarborFootprint" => sample_ports!(
            "depth weight u0 u1 u2 v0 v1 v2 unshadowed"; "q" => "x y z", "shadowTexel" => "texel"
        ),
        "earthGridHarborVisibility" => sample_ports!(
            "visibility"; "tap.depth" => "depth", "tap.weight" => "weight",
            "row0" => "a0 a1 a2", "row1" => "b0 b1 b2", "row2" => "c0 c1 c2"
        ),
        _ => anyhow::bail!("unknown ocean tile kernel {symbol}"),
    })
}

pub fn ocean_tiles(env: &Environment<'_>, out: &mut String) -> Result<()> {
    let mut bindings = BTreeMap::new();
    for stage in [
        "facetNoise",
        "ripples",
        "foam",
        "waveLight",
        "waterOpticsGLSL",
        "meshMorph",
        "sunShadow",
    ] {
        let code = env.render_str(crate::STAGE, context!(part => "tile", stage))?;
        ensure!(
            !code.trim().is_empty(),
            "missing ocean tile binding {stage}"
        );
        bindings.insert(stage, code);
    }
    writeln!(
        out,
        "export const OceanTileStages = {};",
        serde_json::to_string(&bindings)?
    )?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use minijinja::UndefinedBehavior;

    /// A strict environment with the globals the surface templates read.
    fn surface_environment() -> Environment<'static> {
        let mut env = Environment::new();
        env.set_undefined_behavior(UndefinedBehavior::Strict);
        for name in [
            "PrintRegion",
            "DomeAddress",
            "EarthSky",
            "PavementGrain",
            "PavementFissures",
            "PavementTint",
            "GrassTint",
            "CrownTint",
            "AirframeTint",
            "RasterBeam",
        ] {
            env.add_global(name, "");
        }
        env
    }

    /// Binds every surface model in compiled order; `LocalSurface` must
    /// refuse fields without the wet path first.
    fn bind_surface_models(env: &mut Environment<'static>) -> Result<String> {
        let mut bundle = String::new();
        for model in [
            "TreeRange",
            "TileCoverage",
            "TreeMask",
            "BladeMotion",
            "TreeMotion",
            "SeasonCover",
            "Deposit",
            "FilmBlend",
            "RoomLight",
            "RoomGlow",
            "CityPane",
            "WindowLight",
            "FacadeFinish",
            "LocalSurface",
            "ReflectionRay",
            "SurfaceFinish",
            "AirframeFootprint",
            "SurfaceEmission",
        ] {
            let (ports, fields) = surface_interface(&format!("earth{model}")).unwrap();
            let inputs = ports
                .iter()
                .flat_map(|(_, group)| group.split_whitespace())
                .filter(|port| *port != "_")
                .rev()
                .collect::<Vec<_>>()
                .join(" ");
            if model == "LocalSurface" {
                let missing = fields.replace("path ", "");
                assert!(
                    bind_material(env, &mut bundle, model, &inputs, &missing, String::new())
                        .is_err()
                );
            }
            bind_material(
                env,
                &mut bundle,
                model,
                &inputs,
                fields,
                format!("kernel_{model}"),
            )?;
        }
        Ok(bundle)
    }

    #[test]
    fn surface_ports_follow_the_compiled_order_and_require_the_wet_path() -> Result<()> {
        let mut env = surface_environment();
        let bundle = bind_surface_models(&mut env)?;
        assert!(bundle.contains("bindTreeMotion(shader,uniforms)"));
        assert!(bundle.contains("uniform vec2 treeWind;"));
        assert!(bundle.contains("treeView=earthTreeRange(instanceMatrix[3].z,instanceMatrix[3].y,instanceMatrix[3].x,treeEye.z,treeEye.y,treeEye.x)"));
        assert!(bundle.contains(concat!(
            "treeCoverage=treeView.x;\n",
            "    if(treeDetail>=0.0 && treeView.y>0.0){\n",
            "      transformed.xz=earthTreeMotion(treeEye.z,treeEye.y,treeEye.x"
        )));
        assert!(
            bundle.contains("earthTreeMask(treeDetail,treeCoverage,gl_FragCoord.y,gl_FragCoord.x)")
        );
        let stage = env.render_str(crate::STAGE, context!(part => "surface"))?;
        assert_eq!(stage.matches("kernel_").count(), 14);
        assert!(
            stage.contains(
                "earthSeasonCover(seasonState.w,seasonState.z,seasonState.y,seasonState.x,"
            )
        );
        assert!(stage.contains(
            "earthDeposit(seasonal.w,depositState.w,depositState.z,depositState.x,surfaceClass,"
        ));
        assert!(stage.contains("earthFilmBlend(puddle,s.reflective,"));
        assert!(stage.contains("earthRoomLight(lamp.z,lamp.y,lamp.x,radiance.z,"));
        assert!(stage.contains("earthRoomGlow(sourceENU.z,totalEmissiveRadiance.z,"));
        assert!(stage.contains("earthCityPaneResult site=earthCityPane("));
        assert!(stage.contains("lit=earthWindowLight("));
        assert!(stage.contains("lit=earthFacadeFinish("));
        assert!(stage.contains("site.pixelV,texCoord.y,site.heightM,site.widthM,"));
        assert!(
            stage.contains(
                "earthLocalSurface(ink.w,ink.z,ink.y,ink.x,fabric.y,fabric.x,opticalRange"
            )
        );
        assert!(stage.contains("if(s.reflective>0. || puddle>0.)"));
        assert!(stage.contains("#include <shadowmap_pars_fragment>"));
        assert!(stage.contains("#include <shadowmask_pars_fragment>"));
        assert!(stage.contains("diffuseColor.x,getShadowMask(),sun.z"));
        assert!(stage.contains("earthSurfaceEmission(s.haze,s.fill,s.path,"));
        assert!(stage.contains("earthAirframeFootprint(clipPoint.y,clipPoint.x)"));
        Ok(())
    }

    #[test]
    fn preview_bindings_check_every_channel_and_projection() -> Result<()> {
        let mut env = Environment::new();
        env.set_undefined_behavior(UndefinedBehavior::Strict);
        assert!(city_preview(&env).is_err());
        assert!(basin_preview(&env, &mut String::new()).is_err());
        assert!(survey_preview(&env, &mut String::new()).is_err());
        assert!(bind_preview(&mut env, "cityTree", "x y", "pointX pointZ", String::new()).is_err());
        assert!(
            bind_preview(
                &mut env,
                "citySky",
                "x y z",
                "blue green red",
                String::new()
            )
            .is_err()
        );
        for name in [
            "cityTree",
            "citySky",
            "cityPane",
            "cityGlass",
            "evPoseColumn",
            "evFleetSurface",
            "evSwellVertex",
            "evSwellGrid",
            "evSwellPixel",
            "earthBasinStencil",
            "earthBasinPoint",
            "earthBasinDeck",
            "earthBasinMirror",
            "earthBasinWater",
            "evMastRay",
            "evMastLookup",
            "evMastSample",
            "evPanoramaColor",
            "evEchoSplat",
            "evEchoPixel",
        ] {
            let (sources, outputs) = preview_interface(name)?;
            let inputs = sources
                .iter()
                .flat_map(|(_, group)| group.split_whitespace())
                .filter(|port| *port != "_")
                .rev()
                .collect::<Vec<_>>()
                .join(" ");
            bind_preview(&mut env, name, &inputs, outputs, String::new())?;
        }
        let city = city_preview(&env)?;
        assert!(city.contains("citySky(local.z,local.y,local.x)"));
        assert!(city.contains("cityGlass(texel.z,texel.y,texel.x,site.lookY,site.incidence"));
        let mut training = String::new();
        training_preview(&env, &mut training)?;
        assert_eq!(
            training.matches("evSwellVertex(isGrid,waveSwell.w").count(),
            2
        );
        assert!(training.contains("evPoseColumn(trainingBlend,b.w"));
        let mut basin = String::new();
        basin_preview(&env, &mut basin)?;
        let (vertex, fragment) = basin.split_once("export const BasinFragmentStage").unwrap();
        assert!(vertex.contains("earthBasinStencil(basin,origin.y,origin.x,-point.z,point.x)"));
        assert_eq!(vertex.matches("texture2D(field,").count(), 4);
        assert!(vertex.contains("level=height.y"));
        assert!(!fragment.contains("texture2D(field,"));
        assert!(fragment.contains("fwidth(level),level"));
        assert!(fragment.contains("mirrorMatrix[3].w,mirrorMatrix[3].y,mirrorMatrix[3].x"));
        let mut survey = String::new();
        survey_preview(&env, &mut survey)?;
        assert!(survey.contains("evMastRay(att[2].z,att[2].y,att[2].x"));
        assert!(survey.contains("evMastLookup(camera,ray.z,ray.y,ray.x)"));
        assert_eq!(survey.matches("textureCube(").count(), 4);
        assert!(survey.contains("evEchoSplat(modelViewMatrix[3].z,modelViewMatrix[3].y"));
        assert!(survey.contains("evEchoPixel(tint.z,tint.y,tint.x,coord.y,coord.x)"));
        assert!(survey.contains("attribute mat4 poseMatrix;"));
        Ok(())
    }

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
            "WindowAlpha",
            "RegulatorBubble",
            "WreckLayer",
            "BeaconPoint",
            "BeaconPaint",
            "BubblePoint",
            "BubblePixel",
            "SiltPoint",
            "SiltPixel",
        ] {
            let pass = layout(model).expect("draw stage");
            let inputs = pass
                .sources()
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
        assert_eq!(bundle.matches("checkedKernel").count(), 24);
        assert_eq!(bundle.matches("void main()").count(), 25);
        assert!(bundle.contains("earthRegulatorBubble(diffuseColor.w,vViewPosition.x"));
        assert!(bundle.contains("earthBeaconPoint(uv.x,uv.y,modelViewMatrix[3].x"));
        assert!(bundle.contains("earthBeaconPaint(coord.x,coord.y,strength)"));
        assert!(bundle.contains("earthWreckLayer(transparency)"));
        assert!(bundle.contains("earthWindowAlpha(diffuseColor.w,normal.x,normal.y,normal.z"));
        assert!(bundle.contains("earthSiltPixel(gl_PointCoord.x,gl_PointCoord.y,vertexColor.w)"));
        assert!(bundle.contains("earthBowPixel(coord.x,coord.y,profile.x,profile.y,variantValue"));
        assert!(bundle.contains("viewMatrix[3].z"));
        assert!(bundle.contains("earthParcelPixel(coord.x,coord.y,tint.x"));
        assert!(bundle.contains("earthAirfieldVertex(view.x,view.y,view.z"));
        Ok(())
    }
}
