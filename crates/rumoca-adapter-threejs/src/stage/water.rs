//! Bind the ocean grid, moving hull patch and whitecap history to their material inputs.
use super::{Builtin, Interface, bind_checked, film, optics, sample_ports};
use crate::pipeline::kernel;
use anyhow::Result;
use minijinja::{Environment, context};

pub fn ocean_stages(
    env: &Environment<'_>,
    out: &mut String,
    finish: &[&str],
    film: &[&str],
) -> Result<()> {
    let shading = finish
        .iter()
        .chain(film)
        .map(|name| kernel(env, &format!("bay{name}")))
        .collect::<Result<Vec<_>>>()?;
    out.push_str(&env.render_str(crate::STAGE, context!(part => "water-grid", shading))?);
    Ok(())
}

pub fn bind_ocean_kernel(
    env: &mut Environment<'_>,
    name: &str,
    inputs: &str,
    outputs: &str,
    code: String,
) -> Result<()> {
    let ports = samples(name)
        .or_else(|| weather(name))
        .or_else(|| whitecaps(name))
        .or_else(|| faces(name))
        .or_else(|| radiance(name))
        .or_else(|| optics::interface(name))
        .or_else(|| film::interface(name))
        .ok_or_else(|| anyhow::anyhow!("unknown ocean kernel {name}"))?;
    bind_checked(env, &format!("bay{name}"), inputs, outputs, code, ports)
}

fn samples(name: &str) -> Option<Interface> {
    Some(match name {
        "PeriodicCell" => {
            sample_ports!("column row u v"; "p" => "east north", "period" => "period", "count" => "count")
        }
        "SwellPhase" => {
            sample_ports!("angle";
                "p" => "east north", "swellCenter" => "originEast originNorth",
                "swell" => "_ phase kx ky")
        }
        "HarborGain" => sample_ports!("gain"; "p" => "east north"),
        "LocalAxes" => {
            sample_ports!("along across";
                "p" => "east north", "origin" => "originEast originNorth", "angle" => "heading")
        }
        "WakeWindow" => {
            sample_ports!("weight"; "distance(p,boat.xy)" => "radius", "spectrumPeriod" => "period")
        }
        "VesselPatch" => {
            sample_ports!("column row inside";
                "p" => "east north", "boat" => "originEast originNorth heading", "span" => "span",
                "bowAvailable" => "patchEnabled")
        }
        "Tile" => sample_ports!("height"; "packedTile" => "r g b a", "blend" => "blend"),
        "Spectrum" => sample_ports!("height"; "pair" => "r g b a", "spectrumBlend" => "blend"),
        "GridElevations" => {
            sample_ports!("total ambient";
                "level" => "tile", "full" => "full", "incident" => "incident",
                "wakeAvailable" => "wakeAvailable", "hullSpectrumOnly" => "hullOnly",
                "weight" => "weight")
        }
        "HarborWave" => {
            sample_ports!("height";
                "p" => "east north", "tide" => "tide", "waves.x" => "spectralHeight",
                "swell" => "amplitude phase kE kN", "swellCenter" => "centerE centerN",
                "localBow" => "bow")
        }
        "SwimmerTap" => {
            sample_ports!("u v gain"; "p" => "east north", "region" => "centerEast centerNorth width layer")
        }
        "SwimmerSample" => {
            sample_ports!("height foam dx dy";
                "data" => "r g b a", "swimmerHalfFloat" => "halfFloat", "tap.z" => "gain")
        }
        "FinTrace" => {
            sample_ports!("oldEast oldNorth newEast newNorth";
                "p" => "east north", "swimmerFin" => "finX finY deltaX deltaY",
                "swimmerBlend.y" => "blend")
        }
        "BowFoamTap" => {
            sample_ports!("column row gain";
                "coord" => "x y", "bowFoamBounds" => "xMin yMin xMax yMax", "bowFoamSpacing" => "spacing")
        }
        "BowCoverage" => {
            sample_ports!("coverage";
                "foam" => "previous current", "spectrumBlend" => "blend", "tap.z" => "gain")
        }
        "SurfaceGradient" => {
            sample_ports!("dx dy";
                "sea" => "east west north south", "h" => "spacing", "swell" => "amplitude _ kx ky",
                "swellPhase(p)" => "phase", "patchLevels" => "bowEast bowWest bowNorth bowSouth",
                "spacing" => "bowSpacing")
        }
        _ => return None,
    })
}

fn weather(name: &str) -> Option<Interface> {
    Some(match name {
        "Exposure" => {
            sample_ports!("scale";
                "harborGain(p)" => "gain", "swell.x" => "amplitude", "swellPhase(p)" => "phase",
                "dot(swell.zw,windDirection)" => "projectedWaveNumber")
        }
        "WindMode" => {
            sample_ports!("height"; "local" => "along across", "mode" => "kx ky amplitude phase")
        }
        "WaveDetail" => {
            sample_ports!("gain";
                "max(offset.x,offset.y)" => "span", "shortWaveRange" => "nearRange farRange",
                "distance(point,boat.xy)" => "boatRange", "hullWake" => "hullWake",
                "referenceWind" => "wind")
        }
        "Lift" => {
            sample_ports!("elevation";
                "height" => "height", "referenceWind" => "wind", "detail" => "detail",
                "exposure" => "exposure")
        }
        "Precipitation" => {
            sample_ports!("x y z";
                "position" => "seedX seedY seedZ", "cloudTravel" => "dx dy", "tm" => "clock",
                "rainWind" => "windX windY", "cameraPosition" => "eyeX eyeY eyeZ", "tail" => "tail",
                "precipitationSnow" => "snow")
        }
        "Streak" => {
            sample_ports!("red green blue opacity";
                "precipitationGain" => "gain", "under" => "submerged",
                "distance(p,cameraPosition)" => "range_m", "p.z-heightAt(p.xy)" => "height",
                "position.y" => "seedY", "lightning.y" => "flash", "precipitationSnow" => "snow")
        }
        "CloudLight" => {
            sample_ports!("gain"; "vMapUv" => "u v", "source" => "lightX lightY lightZ")
        }
        _ => return None,
    })
}

fn whitecaps(name: &str) -> Option<Interface> {
    Some(match name {
        "PatchUV" => {
            sample_ports!("u v";
                "offset" => "east north", "foamPatchNearWidth" => "width",
                "foamPatchCurvature" => "curvature")
        }
        "PatchSample" => {
            sample_ports!("east north dx dy";
                "uvPatch" => "u v", "patchCenter" => "centerX centerY", "foamPatchNearWidth" => "width",
                "foamPatchCurvature" => "curvature", "bearing" => "bearing")
        }
        "FoamWind" => {
            sample_ports!("wind10 waveWind";
                "air" => "air0 air1 wave0 wave1", "windBlend" => "blend",
                "referenceWind" => "referenceWind", "windRange" => "windRange",
                "windFieldActive" => "active", "exposure" => "exposure")
        }
        "WaveGroup" => {
            sample_ports!("x y packetU packetV";
                "world" => "east north", "spectrumDrift" => "driftX driftY", "bearing" => "bearing",
                "crestSpeed" => "crestSpeed", "tm" => "clock")
        }
        "GroupDetail" => {
            sample_ports!("u v crossU crossV";
                "group" => "x y", "packet" => "packetX packetY", "tm" => "clock")
        }
        "GroupCrossing" => sample_ports!("u v"; "group" => "x y", "detail" => "detailX detailY"),
        "PacketAt" => {
            sample_ports!("bendX bendY spread distant";
                "world" => "east north", "patchCenter" => "centerX centerY", "packet" => "packetX packetY",
                "detail" => "detailX detailY")
        }
        "ModePhase" => {
            sample_ports!("phase"; "local" => "along across", "mode" => "kx ky _ offset")
        }
        "Compression" => {
            sample_ports!("xx yy xy gx gy variance";
                "mode" => "kx ky amplitude", "phase" => "phase", "fwidth(phase)" => "footprint",
                "warp" => "bendX bendY spread", "crossSea" => "crossX crossY", "detail.x" => "detailX",
                "crossing.y" => "crossingY", "packet.y" => "packetY")
        }
        "CrestWindow" => {
            sample_ports!("beforeX beforeY afterX afterY"; "world" => "east north", "downwind" => "dx dy")
        }
        "CrestCurvature" => {
            sample_ports!("curvature"; "center" => "center", "before" => "before", "after" => "after")
        }
        "Spill" => {
            sample_ports!("strength";
                "winds.x" => "wind", "strain" => "xx yy xy", "variance" => "variance",
                "curvature" => "curvature", "gradient" => "gx gy", "fwidth(gradient.x)" => "footprint",
                "packet.y" => "packetY", "detail.x" => "detailX", "warp.w" => "distant")
        }
        "HistoryUV" => {
            sample_ports!("backU backV crestU crestV";
                "world" => "east north", "previousCenter" => "previousX previousY",
                "foamPatchNearWidth" => "width", "foamPatchCurvature" => "curvature",
                "elapsed" => "elapsed", "downwind" => "dx dy", "surfaceCurrent" => "currentX currentY",
                "winds.x" => "wind", "windFraction" => "windFraction", "crestSpeed" => "crestSpeed",
                "strain" => "xx _ xy")
        }
        "HistoryWindow" => {
            sample_ports!("film lip"; "hasHistory" => "active", "trace" => "backU backV crestU crestV")
        }
        "HistorySpread" => {
            sample_ports!("lipU lipV foamU foamV";
                "trace" => "backU backV crestU crestV", "downwind" => "dx dy",
                "foamPatchNearWidth" => "width", "foamPatchCurvature" => "curvature",
                "elapsed" => "elapsed")
        }
        "Persistence" => {
            sample_ports!("fresh residual";
                "elapsed" => "elapsed", "winds.x" => "wind", "crossing.y" => "crossing",
                "source" => "source", "previous" => "lip lipA lipB", "foam" => "bubbles foamA foamB")
        }
        "ContactWindow" => {
            sample_ports!("contact bow";
                "world" => "east north", "boat" => "boatX boatY", "bowFoamAvailable" => "bowAvailable")
        }
        "ContactFilm" => {
            sample_ports!("entrained";
                "world" => "east north", "boat.z" => "heading",
                "breakingFeet[0]" => "portX portY portBeam portLoad",
                "breakingFeet[1]" => "starboardX starboardY starboardBeam starboardLoad",
                "bowFoam" => "bowFoam")
        }
        "EntryDeposit" => {
            sample_ports!("added"; "world" => "east north", "hit" => "x y load", "deposit" => "previous")
        }
        "FilmPixel" => {
            sample_ports!("crest film east north";
                "state" => "fresh residual", "source" => "source", "entrained" => "entrained",
                "deposit" => "deposit", "elapsed" => "elapsed", "gl_FragCoord" => "pixelX pixelY",
                "tm" => "clock", "gradient" => "gx gy", "downwind" => "dx dy", "winds.y" => "wind",
                "exposure" => "exposure", "footprint" => "spanX spanY", "warp.w" => "distant")
        }
        _ => return None,
    })
}

fn faces(name: &str) -> Option<Interface> {
    Some(match name {
        "MeshWeight" => sample_ports!("weight"; "offset" => "xOffset yOffset"),
        "Port" => sample_ports!("excluded";
            "dot(p,p)" => "distanceSquared", "subPorts[i].w" => "radius",
            "dot(p,subForwards[i])" => "axial"),
        "WhalerEdge" => sample_ports!("x y rail";
            "z" => "z", "top" => "xTop yTop zTop", "chine" => "xChine yChine zChine"),
        "WhalerEnvelope" => sample_ports!("inside";
            "dot(delta,delta)" => "distanceSquared", "p" => "x _ z", "aft.x" => "transom"),
        "WhalerMask" => sample_ports!("excluded";
            "p" => "x y z", "aft" => "xa ya za", "fore" => "xf yf zf"),
        "AerationTap" => sample_ports!("bubbleU bubbleV laceU laceV patternU patternV";
            "flow" => "flowX flowY", "grain" => "grainX grainY", "windFold" => "windSea",
            "wp.z-tide" => "crest", "surf" => "u age"),
        "Aeration" => sample_ports!("amount";
            "surf" => "u age _ strength", "grain" => "grainX grainY", "bubbles" => "bubbles",
            "lace" => "lace", "pattern" => "pattern", "windFold" => "windSea"),
        "Wind" => sample_ports!("ripple chop puff lull fade breakingWind roughSea distant";
            "wind" => "wind", "referenceWind" => "referenceWind", "windFieldActive" => "active",
            "air" => "air0 air1 wave0 wave1", "windBlend" => "blend", "windRange" => "windRange",
            "exposure" => "exposure", "eyeDistance" => "range_m"),
        "BreakerTilt" => sample_ports!("east north"; "tilt" => "nx ny nz"),
        "WindStreak" => sample_ports!("u v amplitude";
            "p" => "along across", "referenceWind" => "referenceWind", "tm" => "seconds",
            "rippleScale" => "scale", "sea.fade" => "fade", "exposure" => "exposure", "lull" => "lull"),
        "WrinkleTap" => sample_ports!("x y dx dy";
            "streak" => "u v amplitude", "facets" => "along across"),
        "RippleSlope" => sample_ports!("along across";
            "length(fwidth(streak.xy))" => "footprint", "windChop" => "chop", "sea.fade" => "fade",
            "rippleScale" => "scale", "wrinkleTap" => "_ _ facetU facetV", "wrinkles" => "wrinkleU wrinkleV"),
        "FoamTravel" => sample_ports!("x y u v";
            "wp" => "east north", "foamTravel" => "driftE driftN", "tm" => "clock"),
        "FoamSwirl" => sample_ports!("east north u v";
            "travel" => "x y", "swirl" => "swirlX swirlY", "d" => "slopeE slopeN", "fullDetail" => "detail"),
        "CapWindow" => sample_ports!("weight"; "length(atlas-.5)" => "radius"),
        "CapSample" => sample_ports!("fresh residue eastSlope northSlope tilt";
            "seaFoam" => "lip trail east north", "atlasWeight" => "weight", "lull" => "lull", "windChop" => "chop"),
        "CrossTap" => sample_ports!("u v"; "p" => "along across", "tm" => "clock"),
        "CrossChop" => sample_ports!("along across";
            "length(fwidth(wp.xy))" => "footprint", "eyeDistance" => "range_m", "windChop" => "chop",
            "rippleScale" => "scale", "ripples" => "rippleU rippleV"),
        "RollingFace" => sample_ports!("turn east north";
            "surf" => "u _ _ windStrength", "windFold" => "windSea", "d" => "eastSlope northSlope"),
        _ => return None,
    })
}

fn radiance(name: &str) -> Option<Interface> {
    Some(match name {
        "AirRay" => sample_ports!("probe travel visible";
            "depth" => "depth", "viewDepth(depth)" => "hit", "surfaceClip.w" => "surface",
            "refractedDir.w" => "direction"),
        "DrySurface" => sample_ports!("coverage"; "hit.z-heightAt(hit.xy)" => "height"),
        "UnderSurface" => sample_ports!("red green blue";
            "incidence" => "incidence", "day" => "day", "through" => "throughR throughG throughB",
            "transmissionGate" => "gate", "swimmer.y" => "foam", "eyeDistance" => "distance_m"),
        "Facets" => {
            sample_ports!("chop footprintSlope roughness subpixel slopeVariance refractionVariance spread skyVisibility";
            "rippleScale" => "scale", "breakingWind" => "breakingWind", "rippleWind" => "ripple",
            "length(seaSlope)" => "seaSlope", "sqrt(dot(dx,dx)+dot(dy,dy))" => "slopeFootprint",
            "length(fwidth(wp.xy))" => "pixel", "atlasWeight" => "atlasWeight", "puff" => "puff", "lull" => "lull",
            "windChop" => "windChop", "ref.z" => "refZ", "dot(n,eye)" => "incidence")
        }
        "SkyProbe" => sample_ports!("height broadening cosine";
            "ref.z" => "refZ", "field.spread" => "spread", "roughSea" => "roughSea", "chop" => "chop",
            "dot(n,eye)" => "incidence", "field.roughness" => "roughness"),
        "SkyLevel" => sample_ports!("level";
            "float(textureSize(skyMap,0).y)" => "resolution", "length(fwidth(skyDirection))" => "footprint",
            "skyProbe.y" => "broadening"),
        "Column" => sample_ports!("red green blue";
            "wp.z-tide" => "height", "dot(-eye,sunDir)" => "sunCosine", "day" => "day", "storm" => "storm",
            "dot(d,sunDir.xy)" => "faceLight", "dot(-eye,normalize(sunDir+vec3(0.,0.,-.45)))" => "throughCosine",
            "windChop" => "chop", "fullDetail" => "detail"),
        "SkyReturn" => sample_ports!("red green blue";
            "waterColor" => "wr wg wb", "skyRadiance" => "sr sg sb", "diffuseSky" => "dr dg db",
            "roughSea" => "roughSea", "skyVisibility" => "visibility"),
        "BubbleLayer" => sample_ports!("extinction thickness";
            "whitecap" => "active residue", "dot(eye,n)" => "cosine"),
        "BottomPaths" => sample_ports!("depth viewPath sunPath bubbleDepth";
            "wp.z" => "level", "bed" => "bed", "sunDir.z" => "sunUp", "eye.z" => "eyeUp",
            "waterIOR" => "ior", "bubbleLayer" => "extinction thickness"),
        "Shallows" => sample_ports!("opacity weight scatter foam";
            "depth" => "depth", "eye.z" => "eyeZ", "refractionVariance" => "variance",
            "crest" => "height", "scum" => "scum"),
        "SeaBed" => sample_ports!("red green blue";
            "waterColor" => "r g b", "day" => "day", "storm" => "storm", "paths" => "depth viewPath sunPath bubbleDepth",
            "transmissionScattering(paths.y,refractionVariance)" => "scatter"),
        "SunShadow" => sample_ports!("red green blue shade";
            "waterColor" => "r g b", "day" => "day", "storm" => "storm", "directSun" => "directSun"),
        "LampGlare" => sample_ports!("factor"; "dot(d,baseDir)" => "slope"),
        "Horizon" => sample_ports!("day detailed red green blue";
            "sunDir.z" => "sunHeight", "eyeDistance" => "range_m"),
        "ViewFog" => sample_ports!("red green blue";
            "color" => "r g b", "underwaterFogColor" => "fogR fogG fogB", "max(0.,tide-cameraPosition.z)" => "depth",
            "underwaterFogDensity/gl_FragCoord.w" => "thickness", "max(0.,-eye.z)" => "zenith",
            "day" => "day", "storm" => "storm"),
        _ => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn local_bow_and_sheltered_spectrum_have_independent_ports() -> Result<()> {
        let mut env = Environment::new();
        let ambient = "spectralHeight east north tide amplitude phase centerE centerN kE kN";
        let bind = |env: &mut Environment<'_>, inputs| {
            bind_ocean_kernel(env, "HarborWave", inputs, "height", String::new())
        };
        assert!(bind(&mut env, ambient).is_err());
        bind(&mut env, &format!("bow {ambient}"))?;
        let channels = kernel(&env, "bayHarborWave")?.get_attr("inputs")?;
        assert_eq!(channels.get_item_by_index(0)?.as_str(), Some("localBow"));
        assert_eq!(channels.get_item_by_index(1)?.as_str(), Some("waves.x"));
        Ok(())
    }
}
