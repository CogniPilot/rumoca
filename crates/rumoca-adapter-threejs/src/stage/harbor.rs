//! Checked ports for harbor and island material hooks on the stock Three.js meshes.
use super::{Builtin, Interface, sample_ports};
use anyhow::Result;
use minijinja::{Environment, context};

pub fn harbor_materials(env: &Environment<'_>, out: &mut String) -> Result<()> {
    out.push_str(&env.render_str(crate::STAGE, context!(part => "harbor"))?);
    Ok(())
}

pub(super) fn interface(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "reefColony" => sample_ports!(
            "u v w";
            "coralPosition" => "x y z"
        ),
        "reefCalix" => sample_ports!(
            "red green blue";
            "colony" => "u v w", "span" => "du dv dw", "coralNormal" => "nx ny nz",
            "diffuseColor" => "r g b"
        ),
        "reefLeaf" => sample_ports!(
            "r g b";
            "normal" => "nx ny nz", "direction" => "sunX sunY sunZ",
            "diffuseColor" => "red green blue", "leafSun" => "sunR sunG sunB",
            "outgoingLight" => "baseR baseG baseB"
        ),
        "reefFlamePosition" => sample_ports!(
            "east north up";
            "cameraPosition" => "eyeX eyeY", "modelMatrix[3]" => "rootX rootY rootZ",
            "lean" => "leanX leanY", "position.x" => "x", "uv.y" => "h"
        ),
        "reefFlameColor" => sample_ports!(
            "red green blue alpha";
            "flameUv" => "u v", "time" => "seconds", "phase" => "phase"
        ),
        "reefSediment" => sample_ports!(
            "u v dust";
            "wreckWorld" => "x y", "wreckSedimentTile" => "tile",
            "wreckBedClearance" => "clearance", "dx" => "dxX dxY dxZ", "dy" => "dyX dyY dyZ",
            "front" => "front"
        ),
        "reefWreckTint" => sample_ports!(
            "red green blue";
            "diffuseColor" => "r g b", "wreckSand" => "sandR sandG sandB", "wreck.z" => "dust"
        ),
        "reefWreckGrain" => sample_ports!(
            "surface height";
            "roughnessFactor" => "roughness", "grain" => "grain grainRoughness",
            "wreck.z" => "dust"
        ),
        "reefWreckSlope" => sample_ports!(
            "normalX normalY normalZ";
            "normal" => "nx ny nz", "sx" => "dxX dxY dxZ", "sy" => "dyX dyY dyZ",
            "amount" => "dust", "slope" => "dx dy"
        ),
        "reefPierDeck" => sample_ports!(
            "top span inside scatter";
            "p" => "east north up", "dockLevel" => "dock"
        ),
        "reefPierHeight" => sample_ports!(
            "height";
            "p" => "east north up", "dockLevel" => "dock", "level" => "level",
            "heading" => "bearing", "clock" => "seconds"
        ),
        "reefFenderSite" => sample_ports!(
            "x y z inside";
            "p" => "east north up", "dockLevel" => "dock"
        ),
        "reefFender" => sample_ports!(
            "transmission";
            "site" => "x y z", "eye" => "eyeX eyeY eyeZ"
        ),
        _ => return movement(symbol),
    })
}

fn movement(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "harborSeagrass" => sample_ports!(
            "east north";
            "mvPosition" => "x y", "position.z" => "z", "modelMatrix[3]" => "originX originY",
            "instanceMatrix[3]" => "offsetX offsetY", "instanceMatrix[2].z" => "scaleZ",
            "seabedTime" => "seconds"
        ),
        "harborMote" => sample_ports!(
            "east north up opacity";
            "position" => "x y z", "modelMatrix[3]" => "originX originY",
            "cameraPosition" => "eyeX eyeY eyeZ"
        ),
        "harborMoteOpacity" => sample_ports!(
            "alpha";
            "gl_PointCoord" => "u v", "diffuseColor.a" => "opacity", "siltFade" => "fade"
        ),
        "harborPalm" => sample_ports!(
            "east north up";
            "transformed" => "x y z", "palmBend" => "tree height span", "wind" => "windX windY",
            "palmTime" => "seconds"
        ),
        "harborSwimPose" => sample_ports!(
            "first second weightA weightB";
            "swimPhase" => "phase", "member" => "member indexOffset amplitude rate",
            "float(gl_InstanceID)" => "instanceId", "float(MORPHTARGETS_COUNT)" => "count"
        ),
        "harborSwimBlend" => sample_ports!(
            "px py pz";
            "base" => "x y z", "a" => "ax ay az", "b" => "bx by bz",
            "weights" => "weightA weightB"
        ),
        "harborMistPoint" => sample_ports!(
            "sizePx seed";
            "sprite.x" => "width", "pixels" => "pixels",
            "projectionMatrix[1][1]" => "projectionY", "p.z" => "viewZ",
            "float(gl_VertexID)" => "index"
        ),
        "harborMistColor" => sample_ports!(
            "red green blue alpha";
            "gl_PointCoord" => "u v", "seed" => "seed", "opacity" => "opacity", "tint" => "r g b"
        ),
        "harborCurtainColor" => sample_ports!(
            "red green blue alpha";
            "tex" => "u v", "age" => "age", "strength" => "strength"
        ),
        "harborFluxSite" => sample_ports!(
            "u v skin bed";
            "location" => "x y z", "waterRay" => "rayX rayY rayZ",
            "causticShift" => "shiftX shiftY"
        ),
        "harborSkinLight" => sample_ports!(
            "red green blue";
            "diffuseColor" => "r g b", "seaLevel" => "level", "location.z" => "z",
            "sunStrength" => "strength", "site.z" => "coverage", "flux" => "texel"
        ),
        "harborTerrainPoint" => sample_ports!(
            "east north up";
            "world" => "x y z", "terrainOffset" => "offsetX offsetY offsetZ"
        ),
        "harborBedZone" => sample_ports!(
            "shore roughness deepLit shoreLit";
            "location.z" => "z", "seaLevel" => "sea", "sunStrength" => "strength"
        ),
        "harborBedShadow" => sample_ports!(
            "u v depth inside";
            "clip" => "x y z"
        ),
        "harborBedFlux" => sample_ports!(
            "red green blue";
            "diffuseColor" => "r g b", "zone.x" => "shore", "site.w" => "coverage",
            "sunStrength" => "strength", "shadow.z" => "depth", "blocker" => "blocker",
            "flux" => "texel"
        ),
        "harborLampRefract" => sample_ports!(
            "east north depth";
            "location" => "x y z", "seaLevel" => "sea", "waterRay" => "rayE rayN rayUp"
        ),
        "harborShoreFluxSite" => sample_ports!(
            "u v crossU crossV";
            "entry" => "x y", "causticShift" => "shiftX shiftY"
        ),
        "harborShoreFlux" => sample_ports!(
            "red green blue";
            "diffuseColor" => "r g b", "zone.x" => "shore", "sunStrength" => "strength",
            "ray.z" => "depth", "flux" => "texel", "crossing" => "crossSea"
        ),
        _ => return terrain(symbol),
    })
}

fn terrain(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "harborSediment" => sample_ports!(
            "sandU sandV rockU rockV rockW weightX weightY weightZ grains mineral rippleHeight grainDepth daylight shale";
            "location" => "x y z", "basinCenter" => "bx by", "n" => "nx ny nz"
        ),
        "harborRockPlane" => sample_ports!(
            "red green blue height roughness";
            "rock" => "a b c", "rockRG" => "d e", "east" => "ax bx cx", "eastRG" => "dx ex",
            "north" => "ay by cy", "northRG" => "dy ey", "bed.weightX" => "u",
            "bed.weightY" => "v", "bed.weightZ" => "w"
        ),
        "harborDeepBed" => sample_ports!(
            "red green blue relief roughness";
            "sand" => "sr sg sb", "sandRG" => "sh ss", "rock" => "rr rg rb", "rockRG" => "rh rs",
            "bed.grains" => "grains", "bed.mineral" => "mineral", "bed.rippleHeight" => "ripple",
            "bed.grainDepth" => "grainDepth", "bed.daylight" => "daylight",
            "bed.shale" => "shale"
        ),
        "harborBeachSite" => sample_ports!(
            "sandU sandV detailU detailV reefU reefV rockU rockV detail dry sunlit wet bedrock granite scrub stratum";
            "location" => "x y z", "seaLevel" => "sea"
        ),
        "harborPaleSand" => sample_ports!(
            "red green blue relief";
            "sand" => "r g b", "sandHeight" => "h", "detail" => "dr dg db",
            "detailHeight" => "dh", "site.detail" => "detail", "site.sunlit" => "sunlit",
            "sandMapsReady" => "ready"
        ),
        "harborPavement" => sample_ports!(
            "red green blue";
            "location" => "x y z", "seaLevel" => "sea", "beach" => "r g b", "coral" => "rr rg rb"
        ),
        "harborShoreBlend" => sample_ports!(
            "red green blue relief roughness";
            "diffuseColor" => "r g b", "groundRelief" => "h", "substrateRoughness" => "rough",
            "beachTint" => "tr tg tb", "beach" => "sr sg sb sh", "rock" => "rr rg rb",
            "fracture" => "fracture", "zone.x" => "shore", "sandMapsReady" => "ready",
            "site.dry" => "dry", "site.bedrock" => "bedrock", "site.granite" => "granite",
            "site.scrub" => "scrub", "site.stratum" => "stratum"
        ),
        _ => anyhow::bail!("unknown harbor kernel {symbol}"),
    })
}
