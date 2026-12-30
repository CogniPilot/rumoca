//! Named connections between the studio materials and their draw stages.
use super::{Builtin, Interface, Result, sample_ports};

pub(super) fn interface(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "studioSheet" => sample_ports!("spanX spanY x y grainU grainV";
            "panelIndex" => "face", "uv" => "u v", "cartonSpec" => "width height depth"),
        "studioPrint" => sample_ports!("atlasU atlasV across";
            "panel" => "face row", "PANEL_ROWS" => "rows", "faceUV" => "u v", "sheet" => "x y"),
        "studioInk" => sample_ports!("red green blue roughness tape film";
            "panel.x" => "face", "faceUV" => "u v", "sheet" => "x y", "sheetSize" => "spanX spanY",
            "address.z" => "across", "pixel" => "pixel", "footprint" => "footprint",
            "diffuseColor" => "r g b", "ink" => "inkR inkG inkB"),
        "studioFilm" => {
            sample_ports!("slopeX slopeY"; "wrinkle" => "dx dy", "lengths" => "width height")
        }
        "studioSeal" => sample_ports!("x y z coat";
            "normal" => "nx ny nz", "clearcoatNormal" => "fx fy fz",
            "packing.tape" => "tape", "material.clearcoat" => "gloss"),
        "studioDeck" => sample_ports!("woodU woodV treadU treadV paintU paintV cover";
            "stockPoint" => "east north up", "deck" => "_ alongE alongN top"),
        "studioPaint" => sample_ports!("red green blue relief gloss";
            "deck.x" => "kind", "deckSite.cover" => "cover", "wood" => "woodR woodG woodB",
            "rubber" => "rubberR rubberG rubberB", "painted" => "paintR paintG paintB",
            "diffuseColor" => "r g b"),
        "studioRelief" => sample_ports!("x y z";
            "slope" => "dx dy", "du" => "ux uy uz", "dv" => "vx vy vz", "normal" => "nx ny nz"),
        "studioEnamel" => sample_ports!("u v w"; "position" => "x y z"),
        "studioTooth" => sample_ports!("red green blue tooth";
            "panelAxis" => "nx ny nz", "coatX" => "xr xg xb", "coatY" => "yr yg yb",
            "coatZ" => "zr zg zb", "diffuseColor" => "baseR baseG baseB"),
        "studioGloss" => {
            sample_ports!("value"; "roughnessFactor" => "roughness", "coat.w" => "tooth")
        }
        "studioGrid" => sample_ports!("red green blue";
            "gridUV" => "x y", "gridSpan" => "dx dy", "diffuseColor" => "r g b"),
        "studioReflection" => sample_ports!("u v gloss";
            "projected" => "x y _ w", "range_m" => "range_m"),
        "studioMirror" => sample_ports!("red green blue";
            "outgoingLight" => "r g b", "image" => "mr mg mb", "sampleAt.z" => "gloss"),
        _ => return floor(symbol),
    })
}

fn floor(symbol: &str) -> Result<Interface> {
    Ok(match symbol {
        "studioFootprint" => sample_ports!("gap";
            "pointENU" => "x y", "box" => "centerX centerY halfWidth halfDepth"),
        "studioJoint" => sample_ports!("dx dy"; "siteXY" => "x y"),
        "studioGrout" => sample_ports!("amount"; "joint" => "x y", "jointSpan" => "dx dy"),
        "studioTile" => sample_ports!("x y gridX gridY corner mask lod noise variation clearance";
            "pointENU" => "east north", "gridAnchor" => "anchorE anchorN",
            "dropZone" => "zoneE zoneN", "blur" => "blur"),
        "studioFloor" => sample_ports!("red green blueOut";
            "outgoingLight" => "r g b", "image" => "mr mg mb", "pointENU" => "east north",
            "range_m" => "range_m", "vViewPosition.z" => "eyeZ", "modes" => "blue batch",
            "gridXY" => "gridX gridY", "gridSpan" => "dx dy", "pitch" => "pitchX pitchY",
            "site.noise" => "noise", "site.variation" => "variation", "ao" => "ao", "gap" => "gap",
            "grout" => "grout", "site.corner" => "corner", "cornerSpan" => "span", "site.mask" => "mask"),
        "studioStep" => sample_ports!("x y edge down side rear";
            "pointENU" => "east north up", "direction" => "u v", "tread" => "front back top halfWidth"),
        "studioStepShade" => sample_ports!("red green blue";
            "siteXY" => "x y", "pointENU.z" => "up", "site.edge" => "edge", "site.down" => "down",
            "site.side" => "side", "site.rear" => "rear", "span" => "edgeSpan downSpan",
            "riser" => "riser", "isLanding" => "landing", "isTop" => "top", "gap" => "gap",
            "contactShade" => "contact", "grout" => "grout", "outgoingLight" => "r g b"),
        "studioProjection" => sample_ports!("u v"; "p" => "x y z", "slope" => "slopeX slopeZ"),
        "studioBands" => sample_ports!("shoe knee body head"; "elevation" => "elevation"),
        "studioBlur" => sample_ports!("u v enabled shoe knee body head ambient";
            "siteXZ" => "x y", "region" => "originX originY scale", "dims.x" => "width", "span" => "dx dy"),
        "studioTap" => sample_ports!("west east south north level";
            "uv" => "u v", "dims" => "width height", "diameter" => "diameter"),
        "studioShadow" => sample_ports!("occlusion";
            "shoe" => "s1 s2 s3 s4", "knee" => "k1 k2 k3 k4", "body" => "b1 b2 b3 b4",
            "head" => "h1 h2 h3 h4", "ambient" => "ambient"),
        _ => anyhow::bail!("unknown studio material {symbol}"),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use minijinja::{Environment, UndefinedBehavior};

    #[test]
    fn studio_stages_follow_named_inputs_and_reject_incomplete_materials() -> Result<()> {
        let mut env = Environment::new();
        env.set_undefined_behavior(UndefinedBehavior::Strict);
        let render = |env: &Environment<'_>| crate::render(env, "moving-materials.mjs");
        assert!(render(&env).is_err());
        assert!(
            crate::bind_preview(&mut env, "studioSeal", "tape", "x y z coat", String::new())
                .is_err()
        );
        for name in [
            "Sheet",
            "Print",
            "Ink",
            "Film",
            "Seal",
            "Deck",
            "Paint",
            "Relief",
            "Enamel",
            "Tooth",
            "Gloss",
            "Grid",
            "Reflection",
            "Mirror",
            "Projection",
            "Bands",
            "Footprint",
            "Joint",
            "Grout",
            "Blur",
            "Tap",
            "Shadow",
            "Tile",
            "Floor",
            "Step",
            "StepShade",
        ] {
            let symbol = format!("studio{name}");
            let (sources, outputs) = interface(&symbol)?;
            let inputs = sources
                .iter()
                .flat_map(|(_, names)| names.split_whitespace())
                .filter(|&p| p != "_")
                .rev()
                .collect::<Vec<_>>()
                .join(" ");
            crate::bind_preview(&mut env, &symbol, &inputs, outputs, String::new())?;
        }
        let stage = render(&env)?;
        assert!(
            stage.contains(
                "studioSheet(cartonSpec.z,cartonSpec.y,cartonSpec.x,uv.y,uv.x,panelIndex)"
            )
        );
        assert!(stage.contains("studioSeal(material.clearcoat,packing.tape,clearcoatNormal.z,"));
        assert!(stage.contains("studioTap(diameter,dims.y,dims.x,uv.y,uv.x)"));
        assert_eq!(
            stage
                .matches("studioReflection(range_m,projected.w,projected.y,projected.x)")
                .count(),
            2
        );
        Ok(())
    }
}
