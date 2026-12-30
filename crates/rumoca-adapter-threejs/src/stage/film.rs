//! Bind ocean foam samples to the named inputs of Rumoca.Rendering.SeaFilm.
use super::{Builtin, Interface, sample_ports};

pub(super) fn interface(name: &str) -> Option<Interface> {
    Some(match name {
        "Specular" => sample_ports!(
            "glintWidth moon threshold";
            "subpixel" => "subpixel", "slopeVariance" => "variance", "chop" => "chop",
            "distant" => "distant", "footprintSlope" => "footprintSlope",
            "moonDir.z" => "moonHeight", "dot(ref,moonDir)" => "moonCosine"
        ),
        "Lighting" => sample_ports!(
            "red green blue";
            "color" => "r g b", "puff" => "puff", "day" => "day", "dot(n,eye)" => "cosine",
            "windChop" => "windChop", "skyVisibility" => "visibility", "fullDetail" => "detail",
            "directSun" => "directSun", "solar" => "solar", "specular" => "specular", "highlight.y" => "moon"
        ),
        "ShoreWash" => sample_ports!(
            "coverage"; "foam" => "foam", "shoreFoam" => "shoreFoam", "swell.x" => "swell"
        ),
        "Fold" => sample_ports!(
            "red green blue coverage"; "surf" => "u age", "turn" => "turn", "windFold" => "windSea",
            "color" => "r g b", "foam" => "foam", "aerated" => "aerated"
        ),
        "PierWash" => sample_ports!(
            "deck seeFender clear"; "span" => "span", "wp.z" => "surfaceZ", "pierDeckZ" => "deckZ",
            "planarCapture" => "planarCapture", "foam" => "foam"
        ),
        "PierOpacity" => sample_ports!(
            "alpha"; "opacity" => "opacity", "pierWash" => "deck _ clear",
            "fender" => "transmission", "fres" => "fresnel"
        ),
        "FoamLight" => sample_ports!(
            "red green blue haze";
            "color" => "r g b", "day" => "day", "storm" => "storm", "sunDir.z" => "sunHeight",
            "dot(n,sunDir)" => "cosine", "shade" => "shade", "foam" => "foam", "roughSea" => "roughSea",
            "stern" => "stern", "eyeDistance" => "distance_m", "hazeSky" => "skyR skyG skyB"
        ),
        _ => return crest(name).or_else(|| wake(name)),
    })
}

fn crest(name: &str) -> Option<Interface> {
    Some(match name {
        "CrestSample" => sample_ports!(
            "u v detail along across slope grainU grainV";
            "wp" => "east north", "foamTravel" => "_ _ travelE travelN", "bearing" => "bearing",
            "seaSlope" => "slopeE slopeN", "length(fwidth(wp.xy))" => "footprint"
        ),
        "CrestCurl" => sample_ports!(
            "u v"; "lip.along" => "along", "lip.across" => "across", "lipGrain" => "grainX grainY"
        ),
        "CrestLace" => sample_ports!(
            "u v"; "lip.along" => "along", "lip.across" => "across", "curl" => "curlX curlY",
            "lipGrain" => "grainX grainY", "seaSlope" => "slopeE slopeN"
        ),
        "WhiteWater" => sample_ports!(
            "density film fresh residue showRidge showResidue";
            "whitecap" => "active history", "windChop" => "chop", "core" => "core",
            "trace.r" => "grain", "lip.detail" => "detail"
        ),
        "Ridge" => sample_ports!(
            "coverage"; "lip.slope" => "slope", "crestLace" => "lace", "lipGrain.x" => "grain",
            "subpixel" => "subpixel", "core" => "core", "layer.density" => "density", "lip.detail" => "detail"
        ),
        "ResidueGrain" => sample_ports!(
            "threadU threadV bubbleU bubbleV"; "driftCoord" => "east north", "trace" => "grainX _ grainY",
            "seaSlope" => "slopeE slopeN", "bearing" => "bearing", "tm" => "seconds"
        ),
        "Residue" => sample_ports!(
            "coverage"; "threads" => "threads", "bubbles" => "bubbles", "layer.film" => "film", "trace.r" => "grain"
        ),
        _ => return None,
    })
}

fn wake(name: &str) -> Option<Interface> {
    Some(match name {
        "SternWindow" => sample_ports!(
            "x y u v inside"; "p" => "east north", "spectrumDrift" => "driftE driftN",
            "sternFoamRegion" => "originE originN scaleE scaleN"
        ),
        "SternEddy" => sample_ports!(
            "fieldU fieldV x y"; "site.x" => "east", "site.y" => "north", "site.u" => "u", "site.v" => "v",
            "sternFoamRegion" => "_ _ scaleE scaleN", "tm" => "seconds"
        ),
        "SternGrain" => sample_ports!("u v visible"; "eddy" => "_ _ x y", "coverage" => "coverage"),
        "Stern" => {
            sample_ports!("film"; "coverage" => "coverage", "froth" => "froth", "bubbles" => "bubbles")
        }
        "BowWash" => sample_ports!(
            "scale foam radius"; "slender" => "slender", "planingHull" => "planing", "bowFoamAvailable" => "available",
            "layer.fresh" => "fresh", "layer.residue" => "residue"
        ),
        "BowDrift" => sample_ports!(
            "x y u v"; "wp" => "east north", "spectrumDrift" => "driftE driftN", "tm" => "seconds"
        ),
        "BowShear" => sample_ports!(
            "x y shearX shearY"; "local" => "along across", "sampleShear" => "sampleX sampleY"
        ),
        "BowGrain" => sample_ports!(
            "laceX laceY bubbleX bubbleY"; "drift" => "x y", "tm" => "seconds", "shear" => "_ _ shearX shearY"
        ),
        "Bow" => sample_ports!(
            "film"; "coverage" => "coverage", "lace" => "lace", "bubbles" => "bubbles",
            "shear.z" => "shear", "wash.x" => "scale", "foam" => "previous"
        ),
        "TrailGrain" => sample_ports!(
            "threadU threadV fleckU fleckV"; "wp" => "east north", "tm" => "seconds", "baseDir" => "windE windN"
        ),
        "Trail" => sample_ports!(
            "film"; "swimmer.y" => "coverage", "threads" => "threads", "flecks" => "flecks", "foam" => "previous"
        ),
        _ => return None,
    })
}
