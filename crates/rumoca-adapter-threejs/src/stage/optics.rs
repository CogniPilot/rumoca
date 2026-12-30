//! Bind the reflection and transmission captures to the ocean material.
use super::{Builtin, Interface, sample_ports};

pub(super) fn interface(name: &str) -> Option<Interface> {
    Some(match name {
        "CaptureDepth" => sample_ports!(
            "distance_m"; "z" => "depth", "cameraRange" => "nearPlane farPlane"
        ),
        "CaptureRay" => sample_ports!(
            "u v w inside sampleU sampleV"; "clip" => "originX originY _ originW",
            "rayDir" => "stepX stepY _ stepW", "travel" => "travel"
        ),
        "CaptureClip" => sample_ports!("x y z w"; "uv" => "u v", "depth" => "depth"),
        "CaptureRange" => sample_ports!(
            "distance_m vertical"; "throughEye" => "eyeE eyeN eyeU", "wp" => "east north up"
        ),
        "CaptureAxis" => sample_ports!(
            "tap0 tap1 tap2 weight0 weight1 weight2"; "coordinate" => "coordinate",
            "sizePx" => "sizePx", "strength" => "strength", "wide" => "wide"
        ),
        "CaptureLine" => sample_ports!(
            "red green blue coverage"; "a" => "aR aG aB aCoverage", "b" => "bR bG bB bCoverage",
            "c" => "cR cG cB cCoverage", "axis.weight0" => "weight0",
            "axis.weight1" => "weight1", "axis.weight2" => "weight2"
        ),
        "CaptureBlend" => sample_ports!(
            "red green blue"; "waterColor" => "waterR waterG waterB",
            "reflected" => "mirrorR mirrorG mirrorB", "fres" => "fresnel",
            "pathWeight" => "visibility", "transmitted" => "bentR bentG bentB bentA",
            "straight" => "straightR straightG straightB straightA"
        ),
        _ => return reflection(name).or_else(|| transmission(name)),
    })
}

fn reflection(name: &str) -> Option<Interface> {
    Some(match name {
        "MirrorProbe" => sample_ports!(
            "probe blur"; "eyeDistance" => "range_m", "chop" => "chop", "roughSea" => "roughSea",
            "subpixel" => "subpixel", "lull" => "lull"
        ),
        "MirrorPoint" => sample_ports!(
            "east north up travel valid"; "depth" => "depth", "hit" => "x y z w",
            "surface" => "surfaceE surfaceN surfaceU", "ray" => "rayE rayN rayU"
        ),
        "MirrorHit" => sample_ports!(
            "distance_m"; "probe.x" => "probe", "point.travel" => "travel", "coverage" => "coverage"
        ),
        "MirrorCoverage" => sample_ports!(
            "weight"; "point.up" => "up", "level" => "level", "point.travel" => "travel",
            "point.valid" => "valid"
        ),
        "MirrorTap" => sample_ports!(
            "red green blue coverage"; "radiance" => "r g b alpha", "weight" => "weight"
        ),
        "MirrorFootprint" => sample_ports!(
            "visibility filtered"; "uv" => "u v", "projected.w" => "w",
            "dFdx(uv)" => "duDx dvDx", "dFdy(uv)" => "duDy dvDy",
            "reflectionSize" => "width height", "probe.y" => "blur",
            "chop" => "chop", "objects.a" => "alpha"
        ),
        "MirrorReturn" => sample_ports!(
            "red green blue"; "objects" => "r g b alpha", "corrected" => "edgeR edgeG edgeB edgeAlpha",
            "mirror" => "visibility filtered", "reflectedSky" => "skyR skyG skyB"
        ),
        _ => return None,
    })
}

fn transmission(name: &str) -> Option<Interface> {
    Some(match name {
        "Scattering" => sample_ports!(
            "opticalDepth"; "path" => "path", "variance" => "variance", "vertical" => "vertical"
        ),
        "TransmissionSample" => sample_ports!(
            "path behind visible"; "hit" => "hit", "surface" => "surface",
            "rayScale" => "rayScale", "edgeWidth" => "edgeWidth"
        ),
        "TransmissionTap" => sample_ports!(
            "red green blue coverage"; "cell" => "path behind", "bubbleLayer" => "extinction thickness",
            "scatter" => "scatter", "radiance" => "sampleR sampleG sampleB",
            "waterColor" => "waterR waterG waterB"
        ),
        "TransmissionSpread" => sample_ports!(
            "strength"; "eyeDistance" => "eyeDistance", "centreDepth" => "hit", "surfaceDepth" => "surface",
            "rayScale" => "rayScale", "dFdx(refrUV)" => "duDx dvDx", "dFdy(refrUV)" => "duDy dvDy",
            "transmissionSize" => "width height", "chop" => "chop", "housingCoverage" => "housing"
        ),
        "RefractionPath" => sample_ports!(
            "scale path visibility"; "range_m" => "range_m", "surfaceDepth" => "surface",
            "straightDepth" => "straight", "screen" => "u v"
        ),
        "WetSample" => sample_ports!(
            "x y coverage"; "shoreWeight" => "shore", "surfaceDepth" => "surface",
            "straightDepth" => "straight", "opticalPath" => "path", "wp" => "east north up",
            "tide" => "tide", "tm" => "seconds", "baseDir" => "windE windN"
        ),
        "NearBody" => sample_ports!(
            "coverage limited"; "subPorts[i]" => "portE portN portU radius",
            "subForwards[i]" => "axisE axisN axisU", "wp" => "east north up",
            "eye" => "eyeE eyeN eyeU", "opticalPath" => "path"
        ),
        "RefractionBend" => sample_ports!(
            "east north up"; "d" => "slopeE slopeN", "displacementSlope" => "resolvedE resolvedN",
            "opticalPath" => "path", "bendLimit" => "platformLimit", "eye" => "eyeE eyeN eyeU",
            "waterIOR" => "ior"
        ),
        "RefractionHit" => sample_ports!(
            "distance_m edgeWidth"; "hitDepth" => "hit", "surfaceDepth" => "surface",
            "rayScale" => "rayScale", "opticalPath" => "path", "fwidth(surfaceDepth)" => "pixelDepth"
        ),
        "RefillRequest" => sample_ports!("needed"; "transmitted.a" => "coverage"),
        _ => return None,
    })
}
