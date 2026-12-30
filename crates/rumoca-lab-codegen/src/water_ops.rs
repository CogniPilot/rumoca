//! Scalar interfaces for recorded hull tracks and shore mesh sampling.
pub(crate) const ABI: &[&str] = &[
    "Rumoca.Rendering.OceanCloud.VaporLookup",
    "Rumoca.Rendering.OceanCloud.CloudSample",
    "Rumoca.Rendering.OceanCloud.CloudOctaves",
    "Rumoca.Rendering.WaterQuery.WaterCell",
    "Rumoca.Rendering.WaterQuery.WaterSprayPoint",
    "Rumoca.Rendering.WaterQuery.WaterOffset",
    "Rumoca.Rendering.WaterQuery.WaterBowPoint",
    "Rumoca.Rendering.WaterQuery.WaterSegment",
    "Rumoca.Rendering.WaterQuery.WaterTrace",
    "Rumoca.Rendering.WaterView.WaterMesh",
    "Rumoca.Rendering.WaterView.WaterEmitter",
    "Rumoca.Rendering.WaterView.WaterFootprint",
    "Rumoca.Rendering.WaterView.WaterReflection",
    "Rumoca.Rendering.WaterView.WaterAmbient",
    "Rumoca.Rendering.WaterView.WaterWash",
    "Rumoca.Rendering.VesselSpray.ParcelVertex",
    "Rumoca.Rendering.VesselSpray.SprayRadius",
    "Rumoca.Rendering.VesselSpray.ParcelPixel",
];

pub(crate) const RAY_ABI: &[&str] = &[
    "Rumoca.Rendering.RayCaustics.CausticReceiver",
    "Rumoca.Rendering.RayCaustics.CausticEntry",
    "Rumoca.Rendering.RayCaustics.CausticSeed",
    "Rumoca.Rendering.RayCaustics.CausticCorrection",
    "Rumoca.Rendering.RayCaustics.CausticPath",
    "Rumoca.Rendering.RayCaustics.CausticFocus",
    "Rumoca.Rendering.UnderwaterLight.UnderwaterRay",
    "Rumoca.Rendering.UnderwaterLight.UnderwaterSample",
    "Rumoca.Rendering.UnderwaterLight.UnderwaterBeam",
    "Rumoca.Rendering.UnderwaterLight.UnderwaterFill",
    "Rumoca.Rendering.OceanReflection",
];

// These basin and camera programs are specific to the browser's split medium
// and ship-model views. Keep them out of the shared planetary shader.
const WEB_ABI: &[&str] = &[
    "Rumoca.Rendering.SubseaParticles.WindowAlpha",
    "Rumoca.Rendering.SubseaParticles.BubblePoint",
    "Rumoca.Rendering.SubseaParticles.BubblePixel",
    "Rumoca.Rendering.SubseaParticles.SiltPoint",
    "Rumoca.Rendering.SubseaParticles.SiltPixel",
    "Rumoca.Rendering.OceanFacets.FacetNoise",
    "Rumoca.Rendering.OceanFacets.RippleAdvection",
    "Rumoca.Rendering.OceanFacets.WindFacets",
    "Rumoca.Rendering.SurfaceGrid.TileVertex",
    "Rumoca.Rendering.SurfaceGrid.LaceGrain",
    "Rumoca.Rendering.SurfaceGrid.LaceNetwork",
    "Rumoca.Rendering.SurfaceGrid.LaceCoverage",
    "Rumoca.Rendering.SurfaceGrid.BreakerResidue",
    "Rumoca.Rendering.SurfaceGrid.LightSample",
    "Rumoca.Rendering.SurfaceGrid.RefractedEntry",
    "Rumoca.Rendering.SeaGlint.WaterOptics",
    "Rumoca.Rendering.SeaGlint.Dielectric",
    "Rumoca.Rendering.SeaGlint.SunGlint",
    "Rumoca.Rendering.SeaGlint.HarborFootprint",
    "Rumoca.Rendering.SeaGlint.HarborVisibility",
    "Rumoca.Rendering.OceanCloud.IceScatter",
    "Rumoca.Rendering.OceanCloud.CloudEdge",
    "Rumoca.Rendering.OceanCloud.DropletSite",
    "Rumoca.Rendering.OceanCloud.CloudDetail",
    "Rumoca.Rendering.OceanCloud.FairProbe",
    "Rumoca.Rendering.OceanCloud.FairScatter",
    "Rumoca.Rendering.OceanCloud.FairComposite",
    "Rumoca.Rendering.BowSheet.BowBank",
    "Rumoca.Rendering.BowSheet.BowPixel",
    "Rumoca.Rendering.MarineFinish.MarineView",
    "Rumoca.Rendering.MarineFinish.MarineBody",
    "Rumoca.Rendering.MarineFinish.MarineScan",
    "Rumoca.Rendering.MarineFinish.PoolNormal",
    "Rumoca.Rendering.MarineFinish.BasinUV",
    "Rumoca.Rendering.MarineFinish.RegulatorBubble",
    "Rumoca.Rendering.MarineFinish.BasinTile",
    "Rumoca.Rendering.MarineFinish.BasinVolume",
    "Rumoca.Rendering.MarineFinish.BasinDiffuse",
    "Rumoca.Rendering.MarineFinish.FlagBacklight",
    "Rumoca.Rendering.MarineFinish.SailStripe",
    "Rumoca.Rendering.MarineFinish.DenticleColor",
    "Rumoca.Rendering.MarineFinish.WreckLayer",
    "Rumoca.Rendering.MarineFinish.BeaconPaint",
    "Rumoca.Rendering.RasterMaterial.BeaconPoint",
    "Rumoca.Rendering.SurfaceDetail.RevealWire",
    "Rumoca.Rendering.SurfaceDetail.RevealSurface",
    "Rumoca.Rendering.BasinView.BasinStencil",
    "Rumoca.Rendering.BasinView.BasinPoint",
    "Rumoca.Rendering.BasinView.BasinDeck",
    "Rumoca.Rendering.BasinView.BasinMirror",
    "Rumoca.Rendering.BasinView.BasinWater",
    "Rumoca.Rendering.Waterline.PortIntersection",
    "Rumoca.Rendering.Waterline.PortMeniscus",
    "Rumoca.Rendering.Waterline.PortPixel",
    "Rumoca.Rendering.CruiserWater.CruiserNearby",
    "Rumoca.Rendering.CruiserWater.CruiserLit",
    "Rumoca.Rendering.CruiserWater.CruiserShadow",
    "RumPakStd.Entities.SeaRaySundancer320.Rig.CruiserLight",
    "RumPakStd.Entities.SeaRaySundancer320.Rig.CruiserGlare",
    "RumPakStd.Entities.SeaRaySundancer320.Rig.CruiserBracket",
    "RumPakStd.Entities.SeaRaySundancer320.Rig.CruiserRefine",
    "RumPakStd.Entities.SeaRaySundancer320.Rig.CruiserWaterContact",
    "Rumoca.Rendering.CruiserFinish.CruiserSky",
    "Rumoca.Rendering.CruiserFinish.DeckReflection",
    "Rumoca.Rendering.CruiserFinish.CruiserPanel",
    "Rumoca.Rendering.CruiserFinish.CruiserGlass",
    "Rumoca.Rendering.CruiserFinish.CruiserCabin",
    "Rumoca.Rendering.CruiserFinish.CruiserGelcoat",
    "Rumoca.Rendering.CruiserFinish.CruiserWear",
    "Rumoca.Rendering.CruiserFinish.CruiserFracture",
    "Rumoca.Rendering.CruiserFinish.CruiserLaminate",
    "Rumoca.Rendering.CruiserFinish.CruiserRoughness",
    "Rumoca.Rendering.CruiserFinish.CruiserRipple",
    "Rumoca.Rendering.CruiserFinish.CruiserSheen",
    "Rumoca.Rendering.SubmergedLamp.LampClip",
    "Rumoca.Rendering.SubmergedLamp.LampSight",
    "Rumoca.Rendering.SubmergedLamp.LampSunProbe",
    "Rumoca.Rendering.SubmergedLamp.LampFluxSite",
    "Rumoca.Rendering.SubmergedLamp.LampSunPath",
    "Rumoca.Rendering.SubmergedLamp.LampShaft",
    "Rumoca.Rendering.SubmergedLamp.LampShaftColor",
    "Rumoca.Rendering.SubmergedLamp.LampEnvelope",
    "Rumoca.Rendering.SubmergedLamp.LampIntegral",
    "Rumoca.Rendering.SubmergedLamp.LampHullColor",
    "Rumoca.Rendering.SubmergedLamp.LampFrustum",
    "Rumoca.Rendering.SubmergedLamp.LampQuadrature",
    "Rumoca.Rendering.SubmergedLamp.LampProbe",
    "Rumoca.Rendering.SubmergedLamp.LampScatter",
    "Rumoca.Rendering.SubmergedLamp.LampExposure",
];

pub(crate) fn stages(
    env: &mut minijinja::Environment<'_>,
    glsl: &mut String,
    session: &mut rumoca_compile::Session,
    path: &str,
) -> anyhow::Result<()> {
    for &class in WEB_ABI {
        let model = rumoca_core::top_level_last_segment(class);
        anyhow::ensure!(
            !env.globals().any(|(name, _)| name == model),
            "duplicate water stage name for {class}"
        );
        let (plan, inputs, fields) = crate::models::material(session, class, path)?;
        let tile = class.starts_with("Rumoca.Rendering.OceanFacets.")
            || class.starts_with("Rumoca.Rendering.SurfaceGrid.")
            || class.starts_with("Rumoca.Rendering.SeaGlint.");
        let symbol = if tile {
            format!("earthGrid{model}")
        } else {
            format!("earth{model}")
        };
        let code = crate::materials::emit(&plan, &symbol, &inputs, &fields, false)?;
        if tile
            || class.starts_with("Rumoca.Rendering.BasinView.")
            || class.starts_with("Rumoca.Rendering.SubmergedLamp.")
        {
            rumoca_adapter_threejs::bind_preview(env, &symbol, &inputs, &fields, code)?;
        } else {
            rumoca_adapter_threejs::bind_material(env, glsl, model, &inputs, &fields, code)?;
        }
    }
    rumoca_adapter_threejs::basin_preview(env, glsl)?;
    rumoca_adapter_threejs::ocean_dome(env, glsl)?;
    rumoca_adapter_threejs::bind_waterline(env, glsl)?;
    cruiser(env, glsl, session)?;
    finishes(env, glsl)?;
    rumoca_adapter_threejs::ocean_tiles(env, glsl)?;
    let layout = crate::flight::recording_table(session, "Rumoca.Rendering.SubmergedLamp.Layout")?;
    rumoca_adapter_threejs::submerged_lamp(env, glsl, layout)
}

pub(crate) fn survey<const N: usize>(
    flat: &rumoca_ir_flat::Model,
    name: &str,
) -> anyhow::Result<Vec<[f64; N]>> {
    let binding = flat
        .variables
        .get(&rumoca_core::VarName::new(name))
        .and_then(|v| v.binding.as_ref());
    let Some(rumoca_core::Expression::Array { elements, .. }) = binding else {
        anyhow::bail!("missing survey {name}")
    };
    elements
        .iter()
        .map(crate::ground_lights::survey_row)
        .collect::<anyhow::Result<_>>()
        .map_err(|err| err.context(format!("reading survey {name}")))
}

// GLSL overloads require decimal literals even for integral station coordinates.
fn literals<const N: usize>(rows: &[[f64; N]]) -> Vec<[String; N]> {
    rows.iter()
        .map(|row| row.map(|v| format!("{v:?}")))
        .collect()
}

fn cruiser(
    env: &mut minijinja::Environment<'_>,
    glsl: &mut String,
    session: &mut rumoca_compile::Session,
) -> anyhow::Result<()> {
    use std::fmt::Write;
    let flat = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(
            "RumPakStd.Entities.SeaRaySundancer320.Rig.Survey",
        )
        .map_err(anyhow::Error::msg)?;
    let sections = survey::<4>(&flat, "sections")?;
    let decks = survey::<6>(&flat, "decks")?;
    let lobes = survey::<7>(&flat, "lobes")?;
    let sides = survey::<1>(&flat, "sides")?;
    let field = |name: &str| {
        flat.variables
            .get(&rumoca_core::VarName::new(name))
            .and_then(|v| v.binding.as_ref())
            .ok_or_else(|| anyhow::anyhow!("missing cruiser survey field {name}"))
    };
    let [bisections, spacing] = crate::ground_lights::survey_row(field("refinement")?)?;
    anyhow::ensure!(
        bisections.fract() == 0.0 && (1.0..=24.0).contains(&bisections) && spacing > 0.,
        "invalid cruiser refinement"
    );
    env.add_global("bisections", bisections as u32);
    env.add_global("lobes", literals(&lobes));
    env.add_global("sides", literals(&sides));
    anyhow::ensure!(
        sections.len() >= 2 && !decks.is_empty(),
        "incomplete cruiser survey"
    );
    let survey = serde_json::json!({
        "stations": sections,
        "decks": decks,
        "sides": sides,
        "strut": survey::<4>(&flat, "strut")?,
        "spacing": spacing,
        "plating": survey::<2>(&flat, "plating")?,
        "fixtures": survey::<4>(&flat, "fixtures")?,
        "cameras": survey::<7>(&flat, "cameras")?,
        "fixedCameras": survey::<6>(&flat, "fixedCameras")?,
        "drive": crate::ground_lights::survey_row::<5>(field("drive")?)?,
    });
    writeln!(glsl, "export const cruiserSurvey = {survey};")?;
    rumoca_adapter_threejs::bind_instances(env, glsl)
}

const CONTROLS: &[(&str, &str)] = &[
    ("OceanDome.AtlasRefresh", "oceanAtlasRefresh"),
    ("OceanDome.ReflectionCapture", "reflectionCapture"),
    ("OceanDome.ReflectionKey", "reflectionKey"),
    ("OceanMesh.GridRing", "oceanGridRing"),
    ("OceanMesh.GridProfile", "oceanGridProfile"),
    ("OceanMesh.BoundedLight", "boundedLight"),
    ("OceanMesh.CloudTravel", "cloudTravel"),
    ("OceanMesh.SwimmerCell", "swimmerCell"),
    ("OceanMesh.SwimmerHeight", "swimmerHeight"),
    ("OceanMesh.SwimmerTexel", "swimmerTexel"),
    ("OceanMesh.SwimmerBlend", "swimmerBlend"),
    ("OceanMesh.FinTrace", "swimmerTrace"),
    ("WaterQuality.Buffer", "waterBuffer"),
    ("WaterQuality.Effects", "waterEffects"),
    ("WaterQuality.Resolution", "waterResolution"),
    ("WaterQuality.ShadowFit", "waterShadowFit"),
    ("WaterQuality.ShadowFocus", "waterShadowFocus"),
    ("BowSheet.Grid", "bowFoamGrid"),
    ("BowSheet.ProfileBlend", "profileBlend"),
    ("BowSheet.ProfileStep", "profileStep"),
    ("BowSheet.SheetAdvection", "sheetAdvection"),
    ("BowSheet.SheetFold", "sheetFold"),
    ("BowSheet.SheetRow", "sheetRow"),
    ("BowSheet.SheetProbe", "sheetProbe"),
    ("BowSheet.SheetPoint", "sheetPoint"),
    ("BowSheet.SheetHeight", "sheetHeight"),
    ("SprayRelease.DisplacedFlow", "displacedFlow"),
    ("SprayRelease.SampleInterval", "sprayInterval"),
    ("SprayRelease.HullInterval", "hullInterval"),
    ("VesselSpray.SprayBatch", "sprayBatch"),
    ("Waterline.PortTarget", "portTarget"),
    ("Waterline.PortView", "portView"),
    ("SprayRelease.ReentryDrop", "reentryDrop"),
    ("SprayRelease.SpraySection", "spraySection"),
    ("SprayRelease.ParcelBudget", "parcelBudget"),
    ("SprayRelease.SectionDrop", "sectionDrop"),
    ("SprayRelease.ShoulderPoint", "shoulderPoint"),
    ("SprayRelease.ShoulderDrop", "shoulderDrop"),
    ("Volume.Variate", "volumeVariate"),
    ("Volume.CloudPass", "cloudPassLayout"),
    ("ReflectionBudget.Tier", "reflectionTier"),
    ("ReflectionBudget.Preset", "reflectionPreset"),
    ("ReflectionBudget.Frame", "reflectionFrame"),
    ("SprayRelease.HullAxes", "hullAxes"),
    ("SprayRelease.HullProbe", "hullProbe"),
    ("SprayRelease.KeelCrossing", "keelCrossing"),
    ("SprayRelease.WetChine", "wetChine"),
    ("SprayRelease.PlaningPower", "planingPower"),
    ("SprayRelease.PlaningDrop", "planingDrop"),
    ("SprayRelease.PontoonJet", "pontoonJet"),
    ("SprayRelease.ImpactView", "impactView"),
    ("SprayRelease.ImpactDrop", "impactDrop"),
    ("SprayRelease.PontoonDrop", "pontoonDrop"),
    ("MarineFinish.BeaconState", "beaconState"),
    ("BasinView.Layout", "basinLayout"),
    ("BasinView.HeightCode", "basinHeightCode"),
    ("BasinView.Viewport", "basinViewport"),
    ("BasinView.Preset", "basinPreset"),
    ("BasinView.Look", "basinLook"),
    ("BasinView.Fly", "basinFly"),
    ("BasinView.Orbit", "basinOrbit"),
    ("BasinView.PeriodicAxis", "basinAxis"),
    ("BasinView.ProbeCell", "basinProbe"),
    ("BasinView.Pair", "basinPair"),
    ("BasinView.Mode", "basinMode"),
    ("BasinView.Shift", "basinShift"),
    ("BasinView.Harmonic", "basinHarmonic"),
    ("BasinView.RowTerm", "basinRowTerm"),
    ("BasinView.DeckSurvey", "basinSurvey"),
    ("BasinView.DeckFace", "basinFace"),
    ("BasinView.DeckTexel", "basinTexel"),
    ("HarborField.SailingStart", "harborSailingStart"),
    ("HarborField.WreckApproach", "harborWreckApproach"),
    ("HarborField.SurveyCell", "surveyCell"),
    ("HarborField.SurveyFacet", "surveyFacet"),
    ("HarborField.SunRay", "harborSunRay"),
    ("HarborField.MoteDrift", "moteDrift"),
    ("HarborField.SwimPose", "swimPose"),
    ("HarborField.CurtainPoint", "curtainPoint"),
    ("PierView.Gangway", "pierRamp"),
    ("PierView.LandingFrame", "landingFrame"),
    ("PierView.LandingStep", "landingStep"),
    ("CoastView.Layout", "coastLayout"),
    ("CoastView.Frame", "coastFrame"),
    ("CoastView.Ribbon", "coastRibbon"),
    ("CoastView.SurveyRay", "coastSurveyRay"),
    ("CoastView.SurveyPoint", "coastSurveyPoint"),
    ("CoastView.Smooth", "coastSmooth"),
    ("CoastView.Transect", "coastTransect"),
    ("RockWash.Layout", "rockLayout"),
    ("RockWash.Frame", "rockFrame"),
    ("RockWash.Boulder", "rockBoulder"),
    ("RockWash.Face", "rockFace"),
    ("RockWash.Waterline", "rockWaterline"),
    ("RockWash.Impact", "rockImpact"),
    ("RockWash.Trace", "rockTrace"),
    ("RockWash.Advect", "rockAdvect"),
    ("RockWash.Strip", "rockStrip"),
    ("RockWash.Drop", "rockDrop"),
    ("SurfaceDetail.RevealClock", "revealClock"),
    ("SurfaceDetail.RevealSpan", "revealSpan"),
    ("TrampolineView.Weave", "trampWeave"),
    ("TrampolineView.Traveler", "trampTraveler"),
    ("TrampolineView.Panel", "trampPanel"),
    ("TrampolineView.ToeStrap", "trampToeStrap"),
    ("TrampolineView.AftStrip", "trampAftStrip"),
    ("TrampolineView.Eye", "trampEye"),
    ("TrampolineView.SheetLimits", "trampSheetLimits"),
    ("TrampolineView.Support", "trampSupport"),
    ("TrampolineView.Weight", "trampWeight"),
    ("TrampolineView.SpanContact", "trampSpanContact"),
    ("TrampolineView.Settle", "trampSettle"),
    ("TrampolineView.SheetWindow", "trampSheetWindow"),
    ("TrampolineView.SheetCoordinate", "trampSheetCoordinate"),
    ("TrampolineView.TailPoint", "trampTailPoint"),
    ("SailView.Layout", "sailLayout"),
    ("SailView.Section", "sailSection"),
    ("SailView.Batten", "sailBatten"),
    ("SailView.Panel", "sailPanel"),
    ("SailView.Station", "sailStation"),
    ("SailView.Tip", "sailTip"),
    ("SailView.Sleeve", "sailSleeve"),
    ("SailView.Seam", "sailSeam"),
    ("SailView.RibbonHinge", "sailRibbonHinge"),
    ("SailView.RibbonEdge", "sailRibbonEdge"),
    ("SailView.Pattern", "sailPattern"),
    ("SailView.Edge", "sailEdge"),
    ("SailView.Interpolate", "sailInterpolate"),
    ("SailView.Clip", "sailClip"),
    ("SailView.Texel", "sailTexel"),
    ("SailView.Pocket", "sailPocket"),
    ("SailView.Window", "sailWindow"),
    ("SailView.Stitch", "sailStitch"),
    ("SheetView.Mast", "sheetMast"),
    ("SheetView.Route", "sheetRoute"),
    ("SheetView.Knot", "sheetKnot"),
    ("HullView.Layout", "hullLayout"),
    ("HullView.Grid", "hullGrid"),
    ("HullView.Rim", "hullRim"),
    ("HullView.Corner", "hullCorner"),
    ("HullView.Station", "hullStation"),
    ("HullView.Edge", "hullEdge"),
    ("HoistView.Layout", "hoistLayout"),
    ("HoistView.Mechanism", "hoistMechanism"),
    ("HoistView.Travel", "hoistTravel"),
    ("HoistView.Frame", "hoistFrame"),
    ("HoistView.Pose", "hoistPose"),
    ("HoistView.Magnet", "hoistMagnet"),
    ("HoistView.Capture", "hoistCapture"),
    ("HoistView.Rotation", "hoistRotation"),
    ("HoistView.Transform", "hoistTransform"),
    ("HoistView.Rider", "hoistRider"),
    ("HoistView.Port", "hoistPort"),
    ("PathView.Section", "pathSection"),
    ("PathView.Segment", "pathSegment"),
    ("PathView.Pin", "pathPin"),
    ("PathView.Axes", "pathAxes"),
    ("SceneFrame.Direction", "sceneDirection"),
    ("SceneFrame.Enu", "sceneEnu"),
    ("SceneFrame.Optical", "sceneOptical"),
    ("SceneFrame.LinkAxis", "sceneLinkAxis"),
    ("SceneFrame.Heading", "sceneHeading"),
    ("SceneFrame.Attitude", "sceneAttitude"),
    ("SceneFrame.ReadLayout", "sceneReadLayout"),
    ("SceneFrame.PoseRange", "scenePoseRange"),
    ("SceneFrame.PacketRows", "scenePacketRows"),
    ("SceneFrame.FrameSize", "sceneFrameSize"),
    ("SceneFrame.RenderSlot", "sceneRenderSlot"),
    ("SceneFrame.Fallback", "sceneFallback"),
    ("CameraView.Tracking", "cameraTracking"),
    ("CameraView.Waterline", "cameraWaterline"),
    ("CameraView.ShoreMount", "cameraShoreMount"),
    ("CameraView.VesselMount", "cameraVesselMount"),
    ("CameraView.LinkMount", "cameraLinkMount"),
    ("CameraView.Eye", "cameraEye"),
    ("CameraView.Preset", "cameraPreset"),
    ("CameraView.Adjustment", "cameraAdjustment"),
    ("CameraView.Selection", "cameraSelection"),
    ("CameraView.Motion", "cameraMotion"),
    ("CameraView.Clearance", "cameraClearance"),
    ("CameraView.Pan", "cameraPan"),
    ("CameraView.Shortcut", "cameraShortcut"),
    ("CameraView.FramePair", "cameraFramePair"),
    ("CameraView.FrameBlend", "cameraFrameBlend"),
    ("CameraView.Gesture", "cameraGesture"),
    ("CameraView.Placement", "cameraPlacement"),
    ("CameraView.Rotate", "cameraRotate"),
    ("CameraView.Aim", "cameraAim"),
    ("CameraView.Zoom", "cameraZoom"),
    ("CameraView.Framing", "cameraFraming"),
    ("CameraView.Lens", "cameraLens"),
    ("CameraView.Orbit", "cameraOrbit"),
    ("CameraView.Reflection", "cameraReflection"),
    ("CameraView.Capture", "cameraCapture"),
    ("CameraView.Transmission", "cameraTransmission"),
    ("CameraView.WaveClip", "cameraWaveClip"),
    ("CameraView.ObliqueClip", "cameraObliqueClip"),
    ("CameraView.Depth", "cameraDepth"),
    ("CameraView.Glass", "cameraGlass"),
    ("CameraView.Mirror", "cameraMirror"),
    ("CameraView.WorldZoom", "cameraWorldZoom"),
    ("CameraView.WorldFocus", "cameraWorldFocus"),
    ("CameraView.WorldOrbit", "cameraWorldOrbit"),
    ("CameraView.WorldLens", "cameraWorldLens"),
    ("CameraView.WorldFrame", "cameraWorldFrame"),
    ("CameraView.WorldEye", "cameraWorldEye"),
    ("CameraView.Pointer", "cameraPointer"),
    ("CameraView.SurfaceHit", "cameraSurfaceHit"),
    ("CameraView.WorldDirection", "cameraWorldDirection"),
    ("CameraView.LocalTarget", "cameraLocalTarget"),
    ("GeographicView.Site", "geoSite"),
    ("GeographicView.Axis", "geoAxis"),
    ("GeographicView.Displacement", "geoDisplacement"),
    ("GeographicView.Marker", "geoMarker"),
    ("GeographicView.PickRay", "geoPickRay"),
    ("GeographicView.Arc", "geoArc"),
    ("GeographicView.Support", "geoSupport"),
    ("WorldTiles.Profile", "tileProfile"),
    ("WorldTiles.Envelope", "tileEnvelope"),
    ("WorldTiles.Footprint", "tileFootprint"),
    ("WorldTiles.Choice", "tileChoice"),
    ("WorldTiles.Queue", "tileQueue"),
    ("WorldTiles.Obstacle", "tileObstacle"),
    ("WorldTiles.ShoreBounds", "shoreBounds"),
    ("WorldTiles.ShoreCell", "shoreCell"),
    ("WorldTiles.ShoreContact", "shoreContact"),
    ("WorldTiles.Spawn", "tileSpawn"),
    ("WorldTiles.Surface", "tileSurface"),
    ("WorldTiles.Preview", "tilePreview"),
    ("WorldTiles.ActorTick", "actorTick"),
    ("WorldTiles.Viewport", "sceneViewport"),
    ("GeographicView.Ground", "geoGround"),
    ("CruiserWater.CruiserStation", "cruiserStation"),
    ("CruiserWater.CruiserSection", "cruiserSection"),
    ("CruiserWater.CruiserVertex", "cruiserVertex"),
    ("CruiserWater.BottomFixture", "bottomFixture"),
    ("CruiserWater.DeckHit", "deckHit"),
    ("FloodSurface.Forcing", "floodForcing"),
    ("FloodSurface.Grid", "floodGrid"),
    ("FloodSurface.Frame", "floodFrame"),
    ("FloodSurface.Cover", "floodCover"),
    ("FloodSurface.Column", "floodColumn"),
    ("FloodSurface.Drain", "floodDrain"),
    ("FloodSurface.Drawdown", "floodDrawdown"),
    ("FloodSurface.Step", "floodStep"),
    ("FloodSurface.Exchange", "floodExchange"),
    ("FloodSurface.Datum", "floodDatum"),
    ("FloodSurface.Vertex", "floodVertex"),
    ("FloodSurface.Runnel", "floodRunnel"),
    ("CruiserRig.Downlight", "cruiserDownlight"),
    ("CruiserRig.Foil", "cruiserFoil"),
    ("CruiserRig.Blade", "cruiserBlade"),
    ("CruiserRig.Leg", "cruiserLeg"),
    ("CruiserRig.Helm", "cruiserHelm"),
    ("CruiserRig.Drive", "cruiserDrivePose"),
    ("CruiserRig.Breach", "cruiserBreach"),
    ("CruiserRig.Inflow", "cruiserInflow"),
    ("DeckMotion.Pose", "deckPose"),
    ("DeckMotion.PlanarRates", "deckPlanarRates"),
    ("DeckMotion.Twist", "deckTwist"),
];

// These bindings return a scalar or write into a caller-owned buffer in hot loops.
const BUFFERED_CONTROLS: &[(&str, &str)] = &[
    ("SubmergedLamp.Capture", "lampCapture"),
    ("SubmergedLamp.Projector", "lampProjector"),
    ("SubseaParticles.ParticleLayout", "particleLayout"),
    ("SubseaParticles.SiltSeed", "siltSeed"),
    ("SubseaParticles.SiltFrame", "siltFrame"),
    ("SubseaParticles.SiltCoordinate", "siltCoordinate"),
    ("SubseaParticles.PropellerSpin", "propellerSpin"),
    ("SubseaParticles.BubbleJet", "bubbleJet"),
    ("SubseaParticles.BubbleOutlet", "bubbleOutlet"),
    ("SubseaParticles.BubbleWet", "bubbleWet"),
    ("SubseaParticles.BubbleSeed", "bubbleSeed"),
    ("SubseaParticles.BubbleStep", "bubbleStep"),
];

pub(crate) fn material_controls(
    session: &mut rumoca_compile::Session,
    path: &str,
    glsl: &mut String,
) -> anyhow::Result<()> {
    use std::fmt::Write;
    for (class, name) in [
        (
            "RumPakStd.Entities.Hobie16.Rigging.BattenCaps",
            "battenCaps",
        ),
        ("RumPakStd.Worlds.Ocean.Harbor.Cavern.Survey", "caveSurvey"),
        (
            "RumPakStd.Worlds.Ocean.Harbor.SwimmerFrame.WakeLayout",
            "swimmerLayout",
        ),
        (
            "RumPakStd.Worlds.Ocean.Harbor.Walkway.Columns",
            "walkwayColumns",
        ),
        (
            "RumPakStd.Worlds.Ocean.Harbor.WreckPassage.Survey",
            "wreckRoutes",
        ),
        (
            "Rumoca.Marine.Sailing.SailPlan.Telemetry",
            "sailingTelemetry",
        ),
        (
            "RumPakStd.Entities.Piccard.PiccardSolids.Survey",
            "piccardSurvey",
        ),
    ] {
        let table = crate::flight::recording_table(session, class)?;
        writeln!(glsl, "export const {name} = {table};")?;
    }
    let controls = |bindings: &'static [(&str, &str)]| {
        bindings
            .iter()
            .map(|&(class, name)| (format!("Rumoca.Rendering.{class}"), name.to_owned()))
    };
    let plans = controls(CONTROLS).chain([
        (
            "RumPakStd.Entities.Piccard.PiccardSolids.Duct".into(),
            "piccardDuct".into(),
        ),
        (
            "RumPakStd.Entities.Piccard.Breach.Response".into(),
            "piccardFlood".into(),
        ),
    ]);
    for ((model, name), reusable) in plans
        .chain(crate::island::controls())
        .map(|binding| (binding, false))
        .chain(controls(BUFFERED_CONTROLS).map(|binding| (binding, true)))
    {
        control(session, path, glsl, &model, &name, reusable)?;
    }
    Ok(())
}

pub(crate) fn control(
    session: &mut rumoca_compile::Session,
    path: &str,
    glsl: &mut String,
    model: &str,
    name: &str,
    reusable: bool,
) -> anyhow::Result<()> {
    use crate::materials::{Language, program, slots};
    use anyhow::Context;
    use std::fmt::Write;
    let (plan, inputs, fields) = crate::models::material(session, model, path)?;
    let steps = plan["steps"]
        .as_array()
        .context("missing material controls")?;
    let parameters = slots(&plan, &inputs)?;
    let mut results = slots(&plan, &fields)?;
    let dest = if reusable && results.len() > 1 {
        "out,"
    } else {
        ""
    };
    writeln!(
        glsl,
        "export function {name}({dest}{}) {{",
        parameters.join(",")
    )?;
    program(
        glsl,
        steps,
        parameters,
        model,
        Language::Javascript,
        &mut results,
    )?;
    if reusable {
        if let [scalar] = results.as_slice() {
            writeln!(glsl, "  return {scalar};\n}}")?;
            return Ok(());
        }
        for (field, value) in fields.split_whitespace().zip(results) {
            writeln!(glsl, "  out.{field} = {value};")?;
        }
        writeln!(glsl, "  return out;\n}}")?;
        return Ok(());
    }
    let properties = fields
        .split_whitespace()
        .zip(results)
        .map(|(field, value)| format!("{field}:{value}"))
        .collect::<Vec<_>>();
    writeln!(glsl, "  return {{{}}};\n}}", properties.join(","))?;
    Ok(())
}

fn finishes(env: &minijinja::Environment<'_>, glsl: &mut String) -> anyhow::Result<()> {
    use std::fmt::Write;
    let hooks = finish_hooks(
        env,
        &[
            "bubble",
            "bubbleAlpha",
            "basinVertex",
            "basinTile",
            "basinPoint",
            "basinFragment",
            "basinDiffuse",
            "flagBacklight",
            "sailVertex",
            "sailFragment",
            "sailColor",
            "denticleColor",
            "beaconVertex",
            "beaconFragment",
            "wreckFragment",
            "revealVertex",
            "revealWire",
            "revealSurface",
            "deck",
            "deckColor",
            "glass",
            "glassColor",
            "acrylic",
            "cabin",
            "cabinVertex",
            "cabinPoint",
            "cabinColor",
            "gelcoat",
            "gelcoatColor",
            "panel",
            "panelPoint",
            "meshPoint",
            "panelVertex",
            "panelColor",
            "panelRoughness",
            "pool",
            "poolVertex",
            "poolPoint",
            "poolNormal",
            "poolColor",
        ],
    )?;
    let binder = rumoca_adapter_threejs::STOCK_FINISH;
    let source = env.render_str(binder, minijinja::context!(hooks))?;
    writeln!(glsl, "{source}")?;
    Ok(())
}

fn finish_hooks(
    env: &minijinja::Environment<'_>,
    stages: &[&'static str],
) -> anyhow::Result<std::collections::BTreeMap<&'static str, String>> {
    let source = rumoca_adapter_threejs::MARINE_FINISH;
    let mut hooks = std::collections::BTreeMap::new();
    for &stage in stages {
        let binding = env.render_str(source, minijinja::context!(stage))?;
        anyhow::ensure!(
            !binding.trim().is_empty(),
            "missing marine material binding {stage}"
        );
        hooks.insert(stage, binding);
    }
    Ok(hooks)
}
