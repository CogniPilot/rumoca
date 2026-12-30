//! Browser entry points for the checked scalar plans of the aircraft display.
use crate::{
    Outputs,
    materials::{Language, program, slots},
    models::{MATERIAL_PLAN, compile, material},
};
use anyhow::{Context, Result, ensure};
use rumoca_compile::Session;
use rumoca_core::{Expression, Literal, OpUnary};
use serde_json::Value;
use std::fmt::Write;

pub(crate) const COMBAT_VIEW: &[&str] = &["ImpactEvent", "ImpactMotion", "SpectatorFrame"];

pub(crate) const FLEET_SETUP: &[&str] = &[
    "FleetPlan",
    "FleetTeam",
    "FleetSeat",
    "FleetPlacement",
    "FleetSlot",
    "FleetCamera",
    "FleetRate",
    "FleetDeparture",
    "FleetDispatch",
    "FleetNotice",
    "FleetEmitter",
    "CannonFlash",
];

pub(crate) const MATCH_AUDIO: &[&str] = &[
    "SoundFrame",
    "SoundBurst",
    "SoundShot",
    "SoundEvent",
    "RadioContact",
    "RadioReply",
    "RadioClip",
    "RadioRoster",
    "RadioListener",
    "RadioCycle",
    "RadioRequest",
    "RadioDraw",
    "RadioPick",
    "MatchStatus",
    "MatchDamage",
    "MatchNotice",
];

const MODELS: &[(&str, &str, &str)] = &[
    (
        "FlightReport",
        "health previousHealth engine threat previousThreat departing previousDeparting trackingTarget previousTracking firing previousFiring hasTarget previousTarget terrain previousTerrain",
        "hit fire incoming clear airborne tracking guns contact closeCall",
    ),
    (
        "ImpactSelection",
        "burst part previousStrength interval",
        "strength side",
    ),
    (
        "FlightExercise",
        "rollDraw pathDraw speedDraw",
        "bank path speed",
    ),
];

fn fields(names: &str, values: &[String]) -> String {
    names
        .split_whitespace()
        .zip(values)
        .map(|(name, value)| format!("{name}: {value}"))
        .collect::<Vec<_>>()
        .join(", ")
}

pub(crate) fn function(
    out: &mut String,
    plan: &Value,
    model: &str,
    inputs: &str,
    outputs: &str,
) -> Result<()> {
    write!(out, "export ")?;
    local_function(out, plan, model, inputs, outputs)
}

pub(super) fn local_function(
    out: &mut String,
    plan: &Value,
    model: &str,
    inputs: &str,
    outputs: &str,
) -> Result<()> {
    let steps = plan["steps"]
        .as_array()
        .context("Expected display equations")?;
    let parameters = slots(plan, inputs)?;
    let mut results = slots(plan, outputs)?;
    ensure!(
        parameters.iter().all(|p| p.starts_with('p')),
        "{model} expects scalar inputs"
    );
    ensure!(
        results
            .iter()
            .all(|y| steps.iter().any(|s| s.get(y).is_some())),
        "{model} has an unassigned output"
    );
    writeln!(
        out,
        "function {model}({{ {} }}) {{",
        fields(inputs, &parameters)
    )?;
    program(
        out,
        steps,
        parameters,
        model,
        Language::Javascript,
        &mut results,
    )?;
    writeln!(out, "  return {{ {} }};\n}}", fields(outputs, &results))?;
    Ok(())
}

fn table(value: &Expression) -> Result<Value> {
    match value {
        Expression::Array { elements, .. } => Ok(Value::Array(
            elements.iter().map(table).collect::<Result<_>>()?,
        )),
        Expression::Literal {
            value: Literal::String(s),
            ..
        } => Ok(Value::from(s.as_str())),
        Expression::Literal {
            value: Literal::Real(x),
            ..
        } => Ok(Value::from(*x)),
        Expression::Literal {
            value: Literal::Integer(x),
            ..
        } => Ok(Value::from(*x)),
        Expression::Unary {
            op: OpUnary::Minus,
            rhs,
            ..
        } => Ok(Value::from(
            -table(rhs)?.as_f64().context("Expected a numeric literal")?,
        )),
        _ => anyhow::bail!("Expected a literal in the Modelica table"),
    }
}

/// Emit the airport's call index unchanged for the two sound hosts.
pub(crate) fn tower(session: &mut Session) -> Result<String> {
    let name = "RumPakStd.Worlds.PurdueAirport.Tower.Recordings";
    Ok(serde_json::to_string(&recording_table(session, name)?)?)
}

pub(super) fn recording_table(session: &mut Session, name: &str) -> Result<Value> {
    let flat = session
        .compile_model_flat_strict_reachable_uncached_with_recovery(name)
        .map_err(anyhow::Error::msg)?;
    let mut result = serde_json::Map::new();
    for (name, var) in &flat.variables {
        let value = var
            .binding
            .as_ref()
            .context("Missing Modelica table field")?;
        result.insert(name.as_str().to_owned(), table(value)?);
    }
    Ok(Value::Object(result))
}

pub(crate) fn render(session: &mut Session, outputs: &Outputs, banks: &str) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let target = target.to_str().context("Non-Unicode display target")?;
    let mut out = String::from("// Generated from Modelica by rumoca-lab-codegen\n");
    crate::materials::browser_intrinsics(&mut out);
    writeln!(out, "export const radioBanks = Object.freeze({banks});")?;
    writeln!(
        out,
        "export const tower = Object.freeze({});",
        tower(session)?
    )?;
    let browser = ["FleetAddition", "FleetPublication", "SurfaceEmitter"];
    for name in FLEET_SETUP.iter().copied().chain(browser) {
        let class = format!("RumPakStd.Entities.F16.FleetSetup.{name}");
        let (plan, inputs, outputs) = material(session, &class, target)?;
        function(&mut out, &plan, name, &inputs, &outputs)?;
    }
    let browser = ["VoiceCast", "VoicePreview", "SpeechRequest"];
    for name in MATCH_AUDIO.iter().copied().chain(browser) {
        let class = format!("RumPakStd.Entities.F16.MatchAudio.{name}");
        let (plan, inputs, outputs) = material(session, &class, target)?;
        function(&mut out, &plan, name, &inputs, &outputs)?;
    }
    for model in ["PanelPointer", "FlightStart", "TowerExchange"] {
        let class = format!("Rumoca.GUI.Instruments.{model}");
        let (plan, inputs, outputs) = material(session, &class, target)?;
        function(&mut out, &plan, model, &inputs, &outputs)?;
    }
    for &(model, inputs, fields) in MODELS {
        let class = format!("RumPakStd.Entities.F16.{model}");
        let plan = serde_json::from_str(&compile(session, &class, target)?)?;
        function(&mut out, &plan, model, inputs, fields)?;
    }
    for model in [
        "RadioAdmission",
        "RadioValidity",
        "FleetClock",
        "FleetDeadline",
        "FleetObservation",
        "FleetComponent",
        "FleetMount",
        "FleetPiece",
        "FleetBatches",
    ] {
        let class = format!("RumPakStd.Entities.F16.{model}");
        let (plan, inputs, outputs) = material(session, &class, target)?;
        function(&mut out, &plan, model, &inputs, &outputs)?;
    }
    for (package, model) in [
        ("LampView", "RoadSignals"),
        ("LampView", "RoadOptics"),
        ("FlightMaterial", "BreakupEmitter"),
        ("FlightMaterial", "WakeLayout"),
        ("FlightMaterial", "MotorWake"),
        ("FlowProjection", "FlowBounds"),
        ("FlowProjection", "ImpactBounds"),
        ("FlowProjection", "FlowLight"),
        ("Volume", "Proxy"),
        ("FlightPresentation", "PilotCue"),
        ("FlightPresentation", "FormationFrame"),
        ("FlightPresentation", "FlightSample"),
        ("FlightPresentation", "ExhaustHeat"),
        ("FlightPresentation", "EffectFrame"),
        ("FlightPresentation", "BreakupEvent"),
        ("FlightPresentation", "BreakupPiece"),
        ("FlightPresentation", "FragmentStart"),
        ("FlightPresentation", "FragmentFrame"),
        ("FlightPresentation", "FragmentSupport"),
        ("FlightPresentation", "DamageBinding"),
        ("FlightPresentation", "DamageRay"),
        ("FlightPresentation", "DamageStamp"),
    ]
    .into_iter()
    .chain(COMBAT_VIEW.iter().map(|&name| ("FlightPresentation", name)))
    {
        let class = format!("Rumoca.Rendering.{package}.{model}");
        let (plan, inputs, outputs) = material(session, &class, target)?;
        function(&mut out, &plan, model, &inputs, &outputs)?;
    }
    outputs.write("packages/lab/viewer/generated/flight.mjs", out)
}
