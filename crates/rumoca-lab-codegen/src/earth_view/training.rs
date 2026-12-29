// SPDX-License-Identifier: Apache-2.0
//! Compile the shared training cues and bind the independently packaged policy evaluator.
use crate::{
    Outputs, materials,
    models::{MATERIAL_PLAN, material},
};
use anyhow::{Context, Result};
use rumoca_compile::Session;
use std::fmt::Write;

pub(super) fn generate(
    session: &mut Session,
    outputs: &Outputs,
    stages: &mut minijinja::Environment<'_>,
    out: &mut String,
) -> Result<()> {
    let target = outputs.root.join(MATERIAL_PLAN);
    let path = target.to_str().context("non-Unicode material plan")?;
    for name in [
        "FleetSurface",
        "SwellVertex",
        "SwellPixel",
        "SwellGrid",
        "PoseColumn",
    ] {
        let class = format!("Rumoca.Rendering.TrainingView.{name}");
        let (plan, inputs, fields) = material(session, &class, path)?;
        let code = materials::emit(&plan, &format!("ev{name}"), &inputs, &fields, false)?;
        stages.add_global(name, code);
    }
    for name in ["SwellVector", "DecisionReturn"] {
        scalar(session, path, name, out)?;
    }
    let adapter = rumoca_adapter_threejs::TRAINING;
    for stage in [
        "FleetPosition",
        "FleetColor",
        "PosePalette",
        "TrainingWaveVertexStage",
        "TrainingWaveFragmentStage",
        "TrainingGridVertexStage",
        "TrainingGridFragmentStage",
    ] {
        let shader = stages.render_str(adapter, minijinja::context!(stage))?;
        writeln!(out, "const {stage} = {};", serde_json::to_string(&shader)?)?;
    }
    out.push_str(&stages.render_str(adapter, minijinja::context!(stage => "bind"))?);
    out.push_str(include_str!(
        "../../targets/material/diver-dispatch.wgsl.jinja"
    ));
    Ok(())
}

fn scalar(session: &mut Session, path: &str, name: &str, out: &mut String) -> Result<()> {
    let class = format!("Rumoca.Rendering.TrainingView.{name}");
    let (plan, inputs, fields) = material(session, &class, path)?;
    let steps = plan["steps"]
        .as_array()
        .context("missing training equations")?;
    let inputs = materials::slots(&plan, &inputs)?;
    let mut result = materials::slots(&plan, &fields)?;
    let parameters = inputs.join(",");
    if name == "SwellVector" {
        writeln!(
            out,
            "export function packSwellVector({parameters}, data, offset) {{"
        )?;
    } else {
        writeln!(out, "export function decisionReturn({parameters}) {{")?;
    }
    materials::program(
        out,
        steps,
        inputs,
        name,
        materials::Language::Javascript,
        &mut result,
    )?;
    if name == "SwellVector" {
        writeln!(
            out,
            "  data[offset]={}; data[offset+1]={};\n}}",
            result[0], result[1]
        )?;
    } else {
        writeln!(out, "  return {};\n}}", result[0])?;
    }
    Ok(())
}
