//! Ocean sky bindings shared by the raster environment and water ray pass.
use crate::materials::{Language, program, slots};
use crate::models::compile;
use anyhow::{Context, Result};
use rumoca_compile::Session;
use std::fmt::Write;

pub(crate) const ABI: &[&str] = &[
    "Rumoca.Rendering.OceanCloud.VaporLookup",
    "Rumoca.Rendering.OceanCloud.SkyLookup",
    "Rumoca.Rendering.OceanCloud.SkyComposite",
    "Rumoca.Rendering.OceanCloud.CloudDirection",
    "Rumoca.Rendering.OceanCloud.CloudInterval",
    "Rumoca.Rendering.OceanCloud.CloudSample",
    "Rumoca.Rendering.OceanCloud.CloudOctaves",
    "Rumoca.Rendering.OceanCloud.CloudDensity",
    "Rumoca.Rendering.OceanCloud.CloudTransfer",
    "Rumoca.Rendering.OceanCloud.CloudResolve",
];

/// The host compares the projected motion before scheduling a new cloud map.
pub(crate) fn cloud_motion(session: &mut Session, path: &str, out: &mut String) -> Result<()> {
    let class = "Rumoca.Rendering.OceanCloud.CloudMotion";
    let plan = serde_json::from_str(&compile(session, class, path)?)?;
    let inputs = slots(&plan, "drift")?;
    let mut target = slots(&plan, "offset_m")?;
    let steps = plan["steps"].as_array().context("Missing cloud motion")?;
    writeln!(out, "export function cloudShift({}) {{", inputs[0])?;
    program(out, steps, inputs, class, Language::Javascript, &mut target)?;
    writeln!(out, "  return {};\n}}", target[0])?;
    Ok(())
}
