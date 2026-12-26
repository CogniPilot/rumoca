//! Additional bindings for the pinned SONIC 089 smooth-force replay.

use super::{
    Buffers, DOFS, Layout, Result, check_outputs, field_names, init_state, load_constants,
    policy_bridge::Bridge,
    read_samples,
    resident::{FORCE_CONSTANTS, FORCE_OUTPUTS, FORCE_SCRATCH, MOTORS},
    upload_inputs,
};
use rumoca_exec_cuda::CudaDriver;
use std::{fs::File, io::BufReader, path::Path};

const INPUTS: Layout = &[("qvel", DOFS), ("ctrl", MOTORS), ("qfrc_applied", DOFS)];
pub(crate) struct Trace {
    inputs: BufReader<File>,
    outputs: BufReader<File>,
}

impl Trace {
    pub(crate) fn open(
        root: &Path,
        manifest: &serde_json::Value,
        worlds: usize,
    ) -> Result<Option<Self>> {
        match (manifest.get("force_inputs"), manifest.get("force_outputs")) {
            (None, None) => Ok(None),
            (Some(inputs), Some(outputs))
                if *inputs == field_names(INPUTS)? && *outputs == field_names(FORCE_OUTPUTS)? =>
            {
                Ok(Some(Self {
                    inputs: read_samples(root, "force-inputs.bin", INPUTS, worlds)?,
                    outputs: read_samples(root, "force-outputs.bin", FORCE_OUTPUTS, worlds)?,
                }))
            }
            _ => Err("unexpected SONIC 089 force archive layout".into()),
        }
    }

    pub(crate) fn upload(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
        continuing: bool,
        bridge: Option<&mut Bridge>,
    ) -> Result<usize> {
        let compared = if continuing {
            check_outputs(driver, buffers, &mut self.inputs, step, &INPUTS[..1])?
        } else {
            upload_inputs(driver, buffers, &mut self.inputs, &INPUTS[..1])?;
            0
        };
        if let Some(bridge) = bridge {
            bridge.stage_controls(driver, buffers, &mut self.inputs)?;
        } else {
            upload_inputs(driver, buffers, &mut self.inputs, &INPUTS[1..2])?;
        }
        upload_inputs(driver, buffers, &mut self.inputs, &INPUTS[2..])?;
        Ok(compared)
    }

    pub(crate) fn check(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
    ) -> Result<usize> {
        check_outputs(driver, buffers, &mut self.outputs, step, FORCE_OUTPUTS)
    }
}

pub(crate) fn load_buffers(driver: &CudaDriver, root: &Path, buffers: &mut Buffers) -> Result<()> {
    load_constants(driver, root, FORCE_CONSTANTS, buffers)?;
    for layout in [INPUTS, FORCE_OUTPUTS, FORCE_SCRATCH] {
        init_state(driver, layout, buffers)?;
    }
    Ok(())
}
