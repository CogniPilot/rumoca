//! Replay the generated Euler kernels using the captured solver outputs.

use super::{
    Arg, Buffers, DOFS, JOINTS, Layout, MASS_ENTRIES, Result, Stage, WORD, check_outputs,
    field_names, init_state, kernel, load_constants, read_samples, upload_inputs,
};
use rumoca_exec_cuda::CudaDriver;
use std::{fs::File, io::BufReader, path::Path};

const INPUTS: Layout = &[("qacc", DOFS), ("step_acceleration", DOFS), ("overflow", 1)];
pub(super) const OUTPUTS: Layout = &[
    ("damping_derivative", DOFS),
    ("damped_mass", MASS_ENTRIES),
    ("qpos", super::QPOS),
    ("qvel", DOFS),
    ("time", 1),
    ("overflow", 1),
];
const EULER_STATE: Layout = &[
    ("damping_derivative", DOFS),
    ("damped_mass", MASS_ENTRIES),
    ("time", 1),
    ("euler_status", 1),
];

pub(super) struct Trace {
    inputs: BufReader<File>,
    outputs: BufReader<File>,
    pub(super) warn_badqacc: bool,
}

impl Trace {
    pub(super) fn open(
        root: &Path,
        manifest: &serde_json::Value,
        worlds: usize,
    ) -> Result<Option<Self>> {
        match (manifest.get("euler_inputs"), manifest.get("euler_outputs")) {
            (None, None) => Ok(None),
            (Some(inputs), Some(outputs))
                if *inputs == field_names(INPUTS)? && *outputs == field_names(OUTPUTS)? =>
            {
                Ok(Some(Self {
                    inputs: read_samples(root, "euler-inputs.bin", INPUTS, worlds)?,
                    outputs: read_samples(root, "euler-outputs.bin", OUTPUTS, worlds)?,
                    warn_badqacc: manifest["warn_badqacc"]
                        .as_bool()
                        .ok_or("missing Euler diagnostic mode")?,
                }))
            }
            _ => Err("unexpected SONIC 089 Euler archive layout".into()),
        }
    }

    pub(super) fn upload(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        resident_acceleration: bool,
    ) -> Result<()> {
        if resident_acceleration {
            upload_inputs(driver, buffers, &mut self.inputs, &INPUTS[..1])?;
            self.inputs
                .seek_relative((DOFS * buffers.worlds * WORD) as i64)?;
            return upload_inputs(driver, buffers, &mut self.inputs, &INPUTS[2..]);
        }
        upload_inputs(driver, buffers, &mut self.inputs, INPUTS)
    }

    pub(super) fn check(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
    ) -> Result<usize> {
        let mut status = vec![0; WORD * buffers.worlds];
        driver.copy_bytes_d2h(&mut status, buffers["euler_status"])?;
        if status.iter().any(|&byte| byte != 0) {
            return Err(format!("SONIC 089 Euler stage fault at step {step}").into());
        }
        check_outputs(driver, buffers, &mut self.outputs, step, OUTPUTS)
    }
}

pub(super) fn load_buffers(driver: &CudaDriver, root: &Path, buffers: &mut Buffers) -> Result<()> {
    load_constants(driver, root, &[("timestep", 1)], buffers)?;
    init_state(driver, INPUTS, buffers)?;
    init_state(driver, EULER_STATE, buffers)
}

pub(super) fn schedule(buffers: &Buffers, warn: bool) -> [Stage; 6] {
    let p = |field| Arg::Address(buffers[field]);
    let count = || Arg::Unsigned(1);
    let workspace = || Arg::Address(0);
    let launch =
        |symbol, rows, args| Stage::Kernel(kernel(buffers.worlds, "euler", symbol, rows, args));
    [
        launch(
            "Agibot089EulerDampingDerivative",
            DOFS,
            vec![
                p("dof_damping"),
                count(),
                p("dof_dampingpoly"),
                count(),
                p("qvel"),
                p("damping_derivative"),
                p("euler_status"),
                workspace(),
            ],
        ),
        Stage::Copy {
            source: buffers["M"],
            destination: buffers["damped_mass"],
            bytes: buffers.worlds * MASS_ENTRIES * WORD,
        },
        launch(
            "Agibot089EulerDampingDiagonal",
            DOFS,
            vec![
                p("timestep"),
                count(),
                p("M_rownnz"),
                p("M_rowadr"),
                p("damping_derivative"),
                p("damped_mass"),
                p("euler_status"),
                workspace(),
            ],
        ),
        launch(
            "Agibot089EulerVelocity",
            DOFS,
            vec![
                p("timestep"),
                count(),
                p("qvel"),
                p("qacc"),
                p("step_acceleration"),
                Arg::Float32(1.0),
                Arg::Boolean(warn),
                p("qvel"),
                p("overflow"),
                p("euler_status"),
                workspace(),
            ],
        ),
        launch(
            "Agibot089EulerPosition",
            JOINTS,
            vec![
                p("timestep"),
                count(),
                p("jnt_type"),
                p("jnt_qposadr"),
                p("jnt_dofadr"),
                p("qpos"),
                p("qvel"),
                Arg::Float32(1.0),
                p("qpos"),
                p("euler_status"),
                workspace(),
            ],
        ),
        launch(
            "Agibot089EulerTime",
            1,
            vec![
                p("timestep"),
                count(),
                p("time"),
                p("time"),
                p("euler_status"),
                workspace(),
            ],
        ),
    ]
}
