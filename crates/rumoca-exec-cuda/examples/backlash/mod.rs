// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One synchronized graph replay for an isolated or concatenated stage check.
//! Parent simulations retain the individual plans and their captured graph.

#![allow(unsafe_code)]

pub(crate) mod bindings;
mod box_mesh;
pub(crate) mod broadphase;
mod constraint;
mod forces;
mod heightfield;
mod inertia;
mod integration;
mod kinematics;
mod newton;
mod sensors;

use bindings::Bindings;
pub(crate) use bindings::Result;
use box_mesh::{BoxMesh, Meshes, Workers};
use broadphase::Broadphase;
use constraint::BacklashConstraint;
use forces::BacklashForces;
use heightfield::HeightField;
use inertia::BacklashInertia;
use integration::BacklashIntegration;
use kinematics::Kinematics;
use newton::BacklashNewton;
use rumoca_exec_cuda::{CudaDriver, CudaGraph};
use sensors::Sensors;
use serde::Deserialize;
use std::ffi::{CStr, c_char, c_void};
use std::panic::catch_unwind;
use std::path::PathBuf;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Advancement {
    step: PathBuf,
    inertia: PathBuf,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Timing {
    repeats: u32,
    output: PathBuf,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Request {
    buffers: Bindings,
    #[serde(default)]
    reuse_contacts: bool,
    #[serde(default)]
    reset_weights: bool,
    #[serde(default)]
    workers: Workers,
    timing: Option<Timing>,
    kinematics: Option<PathBuf>,
    forces: Option<PathBuf>,
    inertia: Option<PathBuf>,
    broadphase: Option<PathBuf>,
    #[serde(rename = "box-mesh")]
    box_mesh: Option<PathBuf>,
    heightfield: Option<PathBuf>,
    constraint: Option<PathBuf>,
    newton: Option<PathBuf>,
    sensors: Option<PathBuf>,
    integration: Option<Advancement>,
}

impl Request {
    /// The caller owns the external context, live stream, arrays and modules.
    unsafe fn replay(self, driver: &CudaDriver, raw: *mut c_void) -> Result<()> {
        // SAFETY: the FFI contract requires a live explicit CUDA stream.
        let stream = unsafe { driver.external_stream(raw)? };
        driver.stream_synchronize(stream)?;
        let before = self
            .timing
            .as_ref()
            .map(|_| driver.free_device_bytes())
            .transpose()?;
        let graph = if self.reset_weights {
            self.validate(None)?;
            self.reset_graph(driver)?.ok_or("missing rest graph")?
        } else {
            self.graphs(driver, None)?.0
        };
        // SAFETY: the request and device arrays remain live until completion.
        unsafe { graph.enqueue(stream)? };
        driver.stream_synchronize(stream)?;
        self.check(driver)?;
        if let (Some(timing), Some(before)) = (self.timing.as_ref(), before) {
            let after = driver.free_device_bytes()?;
            println!("Device free bytes before binding {before}, after warmup {after}");
            let mut timer = driver.graph_timer()?;
            let mut samples = Vec::new();
            for _ in 0..timing.repeats {
                // SAFETY: same buffers as the warmup. Broadphase rebuilds
                // both queues before each read of the immutable geometry.
                let elapsed = unsafe { timer.measure(&graph, stream)? };
                self.check(driver)?;
                samples.push(elapsed.as_secs_f64() * 1e6);
            }
            let file = std::fs::File::create_new(&timing.output)?;
            serde_json::to_writer(file, &samples)?;
        }
        Ok(())
    }

    pub(crate) fn check(&self, driver: &CudaDriver) -> Result<()> {
        let mut status = [0; 4];
        driver.copy_bytes_d2h(&mut status, self.buffers.data_i32("status", &[1])?)?;
        let code = i32::from_ne_bytes(status);
        if code != 0 {
            return Err(format!("Backlash device error {code}").into());
        }
        Ok(())
    }

    fn validate(&self, training_worlds: Option<u32>) -> Result<()> {
        let b = &self.buffers;
        b.validate()?;
        if self.reuse_contacts && training_worlds.is_none() {
            return Err("geometry reuse requires the complete live plant".into());
        }
        if let Some(timing) = self.timing.as_ref()
            && (training_worlds.is_some()
                || self.broadphase.is_none()
                || self.kinematics.is_some()
                || self.forces.is_some()
                || self.inertia.is_some()
                || self.constraint.is_some()
                || self.newton.is_some()
                || self.sensors.is_some()
                || self.integration.is_some()
                || !(1..=1000).contains(&timing.repeats))
        {
            return Err("timing requires a collision-only probe with 1..=1000 repeats".into());
        }
        if training_worlds.is_some_and(|n| n as usize != b.worlds) {
            return Err("learner and Backlash batch sizes differ".into());
        }
        Ok(())
    }

    pub(crate) fn reset_graph<'d>(&self, driver: &'d CudaDriver) -> Result<Option<CudaGraph<'d>>> {
        if !self.reset_weights {
            return Ok(None);
        }
        let kin = self.kinematics.as_ref().ok_or("missing reset kinematics")?;
        let path = self.inertia.as_ref().ok_or("missing reset inertia")?;
        let motion = Kinematics::new(driver, kin, &self.buffers)?;
        let system = BacklashInertia::new(driver, path, &self.buffers)?;
        let weights = inertia::rest_weights(driver, path, &self.buffers)?;
        let stages = system.stages();
        // SAFETY: The step graph validated all buffer ranges. Here qpos
        // holds qpos0. Only the factor is needed for the 124 RHS columns.
        let graph = unsafe {
            driver.build_graph_sections(&[&motion.stages(), &stages[..1], &[weights.stage(&[])]])?
        };
        Ok(Some(graph))
    }

    /// Only the diagnostic probe accepts a subset of stages. Training requires
    /// the complete chain plus a refresh that omits just the integration tail.
    pub(crate) fn graphs<'d>(
        &self,
        driver: &'d CudaDriver,
        training_worlds: Option<u32>,
    ) -> Result<(CudaGraph<'d>, Option<CudaGraph<'d>>)> {
        self.validate(training_worlds)?;
        let b = &self.buffers;
        let kinematics = self
            .kinematics
            .as_ref()
            .map(|p| Kinematics::new(driver, p, b))
            .transpose()?;
        let forces = self
            .forces
            .as_ref()
            .map(|p| BacklashForces::new(driver, p, b))
            .transpose()?;
        let inertia = self
            .inertia
            .as_ref()
            .map(|p| BacklashInertia::new(driver, p, b))
            .transpose()?;
        let broadphase = self
            .broadphase
            .as_ref()
            .map(|p| Broadphase::new(driver, p, b, self.reuse_contacts))
            .transpose()?;
        let meshes = (self.box_mesh.is_some() || self.heightfield.is_some())
            .then(|| Meshes::new(driver, b))
            .transpose()?;
        let box_mesh = self
            .box_mesh
            .as_ref()
            .zip(meshes.as_ref())
            .map(|(p, h)| BoxMesh::new(driver, p, b, h, &self.workers))
            .transpose()?;
        let heightfield = self
            .heightfield
            .as_ref()
            .zip(meshes.as_ref())
            .map(|(p, h)| HeightField::new(driver, p, b, h, &self.workers))
            .transpose()?;
        let constraint = self
            .constraint
            .as_ref()
            .map(|p| BacklashConstraint::new(driver, p, b))
            .transpose()?;
        let newton = self
            .newton
            .as_ref()
            .map(|p| BacklashNewton::new(driver, p, b))
            .transpose()?;
        let sensors = self
            .sensors
            .as_ref()
            .map(|p| Sensors::new(driver, p, b))
            .transpose()?;
        let integration = self
            .integration
            .as_ref()
            .map(|p| BacklashIntegration::new(driver, &p.step, &p.inertia, b))
            .transpose()?;
        let body = kinematics.as_ref().map(Kinematics::stages);
        let smooth = forces.as_ref().map(BacklashForces::stages);
        let solve = inertia.as_ref().map(BacklashInertia::stages);
        let pairs = broadphase.as_ref().map(Broadphase::stages);
        let box_contacts = box_mesh.as_ref().map(BoxMesh::stages);
        let terrain = heightfield.as_ref().map(HeightField::stages);
        let publish = broadphase.as_ref().and_then(Broadphase::publish);
        let rows = constraint.as_ref().map(BacklashConstraint::stages);
        let constrained = newton.as_ref().map(BacklashNewton::stages);
        let readings = sensors.as_ref().map(Sensors::stages);
        let step = integration.as_ref().map(BacklashIntegration::stages);
        let sections: Vec<_> = [
            body.as_ref().map(|s| &s[..]),
            smooth.as_ref().map(|s| &s[..]),
            solve.as_ref().map(|s| &s[..]),
            pairs.as_ref().map(|s| &s[..]),
            box_contacts.as_ref().map(|s| &s[..]),
            terrain.as_ref().map(|s| &s[..]),
            publish.as_ref().map(|s| &s[..]),
            rows.as_ref().map(|s| &s[..]),
            constrained.as_ref().map(|s| &s[..]),
            readings.as_ref().map(|s| &s[..]),
            step.as_ref().map(|s| &s[..]),
        ]
        .into_iter()
        .flatten()
        .collect();
        if sections.is_empty() {
            return Err("no Backlash stages requested".into());
        }
        if training_worlds.is_some() && sections.len() != 10 + usize::from(self.reuse_contacts) {
            return Err("incomplete Backlash training graph".into());
        }
        // SAFETY: plans validated shapes and local indices. The driver owns
        // the modules and the caller retains all buffers for both graphs.
        unsafe {
            let forward = training_worlds
                .map(|_| driver.build_graph_sections(&sections[..sections.len() - 1]))
                .transpose()?;
            Ok((driver.build_graph_sections(&sections)?, forward))
        }
    }
}

/// # Safety
/// `request` points to a NUL-terminated UTF-8 JSON request with trusted cubin
/// paths and accurate addresses and dimensions of live contiguous CUDA arrays.
/// All must belong to `stream`'s current context and remain valid and unmodified
/// by other operations until return. The stream must be explicit and live.
#[unsafe(no_mangle)]
pub(crate) unsafe extern "C" fn rumoca_backlash_probe(
    request: *const c_char,
    stream: *mut c_void,
) -> i32 {
    let replay = || -> Result<()> {
        if request.is_null() {
            return Err("missing Backlash probe request".into());
        }
        // SAFETY: the foreign caller supplies the string and device resources above.
        unsafe {
            let config: Request = serde_json::from_slice(CStr::from_ptr(request).to_bytes())?;
            CudaDriver::with_external_context(stream, |driver| config.replay(driver, stream))
        }
    };
    match catch_unwind(replay) {
        Ok(Ok(())) => return 0,
        Ok(Err(err)) => eprintln!("Backlash probe failed: {err}"),
        Err(_) => eprintln!("Backlash probe panicked"),
    }
    -1
}
