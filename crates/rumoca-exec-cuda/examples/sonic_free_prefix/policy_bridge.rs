//! Exercise the generated policy buffer handoff inside the archived rigid-body replay.

use super::{Arg, Buffers, DOFS, Kernel, QPOS, Result, Stage, WORD, resident::MOTORS};
use crate::sonic_resident::mapping::{ACTIONS, Mapping, upload_indices};
use rumoca_exec_cuda::{CUdeviceptr, CudaDriver};
use std::{io::Read, path::Path};

const THREADS: u32 = 128;
const UNWRITTEN: f64 = 43781.125;

struct Ports {
    y_stride: usize,
    p_stride: usize,
    effort: usize,
    quaternion: usize,
    linear: usize,
    angular: usize,
    position: usize,
    velocity: usize,
    time: usize,
    height: usize,
}

impl Ports {
    fn parse(values: &[usize]) -> Result<Self> {
        let &[
            y_stride,
            p_stride,
            effort,
            quaternion,
            linear,
            angular,
            position,
            velocity,
            time,
            height,
        ] = values
        else {
            return Err("expected all generated policy bridge ports".into());
        };
        for (start, width, stride) in [
            (effort, ACTIONS, y_stride),
            (quaternion, 4, p_stride),
            (linear, 3, p_stride),
            (angular, 3, p_stride),
            (position, ACTIONS, p_stride),
            (velocity, ACTIONS, p_stride),
            (time, 1, p_stride),
            (height, 1, p_stride),
        ] {
            if start.checked_add(width).is_none_or(|end| end > stride) {
                return Err("policy bridge port is outside the model's storage".into());
            }
        }
        Ok(Self {
            y_stride,
            p_stride,
            effort,
            quaternion,
            linear,
            angular,
            position,
            velocity,
            time,
            height,
        })
    }
}

pub(crate) struct Bridge {
    ports: Ports,
    mapping: Mapping,
    parameters: CUdeviceptr,
    signals: CUdeviceptr,
    position_ids: CUdeviceptr,
    velocity_ids: CUdeviceptr,
    motor_ids: CUdeviceptr,
    expected_parameters: Vec<f64>,
    expected_controls: Vec<u8>,
}

impl Bridge {
    pub(crate) fn prepare(
        driver: &CudaDriver,
        archive: &Path,
        worlds: usize,
        values: &[usize],
    ) -> Result<Self> {
        let ports = Ports::parse(values)?;
        let mapping = Mapping::from_archive(archive)?;
        let expected_parameters = vec![UNWRITTEN; worlds * ports.p_stride];
        let parameters = driver.alloc::<f64>(expected_parameters.len())?;
        driver.copy_h2d(parameters, &expected_parameters)?;
        let signals = driver.alloc::<f64>(worlds * ports.y_stride)?;
        Ok(Self {
            position_ids: upload_indices(driver, &mapping.position)?,
            velocity_ids: upload_indices(driver, &mapping.velocity)?,
            motor_ids: upload_indices(driver, &mapping.motors)?,
            ports,
            mapping,
            parameters,
            signals,
            expected_parameters,
            expected_controls: vec![0; worlds * MOTORS * WORD],
        })
    }

    pub(crate) fn schedule(&self, buffers: &Buffers) -> [Stage; 2] {
        use Arg::{Address, Unsigned};
        let worlds = buffers.worlds as u32;
        let kernel = |symbol, workers: u32, arguments| {
            Stage::Kernel(Kernel {
                independent_rows: None,
                module: "policy_bridge",
                symbol,
                grid: workers.div_ceil(THREADS),
                block: THREADS,
                shared_bytes: 0,
                arguments,
            })
        };
        [
            kernel(
                "sonic_policy_gather_state",
                worlds,
                vec![
                    Address(self.parameters),
                    Address(buffers["qpos"]),
                    Address(buffers["qvel"]),
                    Address(buffers["time"]),
                    Address(self.position_ids),
                    Address(self.velocity_ids),
                    Unsigned(worlds),
                    Unsigned(QPOS as u32),
                    Unsigned(DOFS as u32),
                ],
            ),
            kernel(
                "sonic_policy_scatter_motor",
                worlds * ACTIONS as u32,
                vec![
                    Address(self.signals),
                    Address(buffers["ctrl"]),
                    Address(self.motor_ids),
                    Unsigned(worlds),
                    Unsigned(MOTORS as u32),
                ],
            ),
        ]
    }

    pub(crate) fn stage_controls(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        source: &mut impl Read,
    ) -> Result<()> {
        source.read_exact(&mut self.expected_controls)?;
        let mut unactuated_controls = self.expected_controls.clone();
        let mut efforts = vec![UNWRITTEN; buffers.worlds * self.ports.y_stride];
        for (row, world) in unactuated_controls
            .as_chunks_mut::<{ MOTORS * WORD }>()
            .0
            .iter_mut()
            .zip(efforts.chunks_exact_mut(self.ports.y_stride))
        {
            for (joint, &motor) in self.mapping.motors.iter().enumerate() {
                let bytes = &mut row[motor * WORD..(motor + 1) * WORD];
                world[self.ports.effort + joint] =
                    f64::from(f32::from_le_bytes(bytes[..].try_into()?));
                bytes.copy_from_slice(&f32::NAN.to_le_bytes());
            }
        }
        // The bridge must overwrite every actuated slot before the physics kernels can use it.
        driver.copy_bytes_h2d(buffers["ctrl"], &unactuated_controls)?;
        driver.copy_h2d(self.signals, &efforts)?;
        Ok(())
    }

    pub(crate) fn expect_state(&mut self, driver: &CudaDriver, buffers: &Buffers) -> Result<()> {
        let mut qpos = vec![0.0f32; buffers.worlds * QPOS];
        let mut qvel = vec![0.0f32; buffers.worlds * DOFS];
        let mut time = vec![0.0f32; buffers.worlds];
        driver.copy_d2h(&mut qpos, buffers["qpos"])?;
        driver.copy_d2h(&mut qvel, buffers["qvel"])?;
        driver.copy_d2h(&mut time, buffers["time"])?;
        let ports = &self.ports;
        for (world, p) in self
            .expected_parameters
            .chunks_exact_mut(ports.p_stride)
            .enumerate()
        {
            let q = &qpos[world * QPOS..][..QPOS];
            let v = &qvel[world * DOFS..][..DOFS];
            widen(p, ports.quaternion, &q[3..7]);
            widen(p, ports.linear, &v[..3]);
            widen(p, ports.angular, &v[3..6]);
            for (joint, (&position, &velocity)) in self
                .mapping
                .position
                .iter()
                .zip(&self.mapping.velocity)
                .enumerate()
            {
                p[ports.position + joint] = f64::from(q[position]);
                p[ports.velocity + joint] = f64::from(v[velocity]);
            }
            p[ports.time] = f64::from(time[world]);
            p[ports.height] = f64::from(q[2]);
        }
        Ok(())
    }

    pub(crate) fn check(
        &self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
    ) -> Result<usize> {
        let mut parameters = vec![0.0f64; self.expected_parameters.len()];
        let mut controls = vec![0; self.expected_controls.len()];
        driver.copy_d2h(&mut parameters, self.parameters)?;
        driver.copy_bytes_d2h(&mut controls, buffers["ctrl"])?;
        for (index, (actual, expected)) in
            parameters.iter().zip(&self.expected_parameters).enumerate()
        {
            if actual.to_bits() != expected.to_bits() {
                return Err(format!("policy state gather differed at step {step}, cell {index}: {actual} vs {expected}").into());
            }
        }
        if controls != self.expected_controls {
            return Err(format!("policy motor scatter differed at step {step}").into());
        }
        Ok(parameters.len() + controls.len() / WORD)
    }
}

fn widen(target: &mut [f64], start: usize, source: &[f32]) {
    for (out, &value) in target[start..].iter_mut().zip(source) {
        *out = f64::from(value);
    }
}
