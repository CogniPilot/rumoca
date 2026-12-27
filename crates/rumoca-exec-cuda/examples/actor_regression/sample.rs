// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Read the upstream binary witness and bound all device addressing.

use super::{
    Ptr, Result,
    network::Network,
    storage::{Batch, Inputs, Schedule, Storage},
};
use rumoca_exec_cuda::{CudaDriver, CudaGraph, CudaGraphStage};
use std::{fs, path::Path};

pub(super) fn floats(dir: &Path, file: &str, count: Option<usize>) -> Result<Vec<f32>> {
    let bytes = fs::read(dir.join(format!("{file}.f32")))?;
    let (chunks, tail) = bytes.as_chunks::<4>();
    if !tail.is_empty() || chunks.is_empty() || count.is_some_and(|n| chunks.len() != n) {
        return Err(format!("invalid {file} size").into());
    }
    let values: Vec<_> = chunks.iter().copied().map(f32::from_le_bytes).collect();
    if values.iter().any(|x| !x.is_finite()) {
        return Err(format!("nonfinite {file}").into());
    }
    Ok(values)
}

fn widths(dir: &Path, name: &str) -> Result<Vec<u32>> {
    let bytes = fs::read(dir.join(name))?;
    let (chunks, tail) = bytes.as_chunks::<4>();
    if !tail.is_empty() {
        return Err("invalid network width file".into());
    }
    Ok(chunks.iter().copied().map(u32::from_le_bytes).collect())
}

fn map(path: &Path, width: u32) -> Result<Vec<u8>> {
    let bytes = fs::read(path)?;
    let (chunks, tail) = bytes.as_chunks::<4>();
    let perm: Vec<_> = chunks.iter().copied().map(i32::from_le_bytes).collect();
    if !tail.is_empty() || perm.len() != width as usize {
        return Err("wrong reflection width".into());
    }
    for (i, &target) in perm.iter().enumerate() {
        let j = target.unsigned_abs();
        if j == 0 || j > width || perm[j as usize - 1] != (i as i32 + 1) * target.signum() {
            return Err("expected signed involution for mirror input".into());
        }
    }
    Ok(bytes)
}

pub(super) struct Features {
    pub(super) values: Vec<u8>,
    pub(super) mapping: Vec<u8>,
}

impl Features {
    fn read(dir: &Path, name: &str, permutation: &str, rows: u32, width: u32) -> Result<Self> {
        let values = fs::read(dir.join(name))?;
        if values.len() != rows as usize * width as usize * 2 {
            return Err(format!("wrong {name} shape").into());
        }
        let mapping = map(&dir.join(permutation), width)?;
        Ok(Self { values, mapping })
    }
}

pub(super) struct Sample {
    pub(super) network: Network,
    pub(super) rates: Vec<f32>,
    pub(super) batch: u32,
    pub(super) observed: u32,
    pub(super) history: Features,
    pub(super) goals: Features,
    pub(super) inputs: Vec<u8>,
    pub(super) mirror: Vec<u8>,
    pub(super) target: Vec<f32>,
    pub(super) scale: Vec<f32>,
    pub(super) weight: Vec<f32>,
    pub(super) paired: Vec<f32>,
    pub(super) initial: Vec<f32>,
}

impl Sample {
    pub(super) fn load(targets: &Path, dir: &Path) -> Result<Self> {
        let net = Network::new(&widths(dir, "enc.u32")?, &widths(dir, "dec.u32")?)?;
        let rates = floats(dir, "rates", None)?;
        let weight = floats(targets, "weights", None)?;
        let observed = u32::try_from(weight.len())?;
        let paired = floats(dir, "symmetry", Some(weight.len()))?;
        if weight.iter().chain(&paired).any(|&v| v != 0. && v != 1.)
            || rates.iter().any(|&v| v < 0.)
        {
            return Err("invalid learning rate or regression mask".into());
        }
        let inputs = fs::read(dir.join("ids.i32"))?;
        let (ids, tail) = inputs.as_chunks::<4>();
        if !tail.is_empty()
            || !ids.len().is_multiple_of(rates.len())
            || ids.iter().any(|&b| u32::from_le_bytes(b) >= observed)
        {
            return Err("invalid sampled training rows".into());
        }
        let batch = u32::try_from(ids.len() / rates.len())?;
        net.check(batch, observed)?;
        let scale = floats(targets, "scale", Some(net.actions as usize))?;
        if scale.iter().any(|&v| v <= 0.) {
            return Err("nonpositive action scale".into());
        }
        Ok(Self {
            initial: floats(dir, "before", Some(net.parameters as usize))?,
            history: Features::read(dir, "hist.bf16", "history_map.i32", observed, net.history)?,
            goals: Features::read(dir, "goal.bf16", "goal_map.i32", observed, net.goals)?,
            mirror: map(&dir.join("action_map.i32"), net.actions)?,
            target: floats(targets, "target", Some(weight.len() * net.actions as usize))?,
            network: net,
            weight,
            paired,
            scale,
            inputs,
            observed,
            rates,
            batch,
        })
    }
}

impl Batch {
    fn new(driver: &CudaDriver, sample: &Sample) -> Result<Self> {
        let bytes = |values: &[u8]| -> Result<Ptr> {
            let p = driver.alloc_bytes(values.len())?;
            driver.copy_bytes_h2d(p, values)?;
            Ok(p)
        };
        Ok(Self {
            history: Inputs {
                pool: bytes(&sample.history.values)?,
                map: bytes(&sample.history.mapping)?,
            },
            goals: Inputs {
                pool: bytes(&sample.goals.values)?,
                map: bytes(&sample.goals.mapping)?,
            },
            ids: bytes(&sample.inputs)?,
            rates: upload(driver, &sample.rates)?,
            completed: bytes(&0u32.to_ne_bytes())?,
            weight: upload(driver, &sample.weight)?,
            paired: upload(driver, &sample.paired)?,
            target: upload(driver, &sample.target)?,
            scale: upload(driver, &sample.scale)?,
            mirror: bytes(&sample.mirror)?,
        })
    }
}

fn upload(driver: &CudaDriver, values: &[f32]) -> Result<Ptr> {
    let ptr = driver.alloc::<f32>(values.len())?;
    driver.copy_h2d(ptr, values)?;
    Ok(ptr)
}

impl Sample {
    pub(super) fn prepare(
        &self,
        driver: &CudaDriver,
        full_adjoint: bool,
        recompute: bool,
    ) -> Result<Storage> {
        Storage::allocate(
            driver,
            &self.network,
            Batch::new(driver, self)?,
            Schedule {
                batch: self.batch,
                steps: self.rates.len().try_into()?,
                full_adjoint,
                recompute,
            },
        )
    }

    pub(super) fn reset<'d>(
        &self,
        driver: &'d CudaDriver,
        store: &Storage,
    ) -> Result<CudaGraph<'d>> {
        let size = self.network.parameters as usize * 4;
        let zero = |destination, bytes| CudaGraphStage::Fill {
            destination,
            byte: 0,
            bytes,
            predecessors: &[],
        };
        let stages = [
            CudaGraphStage::Copy {
                source: upload(driver, &self.initial)?,
                destination: store.params,
                bytes: size,
                predecessors: &[],
            },
            zero(store.first, size),
            zero(store.second, size),
            zero(store.state, 24),
        ];
        // SAFETY: all buffers are live allocations in this context, the four
        // writes are disjoint and the read-only initial vector cannot alias.
        Ok(unsafe { driver.build_graph(&stages)? })
    }
}
