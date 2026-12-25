// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the generated full-batch PPO update to the actor's live weights.

use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraph, CudaGraphStage,
    CudaKernelArgument as Arg, CudaKernelStage,
};
use std::{error::Error, fs, path::Path};
type Result<T> = std::result::Result<T, Box<dyn Error>>;

#[path = "ppo_check.rs"]
mod ppo_check;

const COUNT: usize = 24;
const STEPS: usize = 24;

struct Source<'d> {
    root: &'d Path,
    device: &'d CudaDriver,
}

impl Source<'_> {
    fn words<const WIDTH: usize>(&self, name: &str, cells: usize) -> Result<Vec<[u8; WIDTH]>> {
        let bytes = fs::read(self.root.join(format!("{name}.bin")))?;
        let (words, rest) = bytes.as_chunks();
        if !rest.is_empty() || words.len() != cells {
            return Err(format!("wrong word count for {name}").into());
        }
        Ok(words.to_vec())
    }

    fn upload<const WIDTH: usize>(
        &self,
        cells: &[[u8; WIDTH]],
        tail: usize,
    ) -> Result<CUdeviceptr> {
        let mut bytes = Vec::with_capacity((cells.len() + tail) * WIDTH);
        bytes.extend_from_slice(cells.as_flattened());
        bytes.resize((cells.len() + tail) * WIDTH, 0);
        let address = self.device.alloc_bytes(bytes.len())?;
        self.device.copy_bytes_h2d(address, &bytes)?;
        Ok(address)
    }
}

pub(crate) fn copy(
    source: CUdeviceptr,
    destination: CUdeviceptr,
    bytes: usize,
) -> CudaGraphStage<'static> {
    CudaGraphStage::Copy {
        source,
        destination,
        bytes,
        predecessors: &[],
    }
}

pub(crate) fn clear(destination: CUdeviceptr, bytes: usize) -> CudaGraphStage<'static> {
    CudaGraphStage::Fill {
        destination,
        byte: 0,
        bytes,
        predecessors: &[],
    }
}

pub(crate) fn enqueue<const N: usize>(graphs: [&CudaGraph<'_>; N]) -> Result<()> {
    for graph in graphs {
        unsafe { graph.enqueue(CUstream::null()) }?;
    }
    Ok(())
}

const FEATURES: usize = 32;
const ACTIONS: usize = 29;
const TRANSITIONS: usize = STEPS / 4 * COUNT;
const PARAMETERS: usize = (ACTIONS + 1) * FEATURES;
const BYTES: usize = size_of::<f64>() * PARAMETERS;
const SIGMA: f64 = 0.05;

struct Buffers {
    observations: CUdeviceptr,
    rewards: CUdeviceptr,
    noise: CUdeviceptr,
    old: CUdeviceptr,
    weights: CUdeviceptr,
    first: CUdeviceptr,
    second: CUdeviceptr,
    prediction: CUdeviceptr,
    advantage: CUdeviceptr,
    slopes: CUdeviceptr,
    gradient: CUdeviceptr,
    divisor: CUdeviceptr,
}

impl Buffers {
    fn new(
        source: &Source<'_>,
        weights: CUdeviceptr,
        (observations, rewards): (CUdeviceptr, CUdeviceptr),
    ) -> Result<Self> {
        let alloc = |n| source.device.alloc::<f64>(n);
        let old = source.words::<8>("policy_weights", ACTIONS * FEATURES)?;
        let mut noise = source.words::<8>("policy_noise", TRANSITIONS * ACTIONS)?;
        for value in &mut noise {
            *value = (f64::from_le_bytes(*value) / SIGMA).to_le_bytes();
        }
        Ok(Self {
            observations,
            rewards,
            weights,
            noise: source.upload(&noise, 0)?,
            old: source.upload(&old, FEATURES)?,
            first: alloc(PARAMETERS)?,
            second: alloc(PARAMETERS)?,
            prediction: alloc(TRANSITIONS * (ACTIONS + 2))?,
            advantage: alloc(TRANSITIONS * 2)?,
            slopes: alloc(TRANSITIONS * (ACTIONS + 1))?,
            gradient: alloc(PARAMETERS)?,
            divisor: alloc(1)?,
        })
    }

    fn epoch(&self, step: u32) -> [(&'static str, usize, Vec<Arg>); 6] {
        use Arg::{Address as Ptr, Unsigned};
        [
            (
                "predict",
                TRANSITIONS * (ACTIONS + 1),
                vec![
                    Ptr(self.weights),
                    Ptr(self.old),
                    Ptr(self.observations),
                    Ptr(self.prediction),
                ],
            ),
            (
                "advantage",
                COUNT,
                vec![Ptr(self.prediction), Ptr(self.rewards), Ptr(self.advantage)],
            ),
            (
                "slopes",
                TRANSITIONS,
                vec![
                    Ptr(self.prediction),
                    Ptr(self.advantage),
                    Ptr(self.noise),
                    Ptr(self.slopes),
                ],
            ),
            (
                "gradient",
                PARAMETERS,
                vec![Ptr(self.slopes), Ptr(self.observations), Ptr(self.gradient)],
            ),
            ("divisor", 1, vec![Ptr(self.gradient), Ptr(self.divisor)]),
            (
                "adam",
                PARAMETERS,
                vec![
                    Ptr(self.weights),
                    Ptr(self.first),
                    Ptr(self.second),
                    Ptr(self.gradient),
                    Ptr(self.divisor),
                    Unsigned(step),
                ],
            ),
        ]
    }

    fn update<'d>(
        &self,
        source: &Source<'d>,
        module: CUmodule,
        epochs: u32,
    ) -> Result<CudaGraph<'d>> {
        // WarpUpdate captures all epochs on one stream. Each predict after
        // epoch one reads the weights written by the preceding Adam node.
        let stages: Vec<_> = (1..=epochs).flat_map(|step| self.epoch(step)).collect();
        let parents: Vec<_> = (0..stages.len()).collect();
        let mut nodes = Vec::with_capacity(stages.len());
        for (i, (name, cells, arguments)) in stages.iter().enumerate() {
            let threads = if *cells == 1 { 1 } else { 128 };
            nodes.push(CudaKernelStage {
                function: source
                    .device
                    .get_function(module, &format!("hosted_policy_{name}"))?,
                grid: [(*cells as u32).div_ceil(threads), 1, 1],
                block: [threads, 1, 1],
                shared_bytes: 0,
                arguments,
                predecessors: &parents[i.saturating_sub(1)..i],
            });
        }
        // Each stage reads results from its immediate predecessor. All storage is
        // device-owned for the lifetime of the controller and the replay graphs.
        Ok(unsafe { source.device.build_kernel_graph(&nodes) }?)
    }
}

pub(super) struct Learner<'d> {
    source: Source<'d>,
    buffers: Buffers,
    reset: CudaGraph<'d>,
    update: CudaGraph<'d>,
    epochs: usize,
}

impl<'d> Learner<'d> {
    pub(super) fn new(
        device: &'d CudaDriver,
        root: &'d Path,
        weights: CUdeviceptr,
        inputs: (CUdeviceptr, CUdeviceptr),
    ) -> Result<Self> {
        let source = Source { device, root };
        let count = u32::try_from(i64::from_le_bytes(source.words("ppo_epochs", 1)?[0]))?;
        if count == 0 {
            return Err("expected at least one PPO epoch".into());
        }
        let module = source
            .device
            .load_cubin(&source.root.join("policy_update.cubin"))?;
        let buffers = Buffers::new(&source, weights, inputs)?;
        let reset = unsafe {
            source.device.build_graph(&[
                copy(buffers.old, weights, BYTES),
                clear(buffers.first, BYTES),
                clear(buffers.second, BYTES),
            ])
        }?;
        let update = buffers.update(&source, module, count)?;
        Ok(Self {
            source,
            buffers,
            reset,
            update,
            epochs: count as usize,
        })
    }

    pub(super) fn reset(&self) -> Result<()> {
        enqueue([&self.reset])
    }

    pub(super) fn train(&self) -> Result<()> {
        enqueue([&self.update])
    }

    pub(super) fn check(&self, verify: bool) -> Result<()> {
        let b = &self.buffers;
        let source = &self.source;
        let read = |address, n| -> Result<Vec<f64>> {
            let mut values = vec![0.; n];
            source.device.copy_d2h(&mut values, address)?;
            Ok(values)
        };
        let weights = read(b.weights, PARAMETERS)?;
        let first = read(b.first, PARAMETERS)?;
        let second = read(b.second, PARAMETERS)?;
        for (name, actual) in [
            ("ppo_weights", &weights),
            ("ppo_first", &first),
            ("ppo_second", &second),
        ] {
            let expected = source.words::<8>(name, PARAMETERS)?;
            if let Some(i) = actual
                .iter()
                .zip(&expected)
                .position(|(&value, &reference)| {
                    !value.is_finite() || value.to_le_bytes() != reference
                })
            {
                return Err(format!(
                    "{name}[{i}] got {:?}, expected {:?}",
                    actual[i],
                    f64::from_le_bytes(expected[i])
                )
                .into());
            }
        }
        if verify {
            let behavior = read(b.old, PARAMETERS)?;
            let critic = ACTIONS * FEATURES;
            if behavior[..critic] == weights[..critic] || behavior[critic..] == weights[critic..] {
                return Err("PPO must change both actor and critic".into());
            }
            let input = ppo_check::Rollout {
                observations: &read(b.observations, TRANSITIONS * FEATURES)?,
                rewards: &read(b.rewards, TRANSITIONS)?,
                noise: &read(b.noise, TRANSITIONS * ACTIONS)?,
                behavior: &behavior,
            };
            let output = ppo_check::Update {
                weights: &weights,
                first: &first,
                second: &second,
            };
            ppo_check::verify(input, output, 1, self.epochs)?;
            println!(
                "Hosted PPO: {} epochs, {} bitwise actor, critic and Adam words",
                self.epochs,
                3 * PARAMETERS
            );
        }
        Ok(())
    }
}
