// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate decision inputs before integration and outcomes after four physics ticks.

use super::{CUdeviceptr, CudaGraph, CudaGraphStage, Result, Source, enqueue};
use crate::{learner::decisions, world_count};

const DOUBLE: usize = size_of::<f64>();

struct Port {
    name: &'static str,
    input: CUdeviceptr,
    stride: usize,
    width: usize,
    output: CUdeviceptr,
}

impl Port {
    fn check_atomic(&self, source: &Source<'_>) -> Result<()> {
        let mut values = vec![0.0_f64; decisions() * world_count() * self.width];
        source.device.copy_d2h(&mut values, self.output)?;
        for (sample, row) in values.chunks_exact(self.width).enumerate() {
            // VelocityTask starts each observation with the bias and fixed command.
            // Its velocity score is at most one before subtracting penalties.
            let valid = match self.name {
                "policy_observation" => row.starts_with(&[1., 0.25, 0., 0.]),
                "policy_reward" => row[0] <= 1.,
                "policy_terminal" => row[0] == 0.,
                _ => true,
            };
            if !valid || row.iter().any(|x| !x.is_finite()) {
                return Err(format!(
                    "invalid atomic {} at decision {}, world {}",
                    self.name,
                    sample / world_count(),
                    sample % world_count()
                )
                .into());
            }
        }
        Ok(())
    }

    fn stages<'a>(
        &self,
        decision: usize,
        parents: &'a [usize],
    ) -> impl Iterator<Item = CudaGraphStage<'a>> {
        parents.iter().enumerate().map(move |(world, parent)| {
            let from = world * self.stride * DOUBLE;
            let to = (decision * world_count() + world) * self.width * DOUBLE;
            CudaGraphStage::Copy {
                source: self.input + from as u64,
                destination: self.output + to as u64,
                bytes: self.width * DOUBLE,
                predecessors: std::slice::from_ref(parent),
            }
        })
    }

    fn check(&self, source: &Source<'_>) -> Result<usize> {
        let expected =
            source.words::<DOUBLE>(self.name, decisions() * world_count() * self.width)?;
        let mut actual = vec![[0; DOUBLE]; expected.len()];
        source
            .device
            .copy_bytes_d2h(actual.as_flattened_mut(), self.output)?;
        for (i, (&got, &want)) in actual.iter().zip(&expected).enumerate() {
            if got != want || !f64::from_le_bytes(got).is_finite() {
                return Err(format!(
                    "{} decision {}, world {}, column {}: got {:?}, expected {:?}",
                    self.name,
                    i / self.width / world_count(),
                    (i / self.width) % world_count(),
                    i % self.width,
                    f64::from_le_bytes(got),
                    f64::from_le_bytes(want)
                )
                .into());
            }
            if self.name == "policy_terminal" && f64::from_le_bytes(got) != 0.0 {
                return Err("fixed horizon comparison requires a rollout without resets".into());
            }
        }
        Ok(actual.len())
    }
}

/// Warmup and PPO use the same launches with the ordered snapshot copies attached.
pub(crate) struct Graph<'d> {
    plain: CudaGraph<'d>,
    recorded: Option<CudaGraph<'d>>,
}

impl<'d> Graph<'d> {
    pub(crate) fn plain(source: &Source<'d>, nodes: &[CudaGraphStage<'_>]) -> Result<Self> {
        // The controller's modules and allocations live through the entire rollout.
        let plain = unsafe { source.device.build_graph(nodes)? };
        Ok(Self {
            plain,
            recorded: None,
        })
    }

    fn with_history(
        source: &Source<'d>,
        kernels: Vec<CudaGraphStage<'_>>,
        decision: usize,
        ports: &[Port],
    ) -> Result<Self> {
        let mut graph = Self::plain(source, &kernels)?;
        // Warp captures wp.copy in port order, then lane order, on the kernel stream.
        let first = kernels
            .len()
            .checked_sub(1)
            .ok_or("policy history requires a producer")?;
        let parents: Vec<_> = (first..first + ports.len() * world_count()).collect();
        let copies = ports
            .iter()
            .zip(parents.chunks_exact(world_count()))
            .flat_map(|(port, parents)| port.stages(decision, parents));
        let nodes: Vec<_> = kernels.into_iter().chain(copies).collect();
        // The first copy follows the last kernel. Every later copy follows the previous one.
        graph.recorded = Some(unsafe { source.device.build_graph(&nodes)? });
        Ok(graph)
    }

    pub(crate) fn enqueue(&self, record: bool) -> Result<()> {
        let graph = self
            .recorded
            .as_ref()
            .filter(|_| record)
            .unwrap_or(&self.plain);
        enqueue([graph])
    }
}

pub(crate) struct History {
    ports: Vec<Port>,
}

impl History {
    pub(crate) fn new(source: &Source<'_>, inputs: [(CUdeviceptr, usize); 4]) -> Result<Self> {
        let mut ports = Vec::new();
        for ((name, width), (input, stride)) in [
            ("policy_observation", 32),
            ("policy_action", 29),
            ("policy_reward", 1),
            ("policy_terminal", 1),
        ]
        .into_iter()
        .zip(inputs)
        {
            ports.push(Port {
                name,
                input,
                stride,
                width,
                output: source
                    .device
                    .alloc_bytes(decisions() * world_count() * width * DOUBLE)?,
            });
        }
        Ok(Self { ports })
    }

    pub(crate) fn drive<'d>(
        &self,
        source: &Source<'d>,
        decision: usize,
        kernels: Vec<CudaGraphStage<'_>>,
    ) -> Result<Graph<'d>> {
        Graph::with_history(source, kernels, decision, &self.ports[..2])
    }

    pub(super) fn training_inputs(&self) -> (CUdeviceptr, CUdeviceptr) {
        (self.ports[0].output, self.ports[2].output)
    }

    pub(crate) fn transition<'d>(
        &self,
        source: &Source<'d>,
        decision: usize,
        kernels: Vec<CudaGraphStage<'_>>,
    ) -> Result<Graph<'d>> {
        Graph::with_history(source, kernels, decision, &self.ports[2..])
    }

    pub(crate) fn check_atomic(&self, source: &Source<'_>) -> Result<()> {
        self.ports
            .iter()
            .try_for_each(|port| port.check_atomic(source))
    }

    pub(super) fn check(&self, source: &Source<'_>) -> Result<()> {
        let mut words = 0;
        for port in &self.ports {
            words += port.check(source)?;
        }
        println!(
            "Native Modelica controller: {words} bitwise values over {} decisions in {} worlds",
            decisions(),
            world_count()
        );
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn final_decision_packs_every_world_from_strided_inputs() {
        let port = Port {
            name: "policy_observation",
            input: 1000,
            stride: 80,
            width: 32,
            output: 2000,
        };
        let parents: Vec<_> = (4..4 + world_count()).collect();
        let mut copies = port.stages(decisions() - 1, &parents);
        for world in 0..world_count() {
            let Some(CudaGraphStage::Copy {
                source,
                destination,
                bytes,
                predecessors,
            }) = copies.next()
            else {
                panic!("missing policy copy for world {world}");
            };
            assert_eq!(source, port.input + (world * port.stride * DOUBLE) as u64);
            let sample = (decisions() - 1) * world_count() + world;
            assert_eq!(
                destination,
                port.output + (sample * port.width * DOUBLE) as u64
            );
            assert_eq!(bytes, port.width * DOUBLE);
            assert_eq!(predecessors, &[4 + world]);
        }
        assert!(copies.next().is_none());
    }
}
