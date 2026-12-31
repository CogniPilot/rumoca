// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Price a caller-admitted grouping of Solve operations using the same serial
//! layout search as the workstation identification experiment. Inputs retain
//! their producer identities. Each new memory domain pays for a value once.
use crate::layout::{self, LayoutError, Plan, Region, Variant};
use std::collections::{BTreeMap, BTreeSet};

/// A distinct placement and memory domain. Extra identifiers refer to
/// devices supplied by the application, including secondary accelerators.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Ord, PartialOrd)]
pub enum Device {
    Cpu,
    Gpu,
    Accelerator(u32),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Ord, PartialOrd)]
pub enum Op {
    Add,
    Min,
    Max,
    Abs,
    Select,
    Compare,
    /// Slower of measured integer-equality and Boolean passthrough paths.
    GuardedIntegerEqual,
    Not,
    Multiply,
    Divide,
    Sqrt,
    Sin,
    Exp,
    Fma,
    Read,
    Stride,
    Chase,
    Matmul {
        side: u32,
    },
    Sum,
    Chain {
        depth: u32,
    },
    Unknown,
}

/// Counts are scalar operations, independent chains, inputs to a sum,
/// or complete matrix products. The bit width is part of the contract.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Ord, PartialOrd)]
pub struct Work {
    pub op: Op,
    pub count: u64,
    pub bits: u32,
}

#[derive(Clone, Debug)]
pub struct Node {
    pub inputs: Vec<usize>,
    pub bytes: u64,
    pub work: Vec<Work>,
    /// Only legal implementations. A source without work is resident
    /// on its first device and has no alternative implementations.
    pub devices: Vec<Device>,
}

#[derive(Clone, Debug)]
pub struct Graph {
    pub nodes: Vec<Node>,
    pub outputs: Vec<usize>,
}

/// A missing cost excludes that variant or conversion. Unknown operations
/// cannot silently become free. All costs refer to the same timing boundary.
pub trait Prices {
    fn run(&self, device: Device, work: &[Work]) -> Option<u64>;
    fn transfer(&self, from: Device, to: Device, bytes: u64) -> Option<u64>;
}

/// Devices that must receive the graph results. Repeating a node in
/// Graph::outputs permits several consumers to request the same value.
#[derive(Clone, Copy)]
pub enum Destinations<'a> {
    All(Device),
    PerOutput(&'a [Device]),
}

impl From<Device> for Destinations<'_> {
    fn from(device: Device) -> Self {
        Self::All(device)
    }
}

impl Destinations<'_> {
    fn resolve(self, count: usize) -> Result<Vec<Device>, LayoutError> {
        match self {
            Self::All(sink) => Ok(vec![sink; count]),
            Self::PerOutput(items) if items.len() == count => Ok(items.to_vec()),
            Self::PerOutput(items) => Err(LayoutError::WrongOutputCount {
                expected: count,
                found: items.len(),
            }),
        }
    }
}

pub struct Deployment {
    pub plan: Plan,
    /// Decode a conversion's layout IDs using this list.
    pub domains: Vec<Device>,
    /// Selected placements in input graph order, excluding the result consumer.
    pub devices: Vec<Device>,
}

fn region(node: &Node, domains: &[Device], prices: &impl Prices) -> Region {
    let implementations = if node.work.is_empty() {
        &node.devices[..node.devices.len().min(1)]
    } else {
        node.devices.as_slice()
    };
    let variants = implementations
        .iter()
        .filter_map(|&device| {
            let output = domains.binary_search(&device).ok()? as u32;
            let duration_ns = if node.work.is_empty() {
                0
            } else {
                prices.run(device, &node.work)?
            };
            let conversions = domains
                .iter()
                .enumerate()
                .filter_map(|(i, &other)| {
                    if device == other {
                        return None;
                    }
                    let cost = prices.transfer(device, other, node.bytes)?;
                    Some((i as u32, cost))
                })
                .collect();
            Some(Variant {
                inputs: vec![output; node.inputs.len()],
                output,
                duration_ns,
                conversions,
            })
        })
        .collect();
    Region {
        inputs: node.inputs.clone(),
        variants,
    }
}

// The sum of minimum execution times is a lower bound because all
// conversions have nonnegative cost. If every first minimum is already in
// the result domain, that assignment attains the bound with no transfers.
// Keep the original variant indices so playback and tie breaking agree.
fn cheapest_local(regions: &[Region], output: u32, budget: usize) -> Option<Vec<usize>> {
    if regions.len() > budget {
        return None;
    }
    regions
        .iter()
        .map(|r| {
            let (index, v) = r
                .variants
                .iter()
                .enumerate()
                .min_by_key(|(_, v)| v.duration_ns)?;
            (v.output == output).then_some(index)
        })
        .collect()
}

impl Graph {
    /// Price a complete plan including placement of its results. The last
    /// zero-duration region consumes the outputs at their required location.
    pub fn deploy<'a>(
        &self,
        prices: &impl Prices,
        sink: impl Into<Destinations<'a>>,
        budget: usize,
    ) -> Result<Deployment, LayoutError> {
        let targets = sink.into().resolve(self.outputs.len())?;
        // The synthetic consumer has no users. Its own output layout only
        // matters to the all-local bound when all destinations agree.
        let representative = targets.first().copied().unwrap_or(Device::Cpu);
        let domains: Vec<_> = self
            .nodes
            .iter()
            .flat_map(|n| n.devices.iter().copied())
            .chain(targets.iter().copied())
            .chain([representative])
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect();
        let mut regions: Vec<_> = self
            .nodes
            .iter()
            .map(|n| region(n, &domains, prices))
            .collect();
        let domain = |device: &Device| domains.binary_search(device).expect("result domain") as u32;
        let output = domain(&representative);
        regions.push(Region {
            inputs: self.outputs.clone(),
            variants: vec![Variant {
                inputs: targets.iter().map(domain).collect(),
                output,
                duration_ns: 0,
                conversions: BTreeMap::new(),
            }],
        });
        let plan = if targets.iter().all(|d| *d == representative)
            && let Some(choices) = cheapest_local(&regions, output, budget)
        {
            let mut plan = layout::plan_for(&regions, &choices)?;
            plan.selection.evaluations = choices.len();
            plan
        } else {
            layout::plan_backwards(&regions, budget)?
        };
        let devices = regions
            .iter()
            .take(self.nodes.len())
            .zip(&plan.selection.choices)
            .map(|(r, &v)| domains[r.variants[v].output as usize])
            .collect();
        Ok(Deployment {
            plan,
            domains,
            devices,
        })
    }
}

/// Rank alternative implementations of one result, including all input and
/// output transfers. The caller admits legal implementations and supplies
/// their actual storage widths. Equal costs retain the wider arithmetic.
pub fn select_precision<'a>(
    candidates: impl IntoIterator<Item = (u32, &'a Graph)>,
    minimum_bits: u32,
    prices: &impl Prices,
    sink: impl Into<Destinations<'a>>,
    budget: usize,
) -> Option<(usize, Deployment)> {
    let sink = sink.into();
    candidates
        .into_iter()
        .enumerate()
        .filter_map(|(index, (bits, graph))| {
            if bits == 0 || bits < minimum_bits {
                return None;
            }
            let deployment = graph.deploy(prices, sink, budget).ok()?;
            Some((index, bits, deployment))
        })
        .min_by_key(|(_, bits, d)| (d.plan.selection.duration_ns, std::cmp::Reverse(*bits)))
        .map(|(index, _, deployment)| (index, deployment))
}

#[cfg(test)]
mod precision_tests {
    use super::*;

    struct Model;
    impl Prices for Model {
        fn run(&self, device: Device, work: &[Work]) -> Option<u64> {
            match (device, work[0].bits) {
                (Device::Cpu, 64) => Some(100),
                (Device::Gpu, 32) => Some(10),
                _ => None,
            }
        }
        fn transfer(&self, _: Device, _: Device, bytes: u64) -> Option<u64> {
            Some(bytes)
        }
    }

    fn candidate(bits: u32, bytes: u64) -> Graph {
        Graph {
            nodes: vec![Node {
                inputs: vec![],
                bytes,
                work: vec![Work {
                    op: Op::Add,
                    count: 1,
                    bits,
                }],
                devices: vec![Device::Cpu, Device::Gpu],
            }],
            outputs: vec![0],
        }
    }

    struct TwoDevices {
        gpu_ns: u64,
    }
    impl Prices for TwoDevices {
        fn run(&self, device: Device, _: &[Work]) -> Option<u64> {
            Some(if device == Device::Cpu {
                2
            } else {
                self.gpu_ns
            })
        }
        fn transfer(&self, _: Device, _: Device, _: u64) -> Option<u64> {
            Some(10)
        }
    }

    #[test]
    fn cheap_local_plan_avoids_combinatorial_live_outputs() {
        let prices = TwoDevices { gpu_ns: 90 };
        let mut graph = candidate(64, 8);
        graph.nodes[0].devices.reverse();
        graph.nodes.resize(74, graph.nodes[0].clone());
        graph.outputs = (0..74).collect();
        let result = graph.deploy(&prices, Device::Cpu, 75).unwrap();
        assert_eq!(result.plan.selection.duration_ns, 148);
        assert_eq!(&result.plan.selection.choices[..74], &[1; 74]);
        assert_eq!(result.devices, vec![Device::Cpu; 74]);
        assert!(matches!(
            graph.deploy(&prices, Device::Cpu, 74),
            Err(LayoutError::BudgetExceeded)
        ));
    }

    #[test]
    fn independent_outputs_can_be_placed_for_different_consumers() {
        let prices = TwoDevices { gpu_ns: 1 };
        let mut graph = candidate(64, 8);
        graph.nodes.resize(74, graph.nodes[0].clone());
        graph.outputs = (0..74).collect();
        let sinks = [Device::Cpu, Device::Gpu].repeat(37);
        let requests = Destinations::PerOutput(&sinks);
        let selected = graph.deploy(&prices, requests, 149).unwrap();
        assert_eq!(selected.devices, sinks);
        assert_eq!(selected.plan.selection.duration_ns, 37 * 3);
        assert_eq!(selected.plan.selection.evaluations, 149);
        let missing = Destinations::PerOutput(&sinks[1..]);
        assert!(matches!(
            graph.deploy(&prices, missing, 149),
            Err(LayoutError::WrongOutputCount {
                expected: 74,
                found: 73
            })
        ));
    }

    #[test]
    fn precision_compares_transfers_to_every_requested_destination_once() {
        let mut cpu = candidate(64, 8);
        let mut gpu = candidate(32, 116);
        cpu.outputs = vec![0, 0, 0];
        gpu.outputs = cpu.outputs.clone();
        let candidates = [(32, &gpu), (64, &cpu)];
        let targets = [Device::Cpu, Device::Gpu, Device::Gpu];
        let results = Destinations::PerOutput(&targets);
        let (index, selection) = select_precision(candidates, 32, &Model, results, 100).unwrap();
        assert_eq!(index, 1);
        assert_eq!(selection.plan.selection.duration_ns, 108);
        assert_eq!(selection.plan.steps.len(), 3);
        let (index, selection) =
            select_precision(candidates, 32, &Model, Device::Gpu, 100).unwrap();
        assert_eq!(index, 0);
        assert_eq!(selection.plan.selection.duration_ns, 10);
    }

    #[test]
    fn precision_is_a_floor_and_result_transfer_can_change_the_winner() {
        let cpu = candidate(64, 8);
        let choose = |min, bytes| {
            select_precision(
                [(32, &candidate(32, bytes)), (64, &cpu)],
                min,
                &Model,
                Device::Cpu,
                1000,
            )
            .map(|x| x.0)
        };
        assert_eq!(choose(32, 4), Some(0));
        assert_eq!(choose(64, 4), Some(1));
        assert_eq!(choose(32, 90), Some(1));
        assert_eq!(choose(32, 200), Some(1));
        assert_eq!(choose(128, 4), None);
        assert!(
            select_precision([(32, &candidate(32, 4))], 64, &Model, Device::Cpu, 1000).is_none()
        );
    }
}
