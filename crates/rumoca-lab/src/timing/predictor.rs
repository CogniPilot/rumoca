//! Convert primitive timing records to portable scheduler prices. Graph
//! construction and device calibration have independent lifetimes.
use super::{identification::HardwareFit, probes::Observation as DeviceRow, processor::Sample};
use rumoca_phase_schedule::{
    graph::{Destinations, Device, Graph, Op, Prices},
    hardware::{Curve, Estimate, Hardware, Kernel, Observation, Profile, Reduction, Task},
    layout::Step as Placement,
};
use serde::Serialize;

impl Curve for HardwareFit {
    fn fit(rows: &[(u64, f64)]) -> Self {
        let pairs: Vec<_> = rows
            .iter()
            .flat_map(|&(x, y)| [x as f64, y / 1e6])
            .collect();
        Self::new(&pairs)
    }

    fn estimate_ns(&self, size: u64) -> Option<f64> {
        self.estimate(size as f64).map(|ms| ms * 1e6)
    }
}

fn operation(kind: &str, depth: u32) -> Option<Op> {
    Some(match kind {
        "stream" => Op::Read,
        "stride" => Op::Stride,
        "chase" => Op::Chase,
        "map" | "compute" => Op::Chain { depth },
        "add" => Op::Add,
        "min" => Op::Min,
        "max" => Op::Max,
        "abs" => Op::Abs,
        "select" => Op::Select,
        "compare" => Op::Compare,
        "guarded_integer_equal" => Op::GuardedIntegerEqual,
        "not" => Op::Not,
        "multiply" => Op::Multiply,
        "divide" => Op::Divide,
        "sqrt" => Op::Sqrt,
        "sin" => Op::Sin,
        "exp" => Op::Exp,
        "fma" => Op::Fma,
        "sum" | "reduce" | "atomic" => Op::Sum,
        "matmul" => Op::Matmul { side: 0 },
        _ => return None,
    })
}

fn reduction(kind: &str) -> Reduction {
    match kind {
        "reduce" => Reduction::FixedTree,
        "atomic" => Reduction::Atomic,
        _ => Reduction::Ordered,
    }
}

fn processor(row: &Sample) -> Option<Observation> {
    let op = operation(&row.kind, row.depth.try_into().ok()?)?;
    let count = row.accesses as f64;
    let size = match op {
        Op::Read | Op::Stride | Op::Chase => row.bytes,
        _ => row.accesses,
    };
    Some(Observation {
        task: Task::Compute(Device::Cpu, op, row.precision),
        kernel: Kernel {
            tile: row.tile.try_into().ok()?,
            reduction: reduction(&row.kind),
            ..Default::default()
        },
        size: size as u64,
        ns: row.ns * count,
        p95_ns: (row.windows > 0).then_some(row.p95_ns * count),
    })
}

fn accelerator(row: &DeviceRow) -> Option<Observation> {
    let (task, size) = match row.kind.as_str() {
        "upload" => (Task::Copy(Device::Cpu, Device::Gpu), row.bytes as u64),
        "readback" => (Task::Copy(Device::Gpu, Device::Cpu), row.bytes as u64),
        kind => {
            let op = operation(kind, row.iterations)?;
            let size = if matches!(op, Op::Read | Op::Stride | Op::Chase) {
                row.bytes as u64
            } else if row.side > 0 {
                u64::from(row.side).checked_pow(3)?
            } else {
                u64::from(row.groups) * u64::from(row.points)
            };
            (Task::Compute(Device::Gpu, op, row.precision), size)
        }
    };
    if !row.host_ms.is_finite() || row.host_ms < 0. || row.host_ms > row.ready_ms {
        return None;
    }
    Some(Observation {
        task,
        size,
        kernel: Kernel {
            threads: row.threads,
            tile: row.tile,
            lanes: row.lanes,
            stride: row.stride,
            reduction: reduction(&row.kind),
        },
        ns: row.ready_ms * 1e6,
        p95_ns: Some(row.p95_ms * 1e6),
    })
}

pub fn calibrate(cpu: &[Sample], device: &[DeviceRow]) -> Hardware<HardwareFit> {
    Hardware::fit(
        cpu.iter()
            .filter_map(processor)
            .chain(device.iter().filter_map(accelerator)),
    )
}

#[derive(Debug, Serialize)]
pub struct Report {
    pub median_ns: u64,
    pub slow_scenario_ns: Option<u64>,
    pub transfers_ns: u64,
    pub evaluations: usize,
    pub steps: Vec<Step>,
}

#[derive(Debug, Serialize)]
pub struct Step {
    pub node: usize,
    pub device: String,
    pub operation: String,
    pub ns: u64,
    pub slow_ns: Option<u64>,
    pub threads: u32,
    pub tile: u32,
    pub lanes: u32,
    pub order: String,
}

fn step(node: usize, device: Device, operation: String, estimate: Estimate) -> Step {
    let k = estimate.kernel;
    Step {
        node,
        device: format!("{device:?}"),
        operation,
        ns: estimate.ns,
        slow_ns: estimate.slow_ns,
        threads: k.threads,
        tile: k.tile,
        lanes: k.lanes,
        order: format!("{:?}", k.reduction),
    }
}

fn unsupported(graph: &Graph, model: &impl Prices) -> Option<String> {
    let mut missing = Vec::new();
    for (id, node) in graph.nodes.iter().enumerate() {
        if !node.work.is_empty()
            && !node
                .devices
                .iter()
                .any(|&d| model.run(d, &node.work).is_some())
        {
            missing.push(format!("{id} {:?}", node.work));
            if missing.len() >= 4 {
                break;
            }
        }
    }
    (!missing.is_empty()).then(|| {
        format!(
            "Missing compatible measurements for Solve nodes {}",
            missing.join(", ")
        )
    })
}

pub fn plan(graph: &Graph, model: &Profile<'_, HardwareFit>) -> Result<Report, String> {
    plan_to(graph, model, Destinations::All(Device::Cpu))
}

pub fn plan_to(
    graph: &Graph,
    model: &Profile<'_, HardwareFit>,
    results: Destinations<'_>,
) -> Result<Report, String> {
    if let Some(error) = unsupported(graph, model) {
        return Err(error);
    }
    let deployment = graph
        .deploy(model, results, 100_000)
        .map_err(|e| e.to_string())?;
    let mut steps = Vec::new();
    let mut transfers_ns = 0;
    for entry in deployment.plan.steps {
        match entry {
            Placement::Run { region, .. } if region < graph.nodes.len() => {
                let device = deployment.devices[region];
                for &work in &graph.nodes[region].work {
                    model
                        .implementation(device, work, |item, estimate| {
                            steps.push(step(region, device, format!("{:?}", item.op), estimate));
                        })
                        .ok_or("Missing scheduled operation")?;
                }
            }
            Placement::Convert {
                producer,
                source,
                target,
                duration_ns,
            } => {
                let from = deployment.domains[source as usize];
                let to = deployment.domains[target as usize];
                let size = graph.nodes[producer].bytes;
                let estimate = model
                    .copy(from, to, size)
                    .ok_or("Missing scheduled transfer")?;
                transfers_ns += duration_ns;
                if size > 0 {
                    steps.push(step(
                        producer,
                        to,
                        format!("Copy {size} bytes from {from:?}"),
                        estimate,
                    ));
                }
            }
            Placement::Run { .. } => {}
        }
    }
    let selection = deployment.plan.selection;
    Ok(Report {
        median_ns: selection.duration_ns,
        transfers_ns,
        evaluations: selection.evaluations,
        slow_scenario_ns: steps
            .iter()
            .try_fold(0u64, |acc, row| acc.checked_add(row.slow_ns?)),
        steps,
    })
}

pub fn predict(
    graph: &Graph,
    cpu: &[Sample],
    device: &[DeviceRow],
    deterministic: bool,
) -> Result<Report, String> {
    let model = calibrate(cpu, device);
    let order = if deterministic {
        Reduction::Ordered
    } else {
        Reduction::Atomic
    };
    plan(graph, &model.prices(order))
}

#[derive(Clone, Debug, Serialize)]
pub struct Summary {
    pub total: usize,
    pub covered: usize,
    pub cpu_ns: Option<u64>,
    pub cpu_nodes: usize,
    pub gpu_nodes: usize,
    pub median_ns: Option<u64>,
    pub transfers_ns: Option<u64>,
}

/// Report coverage separately from the price. A subtotal for an incomplete
/// block could otherwise be mistaken for the cost of a solver step.
pub fn summary(graph: &Graph, model: &Hardware<HardwareFit>) -> Summary {
    let prices = model.prices(Reduction::Ordered);
    let mut total = 0;
    let mut covered = 0;
    for node in &graph.nodes {
        if node.work.is_empty() {
            continue;
        }
        total += 1;
        if node
            .devices
            .iter()
            .any(|&d| prices.run(d, &node.work).is_some())
        {
            covered += 1;
        }
    }
    let deployment = (total > 0 && total == covered)
        .then(|| graph.deploy(&prices, Device::Cpu, 100_000).ok())
        .flatten();
    let count = |device| {
        deployment.as_ref().map_or(0, |d| {
            graph
                .nodes
                .iter()
                .zip(&d.devices)
                .filter(|(n, p)| !n.work.is_empty() && **p == device)
                .count()
        })
    };
    let cpu_ns = graph
        .nodes
        .iter()
        .try_fold(0u64, |t, n| {
            if !n.devices.contains(&Device::Cpu) {
                return None;
            }
            t.checked_add(prices.run(Device::Cpu, &n.work)?)
        })
        .filter(|&t| t > 0);
    Summary {
        total,
        covered,
        cpu_ns,
        cpu_nodes: count(Device::Cpu),
        gpu_nodes: count(Device::Gpu),
        median_ns: deployment.as_ref().map(|d| d.plan.selection.duration_ns),
        transfers_ns: deployment.as_ref().map(|d| {
            d.plan
                .steps
                .iter()
                .map(|step| match step {
                    Placement::Convert { duration_ns, .. } => *duration_ns,
                    _ => 0,
                })
                .sum()
        }),
    }
}

#[derive(Debug, Clone, Copy, Serialize)]
pub struct Check {
    pub observed_ns: u64,
    pub relative_error: f64,
    pub warn: bool,
}

pub fn check_prediction(expected_ns: u64, samples_ns: &[u64]) -> Option<Check> {
    let check = rumoca_phase_schedule::hardware::check_prediction(expected_ns, samples_ns)?;
    Some(Check {
        observed_ns: check.observed_ns,
        relative_error: check.relative_error,
        warn: check.warn,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_phase_schedule::graph::{Node, Work};

    #[test]
    fn report_follows_the_chosen_partial_chain_and_its_tails() {
        let hardware = Hardware::fit(
            [
                (Op::Multiply, 2.),
                (Op::Add, 4.),
                (Op::Chain { depth: 2 }, 7.),
            ]
            .map(|(op, ns)| Observation {
                task: Task::Compute(Device::Cpu, op, 64),
                kernel: Kernel::default(),
                size: 4,
                ns,
                p95_ns: Some(ns + 1.),
            }),
        );
        let graph = Graph {
            nodes: vec![Node {
                inputs: vec![],
                bytes: 32,
                devices: vec![Device::Cpu],
                work: vec![Work {
                    op: Op::Chain { depth: 3 },
                    bits: 64,
                    count: 4,
                }],
            }],
            outputs: vec![0],
        };
        let report = plan(&graph, &hardware.prices(Reduction::Ordered)).unwrap();
        assert_eq!(report.median_ns, 13);
        assert_eq!(report.slow_scenario_ns, Some(16));
        assert_eq!(summary(&graph, &hardware).cpu_ns, Some(13));
        let stages: Vec<_> = report
            .steps
            .iter()
            .map(|step| (step.operation.as_str(), step.ns))
            .collect();
        assert_eq!(
            stages,
            [("Multiply", 2), ("Add", 4), ("Chain { depth: 2 }", 7)]
        );
    }
}
