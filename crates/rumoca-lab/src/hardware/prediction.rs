//! Compare CPU-only, accelerator-only and mixed placement with the same timing boundaries.
use crate::timing::{
    identification::HardwareFit,
    predictor,
    solve::{Export, Metadata},
};
use rumoca_phase_schedule::{
    graph::{Destinations, Device},
    hardware::{Hardware, Reduction, check_prediction},
};
use serde::Serialize;
use std::io::{self, Write};

#[derive(Serialize)]
#[serde(untagged)]
enum Estimate {
    Priced(predictor::Report),
    Unavailable { unavailable: String },
}

impl From<Result<predictor::Report, String>> for Estimate {
    fn from(result: Result<predictor::Report, String>) -> Self {
        match result {
            Ok(report) => Self::Priced(report),
            Err(unavailable) => Self::Unavailable { unavailable },
        }
    }
}

#[derive(Serialize)]
struct Comparison {
    cpu: Estimate,
    gpu: Estimate,
    selected: Estimate,
}

#[derive(Serialize)]
pub(super) struct Prediction {
    source_model: Option<String>,
    #[serde(flatten)]
    metadata: Metadata,
    nodes: Vec<Expression>,
    outputs: Vec<usize>,
    destinations: Vec<String>,
    deterministic: Comparison,
    fixed_tree: Comparison,
    nondeterministic: Comparison,
    #[serde(skip_serializing_if = "Option::is_none")]
    check: Option<Check>,
}

#[derive(Serialize)]
struct Check {
    order: String,
    predicted_ns: u64,
    observed_ns: u64,
    relative_error: f64,
    warn: bool,
}

#[derive(Serialize)]
struct Expression {
    inputs: Vec<usize>,
    bytes: u64,
    work: Vec<Count>,
    #[serde(skip_serializing_if = "Option::is_none")]
    resident_on: Option<String>,
}

#[derive(Serialize)]
struct Count {
    op: String,
    count: u64,
    bits: u32,
}

pub(super) struct Query {
    pub export: Export,
    destinations: Vec<Device>,
}

impl Query {
    // Map original block IDs through the slice once. A value needed by
    // both devices still has one producer and one entry in the work list.
    pub fn new(mut export: Export, cpu: &[usize], gpu: &[usize], inputs: &[usize]) -> Self {
        let graph = &mut export.graph;
        let origins = &export.metadata.origins;
        for (node, origin) in graph.nodes.iter_mut().zip(origins) {
            if inputs.contains(&origin.id) {
                debug_assert!(node.work.is_empty());
                node.devices = vec![Device::Gpu];
            }
        }
        let mut destinations = Vec::new();
        for index in std::mem::take(&mut graph.outputs) {
            let id = origins[index].id;
            if !gpu.contains(&id) || cpu.contains(&id) {
                graph.outputs.push(index);
                destinations.push(Device::Cpu);
            }
            if gpu.contains(&id) {
                graph.outputs.push(index);
                destinations.push(Device::Gpu);
            }
        }
        Self {
            export,
            destinations,
        }
    }
}

pub(super) fn select(
    mut exports: Vec<Query>,
    floor: Option<u32>,
    hardware: &Hardware<HardwareFit>,
) -> Result<Query, String> {
    use rumoca_phase_schedule::graph::select_precision;
    if exports.is_empty() {
        return Err("Missing Solve projection".into());
    }
    let Some(minimum) = floor else {
        return Ok(exports.swap_remove(0));
    };
    let plans = exports
        .iter()
        .map(|q| (q.export.metadata.precision, &q.export.graph));
    let results = Destinations::PerOutput(&exports[0].destinations);
    let prices = hardware.prices(Reduction::Ordered);
    let (index, _) = select_precision(plans, minimum, &prices, results, 100_000)
        .ok_or("No complete timing estimate satisfies the precision floor")?;
    Ok(exports.swap_remove(index))
}

impl Prediction {
    pub fn precision(&self) -> u32 {
        self.metadata.precision
    }

    pub fn new(source_model: Option<String>, query: Query, model: &Hardware<HardwareFit>) -> Self {
        let Query {
            export,
            destinations,
        } = query;
        let results = Destinations::PerOutput(&destinations);
        let graph = export.graph;
        let nodes = graph
            .nodes
            .iter()
            .map(|node| Expression {
                inputs: node.inputs.clone(),
                bytes: node.bytes,
                resident_on: node
                    .work
                    .is_empty()
                    .then(|| format!("{:?}", node.devices[0])),
                work: node
                    .work
                    .iter()
                    .map(|w| Count {
                        op: format!("{:?}", w.op),
                        count: w.count,
                        bits: w.bits,
                    })
                    .collect(),
            })
            .collect();
        let compare = |reduction| {
            let prices = model.prices(reduction);
            let dedicated = |device| {
                let mut target = graph.clone();
                for node in &mut target.nodes {
                    if !node.work.is_empty() {
                        node.devices.retain(|d| *d == device);
                    }
                }
                predictor::plan_to(&target, &prices, results).into()
            };
            Comparison {
                cpu: dedicated(Device::Cpu),
                gpu: dedicated(Device::Gpu),
                selected: predictor::plan_to(&graph, &prices, results).into(),
            }
        };
        Self {
            source_model,
            metadata: export.metadata,
            nodes,
            outputs: graph.outputs.clone(),
            destinations: destinations.iter().map(|d| format!("{d:?}")).collect(),
            deterministic: compare(Reduction::Ordered),
            fixed_tree: compare(Reduction::FixedTree),
            nondeterministic: compare(Reduction::Atomic),
            check: None,
        }
    }

    pub fn check(&mut self, order: &str, samples: &[u64]) -> Result<(), String> {
        let comparison = match order {
            "ordered" => &self.deterministic,
            "fixed-tree" => &self.fixed_tree,
            "atomic" => &self.nondeterministic,
            _ => return Err(format!("Unknown reduction policy '{order}'")),
        };
        let report = match &comparison.selected {
            Estimate::Priced(report) => report,
            Estimate::Unavailable { unavailable } => return Err(unavailable.clone()),
        };
        self.check = Some(compare(order, report.median_ns, samples)?);
        Ok(())
    }

    pub fn write(&self, output: &mut impl Write) -> io::Result<()> {
        let m = &self.metadata;
        writeln!(
            output,
            "\n{} · {} block · {} instances · {}-bit arithmetic",
            self.source_model.as_deref().unwrap_or("Solve IR"),
            m.block,
            m.instances,
            m.source_precision
        )?;
        if m.source_precision != m.precision {
            writeln!(
                output,
                "Hypothetical {}-bit cost. Source arithmetic is unchanged.",
                m.precision
            )?;
        }
        writeln!(
            output,
            "Selected {} of {} nodes · outputs {:?}",
            self.nodes.len(),
            m.source_nodes,
            self.outputs
                .iter()
                .map(|&i| m.origins[i].id)
                .collect::<Vec<_>>()
        )?;
        writeln!(output, "Result devices {:?}", self.destinations)?;
        for (origin, node) in m.origins.iter().zip(&self.nodes) {
            let inputs = node
                .inputs
                .iter()
                .map(|&i| m.origins[i].id)
                .collect::<Vec<_>>();
            writeln!(
                output,
                "  {:>5}  {:<18} {:>10} B   inputs {:?}{}",
                origin.id,
                origin.name,
                node.bytes,
                inputs,
                node.resident_on
                    .as_ref()
                    .map_or_else(String::new, |d| format!("   resident on {d}"))
            )?;
        }
        writeln!(
            output,
            "\nPredicted nanoseconds per batch including transfers to result devices"
        )?;
        writeln!(
            output,
            "{:<17} {:<10} {:>12} {:>12} {:>12}",
            "Reduction", "Placement", "Median", "Transfers", "Slow case"
        )?;
        for (kind, comparison) in [
            ("Ordered", &self.deterministic),
            ("Fixed tree", &self.fixed_tree),
            ("Atomic allowed", &self.nondeterministic),
        ] {
            comparison.write(kind, output)?;
        }
        if let Some(check) = &self.check {
            writeln!(
                output,
                "Selected {} · observed {} ns · predicted {} ns · {:.1}% error",
                check.order,
                check.observed_ns,
                check.predicted_ns,
                100. * check.relative_error
            )?;
        }
        Ok(())
    }
}

impl Comparison {
    fn write(&self, order: &str, output: &mut impl Write) -> io::Result<()> {
        for (device, estimate) in [
            ("CPU", &self.cpu),
            ("GPU", &self.gpu),
            ("Selected", &self.selected),
        ] {
            match estimate {
                Estimate::Priced(r) => {
                    let slow = r
                        .slow_scenario_ns
                        .map(|n| n.to_string())
                        .unwrap_or_else(|| "—".into());
                    writeln!(
                        output,
                        "{order:<17} {device:<10} {:>12} {:>12} {slow:>12}",
                        r.median_ns, r.transfers_ns
                    )?;
                }
                Estimate::Unavailable { unavailable } => {
                    writeln!(output, "{order:<17} {device:<10} {unavailable}")?
                }
            }
        }
        Ok(())
    }
}

fn compare(order: &str, predicted_ns: u64, samples: &[u64]) -> Result<Check, String> {
    let deviation=check_prediction(predicted_ns,samples)
        .ok_or("A comparison requires a nonzero prediction and at least five positive durations in nanoseconds.")?;
    if deviation.warn {
        eprintln!(
            "warning: {order} placement predicted {predicted_ns} ns, observed {} ns ({:+.1}% error). Check the block, batch size, precision and transfer boundary before refreshing the profile.",
            deviation.observed_ns,
            deviation.relative_error * 100.
        );
    }
    Ok(Check {
        order: order.to_owned(),
        predicted_ns,
        observed_ns: deviation.observed_ns,
        relative_error: deviation.relative_error,
        warn: deviation.warn,
    })
}

/// The solver measured the actual CPU routine. A hypothetical accelerator
/// placement is outside that observation's scope.
pub(super) fn direct(
    export: Export,
    hardware: &Hardware<HardwareFit>,
    fit_ms: f64,
    samples: &[u64],
    runtime: Option<super::runtime::Estimate>,
) {
    let mut graph = export.graph;
    for node in &mut graph.nodes {
        node.devices.retain(|&d| d == Device::Cpu);
    }
    let start = std::time::Instant::now();
    let estimate = predictor::plan(&graph, &hardware.prices(Reduction::Ordered));
    let plan_ms = start.elapsed().as_secs_f64() * 1000.;
    let primitive_ns = estimate.as_ref().ok().map(|r| r.median_ns);
    let checked = match &runtime {
        Some(row) => compare(row.scope, row.median_ns, samples),
        None => estimate.and_then(|r| compare("CPU ordered", r.median_ns, samples)),
    };
    let mut report = match checked {
        Ok(checked) => serde_json::json!(checked),
        Err(reason) => serde_json::json!({"unavailable":reason}),
    };
    if let Some(rhs) = runtime {
        report["cpu_rhs"] = serde_json::json!(rhs);
        report["primitive_ns"] = serde_json::json!(primitive_ns);
    }
    report["block"] = serde_json::json!(export.metadata.block);
    report["samples"] = serde_json::json!(samples.len());
    report["fit_ms"] = serde_json::json!(fit_ms);
    report["plan_ms"] = serde_json::json!(plan_ms);
    eprintln!("hardware-check {report}");
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sliced_ids_preserve_a_resident_input_and_two_consumers() {
        use crate::timing::solve::Origin;
        use rumoca_phase_schedule::graph::{Graph, Node, Op, Work};
        let origins = [19, 42].map(|id| Origin {
            id,
            owner: 0,
            program: None,
            operation: None,
            name: format!("{id}"),
        });
        let metadata = Metadata {
            block: "derivative".into(),
            available_blocks: vec!["derivative"],
            output_index: None,
            source_precision: 64,
            precision: 64,
            instances: 1,
            source_nodes: 53,
            origins: origins.into(),
        };
        let graph = Graph {
            nodes: vec![
                Node {
                    inputs: vec![],
                    bytes: 8,
                    work: vec![],
                    devices: vec![Device::Cpu],
                },
                Node {
                    inputs: vec![0],
                    bytes: 8,
                    work: vec![Work {
                        op: Op::Abs,
                        count: 1,
                        bits: 64,
                    }],
                    devices: vec![Device::Cpu, Device::Gpu],
                },
            ],
            outputs: vec![1],
        };
        let q = Query::new(Export { graph, metadata }, &[42], &[42], &[19]);
        assert_eq!(q.export.graph.nodes[0].devices, [Device::Gpu]);
        assert_eq!(q.export.graph.nodes[1].devices, [Device::Cpu, Device::Gpu]);
        assert_eq!(q.export.graph.outputs, [1, 1]);
        assert_eq!(q.destinations, [Device::Cpu, Device::Gpu]);
    }

    #[test]
    fn compares_the_same_batch_and_serializes_large_mismatches() {
        let one_pause = compare("ordered", 500, &[498, 500, 510, 519, 2_000]).unwrap();
        assert!(!one_pause.warn);
        let sustained = compare("ordered", 500, &[890, 892, 900, 905, 919]).unwrap();
        let output = serde_json::to_value(sustained).unwrap();
        assert_eq!(output["warn"], true);
        assert_eq!(output["predicted_ns"], 500);
        assert_eq!(output["observed_ns"], 900);
        assert!(compare("atomic", 500, &[1, 2, 3]).is_err());
    }
}
