//! Scope-limited runtime observations. Arithmetic prices estimate a deployment,
//! while these rows include dispatch through the native simulation engine.
use crate::timing::{identification::HardwareFit, solve::Export};
use rumoca_phase_schedule::graph::Op;
use serde::{Deserialize, Serialize};

const SCOPE: &str = "rk-like/derivative/affine/f64";

#[derive(Serialize, Deserialize)]
pub(super) struct Probe {
    pub scope: String,
    pub width: u64,
    pub samples_ns: Vec<u64>,
}

#[derive(Serialize)]
pub(super) struct Estimate {
    pub scope: &'static str,
    pub width: u64,
    pub median_ns: u64,
    pub method: String,
    pub validation_error_percent: Option<f64>,
}

// Limit reuse to the measured two-operation affine derivative family: one
// state vector, scalar coefficients, one output and no unpriced work.
fn affine_width(export: &Export) -> Option<u64> {
    let m = &export.metadata;
    if m.block != "derivative"
        || m.instances != 1
        || m.precision != 64
        || m.source_precision != 64
        || m.output_index.is_some()
        || export.graph.outputs.len() != 1
        || export.graph.nodes.len() != m.source_nodes
    {
        return None;
    }
    let mut state = None;
    let mut ops = Vec::new();
    for (index, (node, origin)) in export.graph.nodes.iter().zip(&m.origins).enumerate() {
        if node.work.is_empty() {
            if origin.name.starts_with("Y[") {
                if node.bytes < 8 || !node.bytes.is_multiple_of(8) || state.replace(index).is_some()
                {
                    return None;
                }
            } else if node.bytes > 8 || !(origin.name.starts_with("P[") || origin.name == "Const") {
                return None;
            }
            continue;
        }
        let [work] = node.work.as_slice() else {
            return None;
        };
        ops.push((work.op, work.count, index));
    }
    let state = state?;
    let nodes = &export.graph.nodes;
    let n = nodes[state].bytes / 8;
    match ops.as_slice() {
        [(Op::Multiply, a, mul), (Op::Add, b, end)]
            if *a == n
                && *b == n
                && export.graph.outputs == [*end]
                && nodes[*mul].inputs.len() == 2
                && nodes[*mul].inputs.contains(&state)
                && nodes[*end].inputs.contains(mul)
                && !nodes[*end].inputs.contains(&state) =>
        {
            Some(n)
        }
        [(Op::Chain { depth: 1 }, a, end)]
            if *a == n && nodes[*end].inputs == [state] && export.graph.outputs == [*end] =>
        {
            Some(n)
        }
        _ => None,
    }
}

pub(super) fn estimate(graph: &Export, rows: &[Probe]) -> Option<Estimate> {
    let width = affine_width(graph)?;
    let mut pairs = Vec::new();
    for row in rows {
        // A compact map uses a different execution path than a single scalar.
        if row.scope != SCOPE
            || row.width == 0
            || (row.width == 1) != (width == 1)
            || row.samples_ns.len() < 5
            || row.samples_ns.contains(&0)
        {
            continue;
        }
        for &ns in &row.samples_ns {
            pairs.extend([row.width as f64, ns as f64 / 1e6]);
        }
    }
    let fit = HardwareFit::new(&pairs);
    let ns = fit.estimate(width as f64)? * 1e6;
    Some(Estimate {
        scope: SCOPE,
        width,
        median_ns: ns.round().max(1.) as u64,
        method: fit.method(),
        validation_error_percent: fit.error_percent(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::timing::solve::{Metadata, Origin};
    use rumoca_phase_schedule::graph::{Device, Graph, Node, Work};

    fn affine(width: u64) -> Export {
        let source = |bytes| Node {
            inputs: vec![],
            bytes,
            work: vec![],
            devices: vec![Device::Cpu],
        };
        let op = |op, inputs| Node {
            inputs,
            bytes: width * 8,
            work: vec![Work {
                op,
                count: width,
                bits: 64,
            }],
            devices: vec![Device::Cpu],
        };
        let origins = ["Y[0]", "Const", "Mul", "Const", "Sub"]
            .into_iter()
            .enumerate()
            .map(|(id, name)| Origin {
                id,
                name: name.into(),
                owner: 0,
                operation: Some(id),
                program: None,
            })
            .collect();
        Export {
            graph: Graph {
                nodes: vec![
                    source(width * 8),
                    source(0),
                    op(Op::Multiply, vec![0, 1]),
                    source(0),
                    op(Op::Add, vec![2, 3]),
                ],
                outputs: vec![4],
            },
            metadata: Metadata {
                block: "derivative".into(),
                available_blocks: vec!["derivative"],
                output_index: None,
                source_precision: 64,
                precision: 64,
                instances: 1,
                source_nodes: 5,
                origins,
            },
        }
    }

    #[test]
    fn interpolates_only_within_an_independently_sampled_execution_family() {
        let rows = [(1, 900), (8, 80), (32, 320)].map(|(width, ns)| Probe {
            scope: SCOPE.to_owned(),
            width,
            samples_ns: vec![ns; 7],
        });
        assert_eq!(estimate(&affine(1), &rows).unwrap().median_ns, 900);
        assert_eq!(estimate(&affine(16), &rows).unwrap().median_ns, 160);
        assert!(estimate(&affine(64), &rows).is_none());
        assert!(estimate(&affine(4), &rows).is_none());
        let mut square = affine(16);
        square.graph.nodes[2].inputs = vec![0]; // the state squared
        assert!(estimate(&square, &rows).is_none());
        let mut other = affine(16);
        other.metadata.instances = 2;
        assert!(estimate(&other, &rows).is_none());
    }
}
