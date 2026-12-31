//! Export a checked Solve expression DAG without expanding compact tensor domains.
//! This is a cost query. It neither changes arithmetic nor schedules model execution.
mod chain;
mod programs;
mod pure;
mod work;

use rumoca_ir_solve::{
    ComputeBlock, ScopedSolvePureCallTable, SolveModel, SolveProblem, SolvePureCallTable,
    SolveRealFormat, validate_problem_pure_call_sites,
};
use rumoca_phase_schedule::graph::{Device, Graph, Node};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

/// Node numbers refer to the selected block after any output slicing.
#[derive(Clone, Debug, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct Selection {
    pub block: Option<String>,
    pub output_index: Option<usize>,
    /// Roots whose transitive dependencies are required. Empty selects the block.
    pub node: Vec<usize>,
    /// Already materialized values at the boundary of the selected computation.
    pub input_node: Vec<usize>,
    pub instances: u64,
    /// A what-if estimate, never a change to the model's arithmetic.
    pub estimate_bits: Option<u32>,
}

impl Default for Selection {
    fn default() -> Self {
        Self {
            block: None,
            output_index: None,
            node: Vec::new(),
            input_node: Vec::new(),
            instances: 1,
            estimate_bits: None,
        }
    }
}

/// Maps each deployed node back to its owning ComputeNode and checked program.
#[derive(Debug, Serialize)]
pub struct Origin {
    pub id: usize,
    pub owner: usize,
    pub program: Option<usize>,
    pub operation: Option<usize>,
    pub name: String,
}

#[derive(Debug, Serialize)]
pub struct Metadata {
    pub block: String,
    pub available_blocks: Vec<&'static str>,
    pub output_index: Option<usize>,
    pub source_precision: u32,
    pub precision: u32,
    pub instances: u64,
    pub source_nodes: usize,
    pub origins: Vec<Origin>,
}

#[derive(Debug)]
pub struct Export {
    pub graph: Graph,
    pub metadata: Metadata,
}

impl Export {
    /// The Solve wire reader checks the schema version, shape and program ownership.
    pub fn from_json(bytes: &[u8], selection: &Selection) -> Result<Self, String> {
        Self::alternatives(bytes, selection, false)?
            .pop()
            .ok_or_else(|| "Missing projection".into())
    }

    /// Build each width from the same checked program. Byte counts, tensor
    /// domains and graph slices are derived independently for each layout.
    pub fn alternatives(
        bytes: &[u8],
        selection: &Selection,
        compare: bool,
    ) -> Result<Vec<Self>, String> {
        let project = |problem: &SolveProblem, calls: Option<&SolvePureCallTable>| {
            if !compare {
                return Self::build(problem, selection, calls).map(|e| vec![e]);
            }
            [32, 64]
                .into_iter()
                .map(|width| {
                    let selected = Selection {
                        estimate_bits: Some(width),
                        ..selection.clone()
                    };
                    Self::build(problem, &selected, calls)
                })
                .collect()
        };
        // The compiler sends a scoped pair when the registered programs use
        // pure calls. Their owner table must be read before any call site.
        if bytes.iter().find(|b| !b.is_ascii_whitespace()) == Some(&b'[') {
            let (calls, problem): (ScopedSolvePureCallTable, SolveProblem) =
                serde_json::from_slice(bytes).map_err(|e| format!("Invalid Solve package: {e}"))?;
            let calls = calls.into_table();
            validate_problem_pure_call_sites(&problem, &calls).map_err(|e| e.to_string())?;
            return project(&problem, Some(&calls));
        }
        let problem: SolveProblem =
            serde_json::from_slice(bytes).map_err(|e| format!("Invalid Solve IR: {e}"))?;
        project(&problem, None)
    }

    /// Keep the checked owner's program available for pricing pure calls.
    pub fn from_model(model: &SolveModel, selection: &Selection) -> Result<Self, String> {
        validate_problem_pure_call_sites(&model.problem, &model.pure_calls)
            .map_err(|e| e.to_string())?;
        Self::build(&model.problem, selection, Some(&model.pure_calls))
    }

    fn build(
        problem: &SolveProblem,
        selected: &Selection,
        calls: Option<&SolvePureCallTable>,
    ) -> Result<Self, String> {
        let discrete = ComputeBlock::from_scalar_program_block(problem.discrete.rhs.clone());
        let blocks = [
            ("derivative", &problem.continuous.derivative_rhs),
            ("implicit", &problem.continuous.implicit_rhs),
            ("residual", &problem.continuous.residual),
            ("manifold", &problem.continuous.manifold_residual),
            ("initial", problem.initialization.residual()),
            ("discrete", &discrete),
            ("discrete-map", &problem.discrete.structured_rhs),
        ];
        let available_blocks: Vec<_> = blocks
            .iter()
            .filter(|(_, block)| !block.nodes.is_empty())
            .map(|&(name, _)| name)
            .collect();
        let name = selected
            .block
            .as_deref()
            .or_else(|| available_blocks.first().copied())
            .ok_or("The Solve problem has no nonempty expression blocks")?;
        let (_, block) = blocks
            .into_iter()
            .find(|&(n, b)| n == name && !b.nodes.is_empty())
            .ok_or_else(|| {
                format!(
                    "No nonempty Solve block '{name}'. Available blocks: {}",
                    available_blocks.join(", ")
                )
            })?;
        let source_precision = match problem.row_arithmetic.real_format() {
            SolveRealFormat::Binary32 => 32,
            SolveRealFormat::Binary64 => 64,
        };
        let precision = selected.estimate_bits.unwrap_or(source_precision);
        if !matches!(precision, 32 | 64) || selected.instances == 0 {
            return Err("Expected positive instances and 32- or 64-bit arithmetic".into());
        }
        let mut projection = Self {
            graph: Graph {
                nodes: Vec::new(),
                outputs: Vec::new(),
            },
            metadata: Metadata {
                block: name.to_owned(),
                available_blocks,
                output_index: selected.output_index,
                source_precision,
                precision,
                instances: selected.instances,
                source_nodes: 0,
                origins: Vec::new(),
            },
        };
        programs::export(&mut projection, block, &problem.solve_layout, calls)?;
        projection.metadata.source_nodes = projection.graph.nodes.len();
        projection.select(selected)?;
        Ok(projection)
    }

    // Repeated roots and shared operands are evaluated once. The original
    // producer order is topological, so one reverse pass also handles deep DAGs.
    fn select(&mut self, selected: &Selection) -> Result<(), String> {
        let count = self.graph.nodes.len();
        if count == 0 || self.graph.outputs.is_empty() {
            return Err("No matching Solve outputs in this block".into());
        }
        let cuts: BTreeSet<_> = selected.input_node.iter().copied().collect();
        let roots: BTreeSet<_> = if selected.node.is_empty() {
            &self.graph.outputs
        } else {
            &selected.node
        }
        .iter()
        .copied()
        .collect();
        if let Some(id) = roots.iter().chain(&cuts).find(|&&id| id >= count) {
            return Err(format!(
                "Node {id} lies outside this block of {count} nodes"
            ));
        }
        if cuts.is_empty() && selected.node.is_empty() {
            return Ok(());
        }
        let mut keep = roots.clone();
        for index in (0..count).rev() {
            if keep.contains(&index) && !cuts.contains(&index) {
                keep.extend(self.graph.nodes[index].inputs.iter().copied());
            }
        }
        if let Some(id) = cuts.difference(&keep).next() {
            return Err(format!(
                "Input node {id} is outside the selected expression"
            ));
        }
        let mut mapping = vec![usize::MAX; count];
        let nodes = std::mem::take(&mut self.graph.nodes);
        for (index, mut node) in nodes
            .into_iter()
            .enumerate()
            .filter(|(i, _)| keep.contains(i))
        {
            if cuts.contains(&index) {
                node = Node {
                    inputs: Vec::new(),
                    bytes: node.bytes,
                    work: Vec::new(),
                    devices: vec![Device::Cpu],
                };
            }
            node.inputs.iter_mut().for_each(|id| *id = mapping[*id]);
            mapping[index] = self.graph.nodes.len();
            self.graph.nodes.push(node);
        }
        self.metadata.origins.retain(|o| keep.contains(&o.id));
        self.graph.outputs = roots.into_iter().map(|id| mapping[id]).collect();
        Ok(())
    }
}
