use super::{Export, Origin, chain, work};
use rumoca_ir_solve::{
    ComputeBlock, ComputeNode, ComputeOutputImage, ComputeOutputPlacement, IndexIntervals,
    LinearOp, Reg, RegisterVersionProgram, ScalarProgramBlock, ScalarSlot, SolveLayout,
    SolvePureCallTable, SolveVariableStorageRole, TensorInputKind, slice_to_output,
};
use rumoca_phase_schedule::graph::{Device, Node, Op, Work};
use std::{
    collections::{BTreeMap, BTreeSet},
    ops::ControlFlow,
};

#[cfg(test)]
mod tests;

pub(super) fn export(
    result: &mut Export,
    block: &ComputeBlock,
    layout: &SolveLayout,
    calls: Option<&SolvePureCallTable>,
) -> Result<(), String> {
    // Batch members have independent state and external inputs. A fixed model
    // parameter or constant has just one transfer, even across many instances.
    let runs = layout.variable_storage_runs.iter().filter_map(|run| {
        let ScalarSlot::P { index, .. } = run.base else {
            return None;
        };
        let last = index.checked_add(run.scalar_count.checked_sub(1)?)?;
        matches!(
            run.role,
            SolveVariableStorageRole::Constant | SolveVariableStorageRole::Parameter
        )
        .then_some(index..=last)
    });
    let mut builder = Builder {
        result,
        calls,
        shared: IndexIntervals::of_intervals(runs),
        owner: 0,
        program: None,
        seen: BTreeMap::new(),
    };
    let view = block
        .checked_source_view("hardware")
        .map_err(|e| e.to_string())?;
    let flow = view
        .visit_output_placements(|placement| match builder.visit(placement) {
            Ok(()) => ControlFlow::Continue(()),
            Err(e) => ControlFlow::Break(e),
        })
        .map_err(|e| e.to_string())?;
    if let ControlFlow::Break(err) = flow {
        return Err(err);
    }
    Ok(())
}

struct Builder<'a> {
    result: &'a mut Export,
    calls: Option<&'a SolvePureCallTable>,
    shared: IndexIntervals,
    owner: usize,
    program: Option<usize>,
    // Shared external scalar values have one residence across checked rows.
    seen: BTreeMap<(String, u64), usize>,
}

impl Builder<'_> {
    fn visit(&mut self, placement: ComputeOutputPlacement<'_>) -> Result<(), String> {
        self.owner = placement.node_index();
        self.program = None;
        let output = self.result.metadata.output_index;
        let image = placement.image();
        let node = placement.node();
        match node {
            ComputeNode::ScalarPrograms(block) => self.scalar(block, image, output),
            ComputeNode::Map {
                base_ops,
                load_strides,
                ..
            }
            | ComputeNode::AffineStencil {
                base_ops,
                load_strides,
                ..
            } => {
                let ComputeOutputImage::Affine {
                    domain,
                    output_map,
                    invocations,
                    ..
                } = image
                else {
                    return Err("Invalid affine output placement".into());
                };
                let invocations = if let Some(index) = output {
                    let ordinals = output_map
                        .checked_ordinal_image(domain)
                        .map_err(|e| format!("{e:?}"))?
                        .ok_or("This affine map has no compact inverse for an output query")?;
                    if ordinals.ordinal_of(index).is_none() {
                        return Ok(());
                    }
                    1
                } else {
                    *invocations
                };
                let varying = load_strides.iter().map(|s| s.op_position).collect();
                let roots = self.row(base_ops, invocations, &varying)?;
                self.result.graph.outputs.extend(roots);
                Ok(())
            }
            ComputeNode::MatMul { .. } | ComputeNode::LinSolve { .. } => {
                if let Some(slot) = output {
                    if matches!(image,ComputeOutputImage::Contiguous(range) if !range.contains(&slot))
                    {
                        return Ok(());
                    }
                    return Err(
                        "A dense matrix operation is indivisible. Select its graph node instead."
                            .into(),
                    );
                }
                self.matrix(node)
            }
        }
    }

    fn scalar(
        &mut self,
        block: &ScalarProgramBlock,
        image: &ComputeOutputImage<'_>,
        output: Option<usize>,
    ) -> Result<(), String> {
        if let Some(index) = output {
            let slot = match image {
                ComputeOutputImage::Contiguous(range) if range.contains(&index) => {
                    index - range.start
                }
                ComputeOutputImage::Contiguous(_) => return Ok(()),
                _ => index,
            };
            let Some((program, ordinal)) = block.output_position(slot) else {
                return Ok(());
            };
            self.program = Some(program);
            let row = block.program(program).ok_or("Unknown scalar program")?;
            let narrowed;
            let row = if ScalarProgramBlock::checked_program_output_count(row) == Some(1) {
                row
            } else {
                narrowed = slice_to_output(row, ordinal).ok_or(
                    "This checked program cannot be sliced without changing failure behavior",
                )?;
                &narrowed
            };
            let roots = self.row(row, 1, &BTreeSet::new())?;
            self.result.graph.outputs.extend(roots);
            return Ok(());
        }
        for (i, row) in block.programs().iter().enumerate() {
            self.program = Some(i);
            let roots = self.row(row, 1, &BTreeSet::new())?;
            self.result.graph.outputs.extend(roots);
        }
        Ok(())
    }

    fn matrix(&mut self, node: &ComputeNode) -> Result<(), String> {
        let bits = self.result.metadata.precision;
        let count = self.result.metadata.instances;
        let (name, work, mut inputs, width) = match node {
            ComputeNode::MatMul {
                lhs_ops,
                lhs_start,
                rhs_ops,
                rhs_start,
                m,
                k,
                n,
                ..
            } => {
                let mut inputs = self.sources(lhs_ops, &[(*lhs_start, m * k)])?;
                inputs.extend(self.sources(rhs_ops, &[(*rhs_start, k * n)])?);
                (
                    "MatMul",
                    work::matrix(*m, *k, *n, count, bits)?,
                    inputs,
                    m * n,
                )
            }
            ComputeNode::LinSolve {
                setup_ops,
                matrix_start,
                rhs_start,
                n,
                ..
            } => {
                let inputs =
                    self.sources(setup_ops, &[(*matrix_start, n * n), (*rhs_start, *n)])?;
                (
                    "LinSolve",
                    vec![Work {
                        op: Op::Unknown,
                        count,
                        bits,
                    }],
                    inputs,
                    *n,
                )
            }
            _ => return Err("Expected a matrix program".into()),
        };
        inputs.sort_unstable();
        inputs.dedup();
        let bytes = work::byte_count(count, width, bits)?;
        let id = self.add(None, name.into(), inputs, bytes, work);
        self.result.graph.outputs.push(id);
        Ok(())
    }

    fn sources(&mut self, ops: &[LinearOp], ranges: &[(Reg, usize)]) -> Result<Vec<usize>, String> {
        // Reuse the IR register-version proof to resolve the packed operand
        // registers at the end of the setup program, including partial overwrites.
        let mut row = ops.to_vec();
        row.extend(
            ranges
                .iter()
                .map(|&(start, count)| LinearOp::StoreOutputRange {
                    start,
                    count,
                    stride: 1,
                }),
        );
        self.row(&row, 1, &BTreeSet::new())
    }

    fn add(
        &mut self,
        operation: Option<usize>,
        name: String,
        inputs: Vec<usize>,
        bytes: u64,
        work: Vec<Work>,
    ) -> usize {
        let id = self.result.graph.nodes.len();
        self.result.metadata.origins.push(Origin {
            id,
            owner: self.owner,
            program: self.program,
            operation,
            name,
        });
        let devices = if work.is_empty() {
            vec![Device::Cpu]
        } else {
            vec![Device::Cpu, Device::Gpu]
        };
        self.result.graph.nodes.push(Node {
            inputs,
            bytes,
            work,
            devices,
        });
        id
    }

    fn row(
        &mut self,
        row: &[LinearOp],
        lanes: usize,
        varying: &BTreeSet<usize>,
    ) -> Result<Vec<usize>, String> {
        let versions = RegisterVersionProgram::derive(row).ok_or_else(|| {
            format!(
                "Cannot prove compact register dependencies for Solve owner {}",
                self.owner
            )
        })?;
        let actions = chain::recognize(row, &versions);
        let mut writes = Vec::with_capacity(row.len());
        let mut outputs = Vec::new();
        let n = work::product(self.result.metadata.instances, lanes)?;
        let bits = self.result.metadata.precision;
        for (i, op) in row.iter().enumerate() {
            let mut inputs = versions.operations()[i]
                .operands()
                .iter()
                .map(|operand| writes[operand.producer()])
                .collect::<Vec<usize>>();
            inputs.sort_unstable();
            inputs.dedup();
            let id = match actions[i] {
                chain::Action::Inlined => usize::MAX,
                chain::Action::Chain { source, depth } => self.add(
                    Some(i),
                    format!("Chain({depth})"),
                    vec![writes[source]],
                    work::byte_count(n, 1, bits)?,
                    vec![Work {
                        op: Op::Chain { depth },
                        count: n,
                        bits,
                    }],
                ),
                chain::Action::Normal => self.operation(i, op, inputs, n, varying.contains(&i))?,
            };
            writes.push(id);
            if op.dst_register().is_none() {
                outputs.push(id);
            }
        }
        Ok(outputs)
    }

    fn shared_input(&self, op: &LinearOp) -> bool {
        match op {
            LinearOp::LoadP { index, .. } => self.shared.contains(*index),
            LinearOp::TensorLoad {
                input: TensorInputKind::P,
                input_start,
                count,
                seed_start: None,
                ..
            } => input_start.checked_add(*count).is_some_and(|end| {
                IndexIntervals::range(*input_start, end).is_subset(&self.shared)
            }),
            _ => false,
        }
    }

    fn operation(
        &mut self,
        i: usize,
        op: &LinearOp,
        inputs: Vec<usize>,
        n: u64,
        varying: bool,
    ) -> Result<usize, String> {
        let bits = self.result.metadata.precision;
        let instances = if self.shared_input(op) {
            1
        } else {
            self.result.metadata.instances
        };
        let n = n / self.result.metadata.instances * instances;
        let output_bytes = work::byte_count(n, work::width(op)?, bits)?;
        let name = work::label(op);
        if let LinearOp::FunctionConditional { program, .. } = op
            && let Some(calls) = self.calls
            && let Some(slots) = super::pure::guarded_integer_equal(program, calls)
        {
            let mut sources = Vec::new();
            for index in slots {
                let load = LinearOp::LoadP { dst: 0, index };
                sources.push(self.operation(i, &load, Vec::new(), n, false)?);
            }
            sources.sort_unstable();
            sources.dedup();
            return Ok(self.add(
                Some(i),
                "GuardedIntegerEqual (slower measured arm)".into(),
                sources,
                output_bytes,
                vec![Work {
                    op: Op::GuardedIntegerEqual,
                    count: n,
                    bits,
                }],
            ));
        }
        match op {
            LinearOp::LoadTime { .. }
            | LinearOp::LoadP { .. }
            | LinearOp::LoadY { .. }
            | LinearOp::LoadSeed { .. }
            | LinearOp::TensorLoad {
                seed_start: None, ..
            } if !varying => {
                let bytes = work::byte_count(instances, work::width(op)?, bits)?;
                let key = (name.clone(), bytes);
                if let Some(&id) = self.seen.get(&key) {
                    return Ok(id);
                }
                let id = self.add(Some(i), name, inputs, bytes, Vec::new());
                self.seen.insert(key, id);
                Ok(id)
            }
            LinearOp::TensorLoad { .. }
            | LinearOp::LoadY { .. }
            | LinearOp::LoadP { .. }
            | LinearOp::LoadSeed { .. } => {
                Ok(self.add(Some(i), name, inputs, output_bytes, Vec::new()))
            }
            LinearOp::StoreOutput { .. } | LinearOp::StoreOutputRange { stride: 1, .. }
                if inputs.len() == 1
                    && [0, output_bytes].contains(&self.result.graph.nodes[inputs[0]].bytes) =>
            {
                Ok(inputs[0])
            }
            _ => {
                let work = match (op, self.calls) {
                    (LinearOp::PureCall { site, .. }, Some(calls)) => {
                        super::pure::count(calls, site.owner(), n, bits)?
                    }
                    _ => work::count(op, n, bits)?,
                };
                let bytes = if work.is_empty() { 0 } else { output_bytes };
                Ok(self.add(Some(i), name, inputs, bytes, work))
            }
        }
    }
}
