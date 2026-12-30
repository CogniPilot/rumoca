//! One source-output and register-version walk for kinematics and steady starts.
use crate::{ComputeBlock, ComputeNode, LinearOp, TensorInputKind};
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum StateSource {
    Direct(usize),
    Quaternion { binding: usize, lane: usize },
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct QuaternionBinding {
    pub(crate) q: [usize; 4],
    pub(crate) w: [usize; 3],
}
pub(crate) struct StateDerivativeSources {
    pub(crate) rows: Vec<Option<StateSource>>,
    pub(crate) quaternions: Vec<QuaternionBinding>,
}
impl StateSource {
    fn in_bounds(self, width: usize, bindings: &[QuaternionBinding]) -> bool {
        match self {
            Self::Direct(i) => i < width,
            Self::Quaternion { binding, .. } => bindings
                .get(binding)
                .is_some_and(|b| b.q.iter().chain(&b.w).all(|i| *i < width)),
        }
    }
    pub(crate) fn direct(self) -> Option<usize> {
        match self {
            Self::Direct(i) => Some(i),
            _ => None,
        }
    }
}
impl ComputeBlock {
    /// For each output, identify its exact Y slot through gathers and copies.
    /// A complete, unique placement is required. A computed output has no
    /// identity. Algebraic rate slots may lie beyond the state outputs.
    pub fn direct_y_reads(
        &self,
        output_count: usize,
        y_count: usize,
    ) -> Option<Vec<Option<usize>>> {
        Some(
            derive(self, output_count, y_count, None)?
                .rows
                .into_iter()
                .map(|source| source.and_then(StateSource::direct))
                .collect(),
        )
    }
}

pub(crate) fn derive(
    block: &ComputeBlock,
    output_count: usize,
    y_count: usize,
    calls: Option<&crate::SolvePureCallTable>,
) -> Option<StateDerivativeSources> {
    let source = block.checked_source_view("direct Y sources").ok()?;
    if source.output_count() != output_count {
        return None;
    }
    let mut reads = vec![None; output_count];
    let mut quaternions = Vec::new();
    let mut covered = vec![false; output_count];
    let mut cursor = 0usize;
    for (node_index, node) in block.nodes.iter().enumerate() {
        let (indices, sources) = node_reads(
            node,
            node_index,
            cursor,
            output_count,
            y_count,
            &mut quaternions,
            calls,
        )?;
        for (index, source) in indices.into_iter().zip(sources) {
            let claimed = covered.get_mut(index)?;
            if std::mem::replace(claimed, true) {
                return None;
            }
            reads[index] = source.filter(|source| source.in_bounds(y_count, &quaternions));
        }
        cursor = crate::tensor::advance_compute_output_cursor(
            "direct Y sources",
            node_index,
            node,
            cursor,
        )
        .ok()?;
    }
    covered
        .iter()
        .all(|&value| value)
        .then_some(StateDerivativeSources {
            rows: reads,
            quaternions,
        })
}
fn node_reads(
    node: &ComputeNode,
    node_index: usize,
    cursor: usize,
    output_count: usize,
    y_count: usize,
    quaternions: &mut Vec<QuaternionBinding>,
    calls: Option<&crate::SolvePureCallTable>,
) -> Option<(Vec<usize>, Vec<Option<StateSource>>)> {
    match node {
        ComputeNode::Map {
            domain, output_map, ..
        } => {
            if let Some((indices, sources)) =
                crate::cartesian_pairs::identity_map_reads(node, output_count, y_count)
            {
                return Some((
                    indices,
                    sources
                        .into_iter()
                        .map(|i| Some(StateSource::Direct(i)))
                        .collect(),
                ));
            }
            // Opaque explicit derivative rows retain their original execution;
            // no kinematic identity is inferred from constants or arithmetic.
            let indices = output_map.output_indices(domain).ok()?;
            let sources = vec![None; indices.len()];
            Some((indices, sources))
        }
        ComputeNode::LinSolve { n, .. } => {
            let end = cursor.checked_add(*n)?;
            if end > output_count {
                return None;
            }
            Some(((cursor..end).collect(), vec![None; *n]))
        }
        ComputeNode::ScalarPrograms(rows) => {
            let indices = rows
                .compute_block_output_indices("direct Y sources", node_index, cursor)
                .ok()?;
            let outputs = rows.programs().iter().enumerate().try_fold(
                Vec::new(),
                |mut outputs, (index, program)| {
                    outputs.extend(program_sources(
                        program,
                        rows.program_register_count(index)?,
                        quaternions,
                        calls,
                    )?);
                    Some(outputs)
                },
            )?;
            (indices.len() == outputs.len()).then_some((indices, outputs))
        }
        _ => None,
    }
}

fn program_sources(
    program: &[LinearOp],
    register_count: usize,
    quaternions: &mut Vec<QuaternionBinding>,
    calls: Option<&crate::SolvePureCallTable>,
) -> Option<Vec<Option<StateSource>>> {
    let mut registers = vec![None; register_count];
    let mut outputs = Vec::new();
    for op in program {
        if let Some(run) = op.storage_run()
            && run.input == TensorInputKind::Y
            && let Some(start) = run.registers
        {
            let start = start as usize;
            let range = registers.get_mut(start..start.checked_add(run.count)?)?;
            for (offset, slot) in range.iter_mut().enumerate() {
                *slot = Some(StateSource::Direct(run.first.checked_add(offset)?));
            }
            continue;
        }
        match *op {
            LinearOp::Move { dst, src } => registers[dst as usize] = registers[src as usize],
            LinearOp::StoreOutput { src } => outputs.push(registers[src as usize]),
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => {
                for index in 0..count {
                    outputs.push(registers[start as usize + index * stride]);
                }
            }
            LinearOp::PureCall {
                dst_start,
                ref input_starts,
                ref site,
            } if site.body_quaternion_kinematics().is_some()
                && calls.is_some_and(|calls| calls.matches_site(site)) =>
            {
                let binding = quaternion_inputs(&registers, input_starts).map(|(q, w)| {
                    let index = quaternions.len();
                    quaternions.push(QuaternionBinding { q, w });
                    index
                });
                for lane in 0..4 {
                    registers[dst_start as usize + lane] =
                        binding.map(|binding| StateSource::Quaternion { binding, lane });
                }
            }
            _ => {
                if let Some(start) = op.dst_register() {
                    let start = start as usize;
                    registers[start..start.checked_add(op.dst_register_count())?].fill(None);
                } else {
                    outputs.extend(std::iter::repeat_n(
                        None,
                        crate::ScalarProgramBlock::checked_program_output_count(
                            std::slice::from_ref(op),
                        )?,
                    ));
                }
            }
        }
    }
    Some(outputs)
}

fn quaternion_inputs(
    registers: &[Option<StateSource>],
    inputs: &[crate::Reg],
) -> Option<([usize; 4], [usize; 3])> {
    let [q_start, w_start] = inputs else {
        return None;
    };
    let mut q = [0; 4];
    let mut w = [0; 3];
    for (offset, value) in q.iter_mut().enumerate() {
        *value = registers
            .get(*q_start as usize + offset)?
            .as_ref()?
            .direct()?;
    }
    for (offset, value) in w.iter_mut().enumerate() {
        *value = registers
            .get(*w_start as usize + offset)?
            .as_ref()?
            .direct()?;
    }
    Some((q, w))
}
