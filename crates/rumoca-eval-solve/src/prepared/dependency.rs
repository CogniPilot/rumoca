use std::{collections::BTreeSet, ops::Range};

use rumoca_ir_solve::{
    BinaryOp, LinearOp, RefreshPlan, Reg, ScalarProgramRegisterFlow, ScalarProgramYDependency,
    TensorInputKind, UnaryOp,
};

use crate::required_registers;

pub(super) struct YDependencyAnalyzer<'a> {
    dependency: ScalarProgramYDependency<'a>,
    target_y_index: usize,
}

impl<'a> YDependencyAnalyzer<'a> {
    pub(super) fn new(row: &'a [LinearOp], target_y_index: usize) -> Self {
        Self {
            dependency: ScalarProgramYDependency::new(row),
            target_y_index,
        }
    }

    pub(super) fn depends_on(&mut self, reg: u32) -> bool {
        self.dependency.depends_on(reg, self.target_y_index)
    }
}

pub(crate) fn row_reads_y_index(program: &[LinearOp], target: usize) -> bool {
    row_y_input_ranges(program)
        .iter()
        .any(|range| range.contains(&target))
}

/// Compact runtime-Y intervals read by one retained scalar/tensor program.
///
/// Tensor loads remain ranges here. A consumer that genuinely needs scalar
/// dependency views can enumerate only producer coordinates intersecting the
/// ranges without rebuilding one load operation per lane.
pub(crate) fn row_y_input_ranges(program: &[LinearOp]) -> Vec<Range<usize>> {
    #[cfg(test)]
    crate::refresh_plan::record_input_range_walk();
    let mut ranges = Vec::new();
    collect_y_input_ranges(program, &mut ranges);
    ranges.sort_unstable_by_key(|range| (range.start, range.end));
    let mut merged: Vec<Range<usize>> = Vec::with_capacity(ranges.len());
    for range in ranges {
        if range.is_empty() {
            continue;
        }
        if let Some(previous) = merged.last_mut()
            && range.start <= previous.end
        {
            previous.end = previous.end.max(range.end);
        } else {
            merged.push(range);
        }
    }
    merged
}

fn collect_y_input_ranges(program: &[LinearOp], ranges: &mut Vec<Range<usize>>) {
    for op in program {
        match op {
            LinearOp::LoadY { index, .. } => {
                ranges.push(*index..index.saturating_add(1));
            }
            LinearOp::TensorLoad {
                input: rumoca_ir_solve::TensorInputKind::Y,
                input_start,
                count,
                ..
            } => {
                ranges.push(*input_start..input_start.saturating_add(*count));
            }
            LinearOp::FunctionFold { program, .. }
            | LinearOp::GuardedFunctionFold { program, .. }
            | LinearOp::StoreOutputFunctionFold { program, .. } => {
                for region in program.regions() {
                    collect_y_input_ranges(region, ranges);
                }
            }
            LinearOp::FunctionConditional { program, .. } => {
                for arm in &program.arms {
                    collect_y_input_ranges(&arm.condition, ranges);
                    collect_y_input_ranges(&arm.result, ranges);
                }
                collect_y_input_ranges(&program.fallback, ranges);
            }
            _ => {}
        }
    }
}

pub(super) fn reg_depends_on_y_index(row: &[LinearOp], reg: u32, target_y_index: usize) -> bool {
    YDependencyAnalyzer::new(row, target_y_index).depends_on(reg)
}

/// Whether an operation of `prefix` that can fail on its operand values
/// ([`op_can_fail`]) reads any of `y_indices`. A failure depends on every
/// operand, so each such operation is judged by what it reads: a register
/// version depending on one of `y_indices` when it executes (whatever its
/// output summaries say), or one of them directly inside a nested body.
pub(super) fn failable_op_reads_any_y_index(prefix: &[LinearOp], y_indices: &[usize]) -> bool {
    if y_indices.is_empty() {
        return false;
    }
    let Ok(flow) = ScalarProgramRegisterFlow::derive(prefix) else {
        return true;
    };
    let targets: BTreeSet<usize> = y_indices.iter().copied().collect();
    prefix.iter().enumerate().any(|(position, op)| {
        if !op_can_fail(op) {
            return false;
        }
        if op.reads_y_index_in(&targets) {
            return true;
        }
        let dependency = ScalarProgramYDependency::new(&prefix[..position]);
        let independent = (0..flow.register_count())
            .map(|register| {
                !y_indices
                    .iter()
                    .any(|&y_index| dependency.depends_on(register as Reg, y_index))
            })
            .collect::<Vec<_>>();
        !ScalarProgramRegisterFlow::op_reads_only(op, position, &independent)
    })
}

/// Whether evaluating `op` can return an error, rather than a non-finite
/// value, depending on its operand values: a checked runtime tensor read,
/// a singular dense solve, a pure
/// call whose body raises, an external-table query, a random-generator op
/// on runtime state, or a function fold or conditional whose body holds one
/// of these. Structural errors (register bounds, uninitialized registers)
/// fail the same way on every input.
pub(super) fn op_can_fail(op: &LinearOp) -> bool {
    match op {
        LinearOp::LoadIndexedRegister { indices, .. }
        | LinearOp::LoadIndexedFoldCarried { indices, .. }
        | LinearOp::LoadIndexedFoldCapture { indices, .. } => indices
            .iter()
            .any(|index| matches!(index, rumoca_ir_solve::TensorIndex::Runtime(_))),
        LinearOp::LinearSolveComponent { .. }
        | LinearOp::PureCall { .. }
        | LinearOp::PureCallObservation { .. }
        | LinearOp::PureCallDirectional { .. }
        | LinearOp::TableBounds { .. }
        | LinearOp::TableLookup { .. }
        | LinearOp::TableNextEvent { .. }
        | LinearOp::RandomInitialState { .. }
        | LinearOp::RandomResult { .. }
        | LinearOp::RandomState { .. }
        | LinearOp::ImpureRandomInit { .. }
        | LinearOp::ImpureRandom { .. }
        | LinearOp::ImpureRandomInteger { .. } => true,
        LinearOp::FunctionFold { program, .. }
        | LinearOp::GuardedFunctionFold { program, .. }
        | LinearOp::StoreOutputFunctionFold { program, .. } => {
            program.regions().flatten().any(op_can_fail)
        }
        LinearOp::FunctionConditional { program, .. } => program
            .arms
            .iter()
            .flat_map(|arm| arm.condition.iter().chain(arm.result.iter()))
            .chain(program.fallback.iter())
            .any(op_can_fail),
        _ => false,
    }
}

#[derive(Clone, Copy, Default)]
struct GradientDependency {
    value_parameter_only: bool,
    gradient_zero: bool,
    gradient_parameter_only: bool,
}

impl GradientDependency {
    const PARAMETER_VALUE: Self = Self {
        value_parameter_only: true,
        gradient_zero: true,
        gradient_parameter_only: true,
    };
    const TIME_VALUE: Self = Self {
        value_parameter_only: false,
        gradient_zero: true,
        gradient_parameter_only: true,
    };
    const Y_VALUE: Self = Self {
        value_parameter_only: false,
        gradient_zero: false,
        gradient_parameter_only: true,
    };

    fn coordinate(index: usize, fixed: &BTreeSet<usize>) -> Self {
        if fixed.contains(&index) {
            Self::PARAMETER_VALUE
        } else {
            Self::Y_VALUE
        }
    }
}

pub(super) fn parameter_static_y_gradient(row: &[LinearOp]) -> bool {
    parameter_static_y_gradient_inner(row, &BTreeSet::new()).unwrap_or(false)
}

fn parameter_static_y_gradient_inner(row: &[LinearOp], fixed: &BTreeSet<usize>) -> Option<bool> {
    let register_count = required_registers(row).ok()?;
    let mut registers = vec![GradientDependency::default(); register_count];
    let mut output = None;
    for op in row {
        let dependency = match *op {
            LinearOp::Const { dst, .. } | LinearOp::LoadP { dst, .. } => {
                Some((dst, GradientDependency::PARAMETER_VALUE))
            }
            LinearOp::LoadTime { dst } => Some((dst, GradientDependency::TIME_VALUE)),
            LinearOp::LoadY { dst, index } => {
                Some((dst, GradientDependency::coordinate(index, fixed)))
            }
            LinearOp::LoadIndexedP { .. } => return Some(false),
            LinearOp::Move { dst, src } => Some((dst, dependency_at(&registers, src)?)),
            LinearOp::Unary { dst, op, arg } => {
                let arg = dependency_at(&registers, arg)?;
                let result = if matches!(op, UnaryOp::Neg) || arg.value_parameter_only {
                    arg
                } else {
                    GradientDependency::default()
                };
                Some((dst, result))
            }
            LinearOp::Binary { dst, op, lhs, rhs } => Some((
                dst,
                binary_gradient_dependency(
                    op,
                    dependency_at(&registers, lhs)?,
                    dependency_at(&registers, rhs)?,
                ),
            )),
            LinearOp::Compare { dst, lhs, rhs, .. } => {
                let lhs = dependency_at(&registers, lhs)?;
                let rhs = dependency_at(&registers, rhs)?;
                Some((
                    dst,
                    GradientDependency {
                        value_parameter_only: lhs.value_parameter_only && rhs.value_parameter_only,
                        gradient_zero: true,
                        gradient_parameter_only: true,
                    },
                ))
            }
            LinearOp::Select {
                dst,
                cond,
                if_true,
                if_false,
            } => Some((
                dst,
                select_gradient_dependency(
                    dependency_at(&registers, cond)?,
                    dependency_at(&registers, if_true)?,
                    dependency_at(&registers, if_false)?,
                ),
            )),
            LinearOp::StoreOutput { src } => {
                if output.is_some() {
                    return Some(false);
                }
                output = Some(dependency_at(&registers, src)?);
                None
            }
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => {
                if output.is_some() {
                    return Some(false);
                }
                let stored = (0..count)
                    .map(|ordinal| dependency_at(&registers, start + reg_offset(ordinal * stride)?))
                    .collect::<Option<Vec<_>>>()?;
                output = Some(joint(stored));
                None
            }
            LinearOp::TensorLoad { .. }
            | LinearOp::TensorBinary { .. }
            | LinearOp::MatrixMultiply { .. }
            | LinearOp::TensorTranspose { .. }
            | LinearOp::TensorConcatenate { .. } => {
                tensor_gradient_dependency(op, &mut registers, fixed)?;
                None
            }
            LinearOp::LoadSeed { .. } | LinearOp::LinearSolveComponent { .. } => {
                return Some(false);
            }
            _ => return Some(false),
        };
        if let Some((dst, dependency)) = dependency {
            *registers.get_mut(dst as usize)? = dependency;
        }
    }
    Some(output.is_some_and(|dependency| dependency.gradient_parameter_only))
}

fn dependency_at(registers: &[GradientDependency], register: u32) -> Option<GradientDependency> {
    registers.get(register as usize).copied()
}

fn reg_offset(offset: usize) -> Option<Reg> {
    Reg::try_from(offset).ok()
}

/// The dependency every element of an aggregate has at least: a parameter
/// value, a zero gradient, or a parameter-only gradient when each element
/// has it.
fn joint(dependencies: impl IntoIterator<Item = GradientDependency>) -> GradientDependency {
    dependencies
        .into_iter()
        .fold(GradientDependency::PARAMETER_VALUE, |acc, element| {
            GradientDependency {
                value_parameter_only: acc.value_parameter_only && element.value_parameter_only,
                gradient_zero: acc.gradient_zero && element.gradient_zero,
                gradient_parameter_only: acc.gradient_parameter_only
                    && element.gradient_parameter_only,
            }
        })
}

/// The element dependencies of `count` registers from `start`.
fn range_at(
    registers: &[GradientDependency],
    start: Reg,
    count: usize,
) -> Option<Vec<GradientDependency>> {
    (0..count)
        .map(|offset| dependency_at(registers, start + reg_offset(offset)?))
        .collect()
}

fn write_range(
    registers: &mut [GradientDependency],
    start: Reg,
    values: Vec<GradientDependency>,
) -> Option<()> {
    for (offset, value) in values.into_iter().enumerate() {
        *registers.get_mut((start + reg_offset(offset)?) as usize)? = value;
    }
    Some(())
}

/// The dependencies a primal tensor operation writes (one lane: a program
/// carrying tangent lanes or seeds is not certified). An elementwise
/// operation and a matrix product take the scalar rules element by element;
/// a transpose or a concatenation gives every element the joint of its
/// sources. `None` refuses the program.
fn tensor_gradient_dependency(
    op: &LinearOp,
    registers: &mut [GradientDependency],
    fixed: &BTreeSet<usize>,
) -> Option<()> {
    let (dst, values) = match *op {
        LinearOp::TensorLoad {
            dst_start,
            input,
            input_start,
            count,
            seed_start: None,
            lanes: 1,
        } => {
            let values = match input {
                TensorInputKind::Y if !fixed.is_empty() => (input_start
                    ..input_start.checked_add(count)?)
                    .map(|i| GradientDependency::coordinate(i, fixed))
                    .collect(),
                TensorInputKind::Y => vec![GradientDependency::Y_VALUE; count],
                TensorInputKind::P => vec![GradientDependency::PARAMETER_VALUE; count],
            };
            (dst_start, values)
        }
        LinearOp::TensorBinary {
            dst_start,
            op,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes: 1,
        } => {
            let values = (0..count)
                .map(|i| {
                    let lhs = dependency_at(registers, lhs_start + reg_offset(i * lhs_stride)?)?;
                    let rhs = dependency_at(registers, rhs_start + reg_offset(i * rhs_stride)?)?;
                    Some(binary_gradient_dependency(op, lhs, rhs))
                })
                .collect::<Option<Vec<_>>>()?;
            (dst_start, values)
        }
        LinearOp::MatrixMultiply {
            dst_start,
            lhs_start,
            rhs_start,
            rows,
            inner,
            columns,
            lanes: 1,
        } => {
            let values = (0..rows * columns)
                .map(|entry| {
                    let operands = (lhs_start, rhs_start, inner, columns);
                    product_entry(registers, operands, entry / columns, entry % columns)
                })
                .collect::<Option<Vec<_>>>()?;
            (dst_start, values)
        }
        LinearOp::TensorTranspose {
            dst_start,
            src_start,
            rows,
            columns,
            element_width,
            lanes: 1,
        } => {
            let count = rows.checked_mul(columns)?.checked_mul(element_width)?;
            let all = joint(range_at(registers, src_start, count)?);
            (dst_start, vec![all; count])
        }
        LinearOp::TensorConcatenate {
            dst_start,
            ref sources,
            ref dimensions,
            lanes: 1,
            ..
        } => {
            let mut all = Vec::new();
            for source in sources.iter() {
                let count = element_count(&source.dimensions)?;
                all.extend(range_at(registers, source.start, count)?);
            }
            (dst_start, vec![joint(all); element_count(dimensions)?])
        }
        _ => return None,
    };
    write_range(registers, dst, values)
}

/// Entry (`row`, `column`) of a matrix product: the sum over the inner
/// extent of the products of its operands' elements, under the scalar rules;
/// an empty sum is a constant.
fn product_entry(
    registers: &[GradientDependency],
    (lhs_start, rhs_start, inner, columns): (Reg, Reg, usize, usize),
    row: usize,
    column: usize,
) -> Option<GradientDependency> {
    let mut sum: Option<GradientDependency> = None;
    for k in 0..inner {
        let lhs = dependency_at(registers, lhs_start + reg_offset(row * inner + k)?)?;
        let rhs = dependency_at(registers, rhs_start + reg_offset(k * columns + column)?)?;
        let product = binary_gradient_dependency(BinaryOp::Mul, lhs, rhs);
        sum = Some(sum.map_or(product, |sum| {
            binary_gradient_dependency(BinaryOp::Add, sum, product)
        }));
    }
    Some(sum.unwrap_or(GradientDependency::PARAMETER_VALUE))
}

fn element_count(dimensions: &[u32]) -> Option<usize> {
    dimensions
        .iter()
        .try_fold(1usize, |count, &extent| count.checked_mul(extent as usize))
}

fn binary_gradient_dependency(
    op: BinaryOp,
    lhs: GradientDependency,
    rhs: GradientDependency,
) -> GradientDependency {
    if lhs.value_parameter_only && rhs.value_parameter_only {
        return GradientDependency::PARAMETER_VALUE;
    }
    let value_parameter_only = false;
    match op {
        BinaryOp::Add | BinaryOp::Sub => GradientDependency {
            value_parameter_only,
            gradient_zero: lhs.gradient_zero && rhs.gradient_zero,
            gradient_parameter_only: lhs.gradient_parameter_only && rhs.gradient_parameter_only,
        },
        BinaryOp::Mul => GradientDependency {
            value_parameter_only,
            gradient_zero: lhs.gradient_zero && rhs.gradient_zero,
            gradient_parameter_only: lhs.gradient_parameter_only
                && rhs.gradient_parameter_only
                && (lhs.gradient_zero || rhs.value_parameter_only)
                && (rhs.gradient_zero || lhs.value_parameter_only),
        },
        // `a / b` carries the gradient of either operand: a divisor that reads
        // solver Y contributes `-a / b^2` times its own.
        BinaryOp::Div => GradientDependency {
            value_parameter_only,
            gradient_zero: lhs.gradient_zero && rhs.gradient_zero,
            gradient_parameter_only: rhs.value_parameter_only && lhs.gradient_parameter_only,
        },
        BinaryOp::Pow
        | BinaryOp::And
        | BinaryOp::Or
        | BinaryOp::Atan2
        | BinaryOp::Min
        | BinaryOp::Max => GradientDependency::default(),
    }
}

fn select_gradient_dependency(
    condition: GradientDependency,
    if_true: GradientDependency,
    if_false: GradientDependency,
) -> GradientDependency {
    // Whichever branch the condition selects, a selection between two
    // branches without a gradient has none: only a selection between
    // gradients needs a parameter-only condition to keep its gradient
    // parameter-static.
    let gradient_zero = if_true.gradient_zero && if_false.gradient_zero;
    GradientDependency {
        value_parameter_only: condition.value_parameter_only
            && if_true.value_parameter_only
            && if_false.value_parameter_only,
        gradient_zero,
        gradient_parameter_only: gradient_zero
            || (condition.value_parameter_only
                && if_true.gradient_parameter_only
                && if_false.gradient_parameter_only),
    }
}

impl super::PreparedScalarProgramBlock {
    /// Parameter key for the state-direction action through this projection.
    /// A parameter-only singleton assignment has zero state tangent. Only
    /// after checking its source and adding its parameters to the key may
    /// a later row use the target as a fixed coefficient (e.g. `v - R*i`).
    /// A seed inside a simultaneous block gives no such guarantee.
    pub fn projected_gradient_parameters(&self, plan: &RefreshPlan) -> Option<BTreeSet<usize>> {
        let definitions: BTreeSet<_> = plan
            .static_causal_rows()
            .iter()
            .filter(|row| row.direct_assignment_certified() && row.exact_assignment_certified())
            .map(|row| (row.equation_index(), row.target_index()))
            .collect();
        let mut fixed = BTreeSet::new();
        let mut slots = BTreeSet::new();
        for block in plan.simultaneous_plan.blocks.scalar_blocks() {
            for &row in &block.rows {
                slots.extend(self.projected_row_parameters(row, &fixed)?);
            }
            if let (&[row], &[target]) = (block.rows.as_slice(), block.y_indices.as_slice())
                && definitions.contains(&(row, target))
                && let Some(program) = self.single_output_row_for_output_index(row)
                && self
                    .program_y_input_ranges(program)?
                    .into_iter()
                    .flatten()
                    .all(|i| i == target || fixed.contains(&i))
            {
                fixed.insert(target);
            }
        }
        Some(slots)
    }

    fn projected_row_parameters(&self, row: usize, fixed: &BTreeSet<usize>) -> Option<&[usize]> {
        let (program, _) = self.row_output_position(row)?;
        if let Some(params) = self.parameter_static_y_gradient_params(program) {
            return Some(params);
        }
        if fixed.is_empty()
            || !parameter_static_y_gradient_inner(self.block.program(program)?, fixed)?
        {
            return None;
        }
        self.row_parameter_indices(program)
    }

    /// The solver-Y intervals program `program` reads, nested regions
    /// included, sorted and merged; `None` for a program the block lacks.
    pub fn program_y_input_ranges(&self, program: usize) -> Option<Vec<std::ops::Range<usize>>> {
        self.block
            .programs()
            .get(program)
            .map(|ops| row_y_input_ranges(ops))
    }
}
