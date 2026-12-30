mod additive;
#[cfg(test)]
mod additive_tests;
pub(super) mod cached;
pub(super) mod concatenate;
mod dependency_candidates;
#[cfg(test)]
mod dependency_candidates_tests;
pub(in crate::refresh) mod producers;
mod reciprocal;
pub(super) mod tensor_affine;

use std::collections::{BTreeMap, BTreeSet};

use super::dependency::{ScalarProgramYDependency, y_load_indices};
use crate::{BinaryOp, LinearOp, StridedOperand, TargetAssignmentShape, UnaryOp};
use producers::{ProgramPrefix, UniqueProgram};

pub(super) fn canonical_assignment_shape_for_output(
    program: &[LinearOp],
    output_offset: usize,
    target_y_index: usize,
) -> Option<TargetAssignmentShape> {
    let (output, store_position) = store_output_registers(program).nth(output_offset)?;
    let prefix = program.get(..store_position)?;
    let producers = UniqueProgram::new(prefix)?;
    let dependencies = ScalarProgramYDependency::new(prefix);
    canonical_assignment_shape(producers.view(), output, target_y_index, &dependencies)
}

fn canonical_assignment_shape(
    prefix: ProgramPrefix<'_>,
    output: u32,
    target_y_index: usize,
    dependencies: &ScalarProgramYDependency<'_>,
) -> Option<TargetAssignmentShape> {
    OutputShapes::new(prefix, output, dependencies).for_target(target_y_index)
}

/// The assignment shapes of one output. Direct, zero, and affine shapes are
/// read off the output's own expression, whatever target is asked about, so
/// they are derived once per output; the remaining kinds are derived per
/// target in the same preference order.
struct OutputShapes<'prefix, 'dependencies> {
    prefix: ProgramPrefix<'prefix>,
    output: u32,
    dependencies: &'dependencies ScalarProgramYDependency<'dependencies>,
    fixed: BTreeMap<usize, TargetAssignmentShape>,
}

impl<'prefix, 'dependencies> OutputShapes<'prefix, 'dependencies> {
    fn new(
        prefix: ProgramPrefix<'prefix>,
        output: u32,
        dependencies: &'dependencies ScalarProgramYDependency<'dependencies>,
    ) -> Self {
        let mut fixed = BTreeMap::new();
        for shape in direct_assignment_shapes(prefix, output, dependencies)
            .into_iter()
            .chain(zero_assignment_shape(prefix, output))
            .chain(affine_assignment_shapes(prefix, output, dependencies))
        {
            fixed.entry(shape.target_y_index()).or_insert(shape);
        }
        Self {
            prefix,
            output,
            dependencies,
            fixed,
        }
    }

    fn for_target(&self, target_y_index: usize) -> Option<TargetAssignmentShape> {
        self.for_target_with(target_y_index, |target| {
            tensor_affine::derive(self.prefix, self.output, target, self.dependencies)
        })
    }

    /// The shape of `target_y_index`, the first of the rules in preference
    /// order that isolates it; `projection` answers exactly as
    /// [`tensor_affine::derive`] on this output.
    fn for_target_with(
        &self,
        target_y_index: usize,
        projection: impl FnOnce(usize) -> Option<tensor_affine::AffineTensorProjection>,
    ) -> Option<TargetAssignmentShape> {
        let (prefix, output, dependencies) = (self.prefix, self.output, self.dependencies);
        self.fixed
            .get(&target_y_index)
            .cloned()
            .or_else(|| additive::derive(prefix, output, target_y_index, dependencies))
            .or_else(|| reciprocal::derive(prefix, output, target_y_index, dependencies))
            .or_else(|| {
                Some(TargetAssignmentShape::TensorAffine {
                    target_y_index,
                    projection: projection(target_y_index)?,
                    expr_eval_len: prefix.len(),
                })
            })
    }

    /// The members of [`assignment_candidates`] some rule can isolate, which
    /// keeps every candidate [`Self::for_target`] answers: the fixed shapes,
    /// the additive and reciprocal candidates, and, past a product step, the
    /// targets of the walked operations with a tensor projection. `None` when
    /// the output's dependencies are unbounded. Each rule's candidates live
    /// beside the rule; `dependency_candidates_tests` checks the result against
    /// the exhaustive inventory.
    fn isolable(
        &self,
        targets: &BTreeSet<usize>,
        walked: &dependency_candidates::Candidates,
        projections: &mut tensor_affine::OperationProjections,
    ) -> Option<BTreeSet<usize>> {
        let additive = additive::candidate_targets(self.output, self.dependencies)?;
        // Membership in `assignment_candidates` for a bounded output, without
        // building the set.
        let candidate = |target: &usize| {
            (additive.contains(*target) && targets.contains(target))
                || (!walked.linear && walked.targets.contains(target))
        };
        let mut isolable: BTreeSet<usize> = self
            .fixed
            .keys()
            .copied()
            .chain(additive.iter())
            .chain(reciprocal::candidate_targets(self.prefix, self.output))
            .filter(candidate)
            .collect();
        if !walked.linear {
            isolable.extend(projections.candidate_targets(
                self.prefix,
                self.output,
                &walked.targets,
                self.dependencies,
            ));
        }
        Some(isolable)
    }
}

/// Every direct shape of `output`, in expression order: the first one found
/// for a target is its direct shape.
fn direct_assignment_shapes(
    prefix: ProgramPrefix<'_>,
    output: u32,
    dependencies: &ScalarProgramYDependency<'_>,
) -> Vec<TargetAssignmentShape> {
    assignment_expression_registers(prefix, output)
        .into_iter()
        .flatten()
        .filter_map(|(target, expression, target_scale)| {
            let load = target_load(prefix, target)?;
            if dependencies.depends_on(expression, load.index) {
                return None;
            }
            Some(TargetAssignmentShape::Direct {
                target_y_index: load.index,
                expr_reg: expression,
                target_scale,
                expr_eval_len: producer_position(prefix, expression)?
                    .checked_add(1)?
                    .max(load.required_eval_len),
            })
        })
        .collect()
}

fn zero_assignment_shape(prefix: ProgramPrefix<'_>, output: u32) -> Option<TargetAssignmentShape> {
    let (register, _) = strip_affine_output_wrappers(prefix, output);
    let load = target_load(prefix, register)?;
    Some(TargetAssignmentShape::Zero {
        target_y_index: load.index,
        expr_eval_len: prefix.len(),
    })
}

/// Derive every assignment isolator owned by one checked scalar program.
///
/// Each output is analyzed only against the operation prefix that reaches its
/// exact store. Programs that reuse a destination register before that store
/// remain executable residual programs but expose no unversioned assignment
/// certificate for that output.
#[must_use]
pub fn derive_target_assignment_shapes(
    program: &[LinearOp],
) -> Vec<(usize, TargetAssignmentShape)> {
    let mut shapes = Vec::new();
    let mut certified = BTreeSet::new();
    // The outputs of one range store share their prefix, so its producers,
    // dependencies, and loaded targets are derived once per store.
    let mut store: Option<PrefixAnalysis<'_>> = None;
    // The candidate walk starts at the output's producing operation, so the
    // lanes of one operation share it.
    let mut walks: BTreeMap<usize, Option<dependency_candidates::Candidates>> = BTreeMap::new();
    let mut projections = tensor_affine::OperationProjections::default();
    for (output_offset, (output, store_position)) in store_output_registers(program).enumerate() {
        let Some(prefix) = program.get(..store_position) else {
            continue;
        };
        if store
            .as_ref()
            .is_none_or(|analysis| analysis.position != store_position)
        {
            walks.clear();
            projections = tensor_affine::OperationProjections::default();
            // A prefix without unique producers exposes no certificate, so its
            // dependencies and targets are never needed.
            store = Some(PrefixAnalysis {
                position: store_position,
                analysis: UniqueProgram::new(prefix).map(|producers| {
                    (
                        producers,
                        ScalarProgramYDependency::new(prefix),
                        y_load_indices(prefix),
                    )
                }),
            });
        }
        let Some(PrefixAnalysis {
            analysis: Some((producers, dependencies, targets)),
            ..
        }) = store.as_ref()
        else {
            continue;
        };
        if !producer_may_certify(producers.view(), output) {
            continue;
        }
        // Scalar shapes isolate a target the output itself depends on; a
        // tensor affine certificate, possible only through a product step,
        // also keeps the targets of the whole operations it walks.
        let walked = producers
            .view()
            .producer_position(output)
            .and_then(|position| {
                walks
                    .entry(position)
                    .or_insert_with(|| dependency_candidates::derive(producers.view(), output))
                    .as_ref()
            });
        let output_shapes = OutputShapes::new(producers.view(), output, dependencies);
        // Only targets some rule can isolate are asked, so the lanes of one
        // operation do not each ask every target of the operation.
        let isolable = walked
            .and_then(|walked| output_shapes.isolable(targets, walked, &mut projections))
            .unwrap_or_else(|| assignment_candidates(output, dependencies, targets, walked));
        for &target in &isolable {
            tensor_affine::hooks::count(tensor_affine::hooks::Work::Asked, 1);
            let Some(shape) = output_shapes.for_target_with(target, |target| {
                projections.derive(producers.view(), output, target, dependencies)
            }) else {
                continue;
            };
            if certified.insert((output_offset, shape.target_y_index())) {
                shapes.push((output_offset, shape));
            }
        }
    }
    shapes
}

fn assignment_candidates(
    output: u32,
    dependencies: &ScalarProgramYDependency<'_>,
    targets: &BTreeSet<usize>,
    walked: Option<&dependency_candidates::Candidates>,
) -> BTreeSet<usize> {
    let Some(walked) = walked else {
        return targets.clone();
    };
    let mut candidates = dependencies.register_dependencies(output).map_or_else(
        || targets.clone(),
        |scalar| {
            scalar
                .iter()
                .filter(|index| targets.contains(index))
                .collect()
        },
    );
    if !walked.linear {
        candidates.extend(walked.targets.iter().copied());
    }
    candidates
}

fn has_assignment_shape(
    prefix: ProgramPrefix<'_>,
    output: u32,
    dependencies: &ScalarProgramYDependency<'_>,
) -> bool {
    if !producer_may_certify(prefix, output) {
        return false;
    }
    let shapes = OutputShapes::new(prefix, output, dependencies);
    if !shapes.fixed.is_empty() {
        return true;
    }
    let walked = dependency_candidates::derive(prefix, output);
    let targets = y_load_indices(prefix.operations());
    assignment_candidates(output, dependencies, &targets, walked.as_ref())
        .into_iter()
        .any(|target| shapes.for_target(target).is_some())
}

/// One store position's prefix analyses, shared by the outputs it stores.
struct PrefixAnalysis<'a> {
    position: usize,
    analysis: Option<(
        UniqueProgram<'a>,
        ScalarProgramYDependency<'a>,
        std::collections::BTreeSet<usize>,
    )>,
}

/// The construction proof that the isolator of `target_y_index` in output
/// `output_offset` of `program` divides by a coefficient bounded away from
/// zero: a unit or literal-scaled target, a nonzero literal coefficient, a
/// nonzero constant sum of weights, or a tensor projection with no product
/// factor. A coefficient computed from run-time values has no proof.
#[must_use]
pub fn isolator_coefficient_proof(
    program: &[LinearOp],
    output_offset: usize,
    target_y_index: usize,
) -> crate::CausalCoefficient {
    use crate::CausalCoefficient;
    let nonzero = |value: f64| value != 0.0 && value.is_finite();
    let Some((_, store_position)) = store_output_registers(program).nth(output_offset) else {
        return CausalCoefficient::Unproven;
    };
    let Some(producers) = program.get(..store_position).and_then(UniqueProgram::new) else {
        return CausalCoefficient::Unproven;
    };
    match canonical_assignment_shape_for_output(program, output_offset, target_y_index) {
        Some(TargetAssignmentShape::Zero { .. }) => CausalCoefficient::Unit,
        Some(TargetAssignmentShape::Direct { target_scale, .. }) if nonzero(target_scale) => {
            CausalCoefficient::Unit
        }
        Some(TargetAssignmentShape::Affine {
            coefficient_reg: None,
            coefficient_scale,
            ..
        }) if nonzero(coefficient_scale) => CausalCoefficient::Literal,
        Some(TargetAssignmentShape::Affine {
            coefficient_reg: Some(register),
            coefficient_scale,
            ..
        }) if nonzero(coefficient_scale)
            && matches!(
                producer(producers.view(), register),
                Some(LinearOp::Const { value, .. }) if nonzero(*value)
            ) =>
        {
            CausalCoefficient::Literal
        }
        Some(TargetAssignmentShape::Additive { coefficient, .. }) if nonzero(coefficient) => {
            CausalCoefficient::Literal
        }
        Some(TargetAssignmentShape::TensorAffine { projection, .. })
            if projection.steps.iter().all(|(_, rule)| {
                !matches!(
                    rule,
                    tensor_affine::ProjectionRule::LeftProduct
                        | tensor_affine::ProjectionRule::RightProduct
                )
            }) =>
        {
            CausalCoefficient::Unit
        }
        _ => CausalCoefficient::Unproven,
    }
}

/// The solver-Y indices output `output_offset` of `program` depends on,
/// derived once for every [`OutputYReads::contains`] query.
#[must_use]
pub fn output_y_reads(program: &[LinearOp], output_offset: usize) -> OutputYReads {
    let Some((output, store_position)) = store_output_registers(program).nth(output_offset) else {
        return OutputYReads::Absent;
    };
    let Some(prefix) = program.get(..store_position) else {
        return OutputYReads::Absent;
    };
    match ScalarProgramYDependency::new(prefix).register_dependencies(output) {
        Some(reads) => OutputYReads::Bounded(reads.into_owned()),
        None => OutputYReads::Unbounded,
    }
}

/// The solver-Y reads of one program output: none for an output the program
/// does not store, an exact set, or every index when the dependency analysis
/// cannot bound the output's register.
#[derive(Clone, Debug)]
pub enum OutputYReads {
    Absent,
    Bounded(crate::IndexIntervals),
    Unbounded,
}

impl OutputYReads {
    #[must_use]
    pub fn contains(&self, y_index: usize) -> bool {
        match self {
            Self::Absent => false,
            Self::Bounded(reads) => reads.contains(y_index),
            Self::Unbounded => true,
        }
    }
}

/// Whether solver-Y `target_y_index` enters output `output_offset` of
/// `program` as an affine term whose coefficient is a literal zero, which no
/// isolator solves for (SPEC_0032).
#[must_use]
pub fn isolates_through_zero_coefficient(
    program: &[LinearOp],
    output_offset: usize,
    target_y_index: usize,
) -> bool {
    let Some((output, store_position)) = store_output_registers(program).nth(output_offset) else {
        return false;
    };
    let Some(producers) = program.get(..store_position).and_then(UniqueProgram::new) else {
        return false;
    };
    let prefix = producers.view();
    let (output, _) = strip_affine_output_wrappers(prefix, output);
    let Some((BinaryOp::Add | BinaryOp::Sub, lhs, rhs)) = binary_operands(prefix, output) else {
        return false;
    };
    [lhs, rhs]
        .into_iter()
        .flat_map(|side| affine_target_terms(prefix, side).into_iter().flatten())
        .any(|(target, coefficient)| {
            target_load(prefix, target).is_some_and(|load| load.index == target_y_index)
                && coefficient.is_some_and(|register| zero_constant(prefix, register))
        })
}

#[must_use]
pub fn derive_target_assignment_shape_for_output(
    program: &[LinearOp],
    output_offset: usize,
    target_y_index: usize,
) -> Option<TargetAssignmentShape> {
    canonical_assignment_shape_for_output(program, output_offset, target_y_index)
}

fn affine_assignment_shapes(
    program: ProgramPrefix<'_>,
    output: u32,
    dependencies: &ScalarProgramYDependency<'_>,
) -> Vec<TargetAssignmentShape> {
    let (output, output_scale) = strip_affine_output_wrappers(program, output);
    let Some((op, lhs, rhs)) = binary_operands(program, output) else {
        return Vec::new();
    };
    let (lhs_scale, rhs_scale) = match op {
        BinaryOp::Add => (output_scale, output_scale),
        BinaryOp::Sub => (output_scale, -output_scale),
        _ => return Vec::new(),
    };
    let mut shapes = Vec::new();
    for (target, coefficient) in affine_target_terms(program, lhs).into_iter().flatten() {
        push_affine_assignment_shape(
            &mut shapes,
            program,
            (target, coefficient, lhs_scale),
            rhs,
            rhs_scale,
            dependencies,
        );
    }
    for (target, coefficient) in affine_target_terms(program, rhs).into_iter().flatten() {
        push_affine_assignment_shape(
            &mut shapes,
            program,
            (target, coefficient, rhs_scale),
            lhs,
            lhs_scale,
            dependencies,
        );
    }
    shapes
}

fn push_affine_assignment_shape(
    shapes: &mut Vec<TargetAssignmentShape>,
    program: ProgramPrefix<'_>,
    target_term: (u32, Option<u32>, f64),
    offset: u32,
    offset_scale: f64,
    dependencies: &ScalarProgramYDependency<'_>,
) {
    let (target, coefficient, coefficient_scale) = target_term;
    let Some(load) = target_load(program, target) else {
        return;
    };
    // A coefficient proven zero at construction isolates nothing: the step
    // would divide by zero at every evaluation (SPEC_0032).
    if coefficient_scale == 0.0
        || coefficient.is_some_and(|register| zero_constant(program, register))
    {
        return;
    }
    let target_y_index = load.index;
    if dependencies.depends_on(offset, target_y_index)
        || coefficient.is_some_and(|register| dependencies.depends_on(register, target_y_index))
    {
        return;
    }
    let coefficient_position = coefficient
        .and_then(|register| producer_position(program, register))
        .unwrap_or(0);
    let Some(offset_position) = producer_position(program, offset) else {
        return;
    };
    let Some(expr_eval_len) = coefficient_position.max(offset_position).checked_add(1) else {
        return;
    };
    let shape = TargetAssignmentShape::Affine {
        target_y_index,
        offset_reg: offset,
        coefficient_reg: coefficient,
        offset_scale,
        coefficient_scale,
        expr_eval_len: expr_eval_len.max(load.required_eval_len),
    };
    if shapes
        .iter()
        .all(|existing| existing.target_y_index() != target_y_index)
    {
        shapes.push(shape);
    }
}

fn affine_target_terms(
    program: ProgramPrefix<'_>,
    register: u32,
) -> [Option<(u32, Option<u32>)>; 2] {
    if target_load_index(program, register).is_some() {
        return [Some((register, None)), None];
    }
    let Some(LinearOp::Binary {
        op: BinaryOp::Mul,
        lhs,
        rhs,
        ..
    }) = producer(program, register)
    else {
        return [None, None];
    };
    match (
        target_load_index(program, *lhs).is_some(),
        target_load_index(program, *rhs).is_some(),
    ) {
        (true, false) => [Some((*lhs, Some(*rhs))), None],
        (false, true) => [Some((*rhs, Some(*lhs))), None],
        (true, true) => [Some((*lhs, Some(*rhs))), Some((*rhs, Some(*lhs)))],
        (false, false) => [None, None],
    }
}

fn strip_affine_output_wrappers(program: ProgramPrefix<'_>, mut register: u32) -> (u32, f64) {
    let mut scale = 1.0;
    loop {
        match producer(program, register) {
            Some(LinearOp::Unary {
                op: UnaryOp::Neg,
                arg,
                ..
            }) => {
                register = *arg;
                scale = -scale;
            }
            Some(LinearOp::Binary {
                op: BinaryOp::Sub,
                lhs,
                rhs,
                ..
            }) if is_zero_literal(program, *lhs) => {
                register = *rhs;
                scale = -scale;
            }
            Some(LinearOp::Binary {
                op: BinaryOp::Sub,
                lhs,
                rhs,
                ..
            }) if is_zero_literal(program, *rhs) => register = *lhs,
            _ => return (register, scale),
        }
    }
}

fn is_zero_literal(program: ProgramPrefix<'_>, register: u32) -> bool {
    matches!(
        producer(program, register),
        Some(LinearOp::Const { value: 0.0, .. })
    )
}

pub(super) fn non_causal_assignment_operation(operation: &LinearOp) -> bool {
    matches!(
        operation,
        LinearOp::LoadSeed { .. }
            | LinearOp::LoadIndexedSeed { .. }
            | LinearOp::RandomInitialState { .. }
            | LinearOp::RandomResult { .. }
            | LinearOp::RandomState { .. }
            | LinearOp::ImpureRandomInit { .. }
            | LinearOp::ImpureRandom { .. }
            | LinearOp::ImpureRandomInteger { .. }
    )
}

fn store_output_registers(program: &[LinearOp]) -> impl Iterator<Item = (u32, usize)> + '_ {
    program
        .iter()
        .enumerate()
        .flat_map(|(position, operation)| {
            let (start, count, stride) = match *operation {
                LinearOp::StoreOutput { src } => (src, 1, 0),
                LinearOp::StoreOutputRange {
                    start,
                    count,
                    stride,
                } => (start, count, stride),
                _ => (0, 0, 0),
            };
            (0..count).filter_map(move |offset| {
                u32::try_from(offset.checked_mul(stride)?)
                    .ok()
                    .and_then(|offset| start.checked_add(offset))
                    .map(|register| (register, position))
            })
        })
}

fn assignment_expression_registers(
    program: ProgramPrefix<'_>,
    output: u32,
) -> [Option<(u32, u32, f64)>; 2] {
    match producer(program, output) {
        Some(LinearOp::Binary {
            op: BinaryOp::Sub,
            lhs,
            rhs,
            ..
        }) => subtraction_assignment_registers(program, *lhs, *rhs, 1.0),
        Some(LinearOp::Unary {
            op: UnaryOp::Neg,
            arg,
            ..
        }) => match producer(program, *arg) {
            Some(LinearOp::Binary {
                op: BinaryOp::Sub,
                lhs,
                rhs,
                ..
            }) => subtraction_assignment_registers(program, *lhs, *rhs, -1.0),
            _ => [None, None],
        },
        Some(LinearOp::TensorBinary {
            dst_start,
            op: BinaryOp::Sub,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes,
        }) => tensor_binary_operands(
            output,
            *dst_start,
            (
                StridedOperand {
                    start: *lhs_start,
                    stride: *lhs_stride,
                },
                StridedOperand {
                    start: *rhs_start,
                    stride: *rhs_stride,
                },
            ),
            *count,
            *lanes,
        )
        .map_or([None, None], |(lhs, rhs)| {
            subtraction_assignment_registers(program, lhs, rhs, 1.0)
        }),
        _ => [None, None],
    }
}

fn binary_operands(program: ProgramPrefix<'_>, output: u32) -> Option<(BinaryOp, u32, u32)> {
    match *producer(program, output)? {
        LinearOp::Binary { op, lhs, rhs, .. } => Some((op, lhs, rhs)),
        LinearOp::TensorBinary {
            dst_start,
            op,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes,
        } => {
            let (lhs, rhs) = tensor_binary_operands(
                output,
                dst_start,
                (
                    StridedOperand {
                        start: lhs_start,
                        stride: lhs_stride,
                    },
                    StridedOperand {
                        start: rhs_start,
                        stride: rhs_stride,
                    },
                ),
                count,
                lanes,
            )?;
            Some((op, lhs, rhs))
        }
        _ => None,
    }
}

fn tensor_binary_operands(
    output: u32,
    destination_start: u32,
    operands: (StridedOperand, StridedOperand),
    count: usize,
    lanes: usize,
) -> Option<(u32, u32)> {
    let (lhs, rhs) = operands;
    let offset = output.checked_sub(destination_start)? as usize;
    if lanes == 0 || offset >= count.checked_mul(lanes)? || !offset.is_multiple_of(lanes) {
        return None;
    }
    let element = offset / lanes;
    let lhs_offset = element.checked_mul(lhs.stride)?.checked_mul(lanes)?;
    let rhs_offset = element.checked_mul(rhs.stride)?.checked_mul(lanes)?;
    Some((
        lhs.start.checked_add(u32::try_from(lhs_offset).ok()?)?,
        rhs.start.checked_add(u32::try_from(rhs_offset).ok()?)?,
    ))
}

fn subtraction_assignment_registers(
    program: ProgramPrefix<'_>,
    lhs: u32,
    rhs: u32,
    scale: f64,
) -> [Option<(u32, u32, f64)>; 2] {
    [
        target_load_index(program, lhs).map(|_| (lhs, rhs, scale)),
        target_load_index(program, rhs).map(|_| (rhs, lhs, -scale)),
    ]
}

pub(super) fn target_load_index(program: ProgramPrefix<'_>, register: u32) -> Option<usize> {
    target_load(program, register).map(|load| load.index)
}

struct TargetLoad {
    index: usize,
    required_eval_len: usize,
}

fn target_load(mut program: ProgramPrefix<'_>, mut register: u32) -> Option<TargetLoad> {
    let mut required_eval_len = 0;
    loop {
        let position = producer_position(program, register)?;
        match program.operation(position)? {
            LinearOp::LoadY { index, .. } => {
                return Some(TargetLoad {
                    index: *index,
                    required_eval_len,
                });
            }
            LinearOp::TensorLoad {
                dst_start,
                input: crate::TensorInputKind::Y,
                input_start,
                count,
                lanes,
                ..
            } => {
                let offset = register.checked_sub(*dst_start)? as usize;
                if *lanes == 0
                    || offset >= count.checked_mul(*lanes)?
                    || !offset.is_multiple_of(*lanes)
                {
                    return None;
                }
                return Some(TargetLoad {
                    index: input_start.checked_add(offset / lanes)?,
                    required_eval_len,
                });
            }
            LinearOp::Move { src, .. } => register = *src,
            LinearOp::TensorConcatenate { .. } => {
                register = concatenate::source_register(program, register)?
            }
            operation => {
                register = projected_input_register(operation, register)?;
                required_eval_len = required_eval_len.max(position.checked_add(1)?);
            }
        }
        program = program.before(position)?;
    }
}

fn projected_input_register(operation: &LinearOp, register: u32) -> Option<u32> {
    let (starts, projection) = match operation {
        LinearOp::PureCall {
            dst_start,
            input_starts,
            site,
        } => (
            input_starts,
            site.projected_input_coordinate(register.checked_sub(*dst_start)? as usize)?,
        ),
        LinearOp::PureCallDirectional {
            dst_start,
            input_starts,
            site,
        } => (
            input_starts,
            site.projected_input_coordinate(register.checked_sub(*dst_start)? as usize)?,
        ),
        _ => return None,
    };
    starts
        .get(projection.0)?
        .checked_add(u32::try_from(projection.1).ok()?)
}

fn zero_constant(program: ProgramPrefix<'_>, register: u32) -> bool {
    matches!(producer(program, register), Some(LinearOp::Const { value, .. }) if *value == 0.0)
}

fn producer(program: ProgramPrefix<'_>, register: u32) -> Option<&LinearOp> {
    program.operation(program.producer_position(register)?)
}

fn producer_position(program: ProgramPrefix<'_>, register: u32) -> Option<usize> {
    program.producer_position(register)
}

/// Whether some assignment shape can start from the operation producing
/// `output`. Every derivation above begins at that producer: a target load
/// chain (`LoadY`, a Y `TensorLoad`, `Move`, or a pure call's projected input),
/// an affine or additive wrapper (`Unary`, `Binary`, `TensorBinary`), or a
/// tensor projection step, which needs a projection operation or a target
/// load. Any other producer (a fold, a conditional, a call without a projected
/// input) gives no shape for any target, so its targets are never tried.
fn producer_may_certify(prefix: ProgramPrefix<'_>, output: u32) -> bool {
    producer(prefix, output).is_some_and(|operation| {
        matches!(
            operation,
            LinearOp::LoadY { .. }
                | LinearOp::TensorLoad { .. }
                | LinearOp::Move { .. }
                | LinearOp::TensorConcatenate { .. }
                | LinearOp::Unary { .. }
                | LinearOp::Binary { .. }
                | LinearOp::TensorBinary { .. }
                | LinearOp::PureCall { .. }
                | LinearOp::PureCallDirectional { .. }
        ) || tensor_affine::operation::ProjectionOperation::new(operation).is_some()
    })
}
