use super::*;
use crate::SolveRuntimeTensorOperation;
use rumoca_core::AffineForm;

pub(super) fn derive(
    body: &TypedProgram,
    operation: &SolveOperation,
    registers: &mut [Vec<SolveCallDependency>],
    provenance: Span,
) -> Result<(), SolveProgramConstructionError> {
    let mut outputs = Vec::new();
    operation.visit_output_registers(|output| outputs.push(output));
    // The fallback for regions with mutable state deliberately retains the
    // prior whole-leaf policy. Pure regions are handled by regions.rs.
    if matches!(
        operation,
        SolveOperation::Conditional { .. } | SolveOperation::Fold { .. }
    ) {
        let mut dependencies = Dependencies::default();
        operation.visit_input_registers(|input| {
            for source in &registers[input.index()] {
                dependencies.insert(source.widened());
            }
        });
        let dependencies = dependencies.finish();
        for output in outputs {
            registers[output.index()] = dependencies.clone();
        }
        return Ok(());
    }
    for output in outputs {
        let mut dependencies = Dependencies::default();
        for (input, access) in input_accesses(body, operation, output) {
            for source in &registers[input.index()] {
                let dependency = match &access {
                    Some(access) => source.remap_may_depend(access, provenance)?,
                    None => source.widened(),
                };
                dependencies.insert(dependency);
            }
        }
        registers[output.index()] = dependencies.finish();
    }
    Ok(())
}

fn input_accesses(
    body: &TypedProgram,
    operation: &SolveOperation,
    output: SolveRegisterId,
) -> Vec<(SolveRegisterId, Option<Coordinates>)> {
    if let OperationAccess::Matrix { lhs, rhs } = operation_access(operation) {
        let [left, right] = matrix_accesses(
            body.register_types()[lhs.index()].dimensions(),
            body.register_types()[rhs.index()].dimensions(),
        );
        return vec![(lhs, Some(left)), (rhs, Some(right))];
    }
    let mut inputs = Vec::new();
    operation.visit_input_registers(|input| {
        inputs.push((input, access(body, operation, output, input)));
    });
    inputs
}

#[derive(Clone, Default)]
pub(super) struct RuntimeTensorDependencies {
    shape: Vec<SolveCallDependency>,
    element: Vec<SolveCallDependency>,
}

pub(super) fn derive_runtime_tensor(
    operation: &SolveRuntimeTensorOperation,
    registers: &mut [Vec<SolveCallDependency>],
    tensors: &mut Vec<RuntimeTensorDependencies>,
    provenance: Span,
) -> Result<(), SolveProgramConstructionError> {
    let projected_indices;
    let (destination, tensor, indices, reads_values): (_, _, &[_], _) = match operation {
        SolveRuntimeTensorOperation::Fill {
            element, lengths, ..
        } => {
            let shape = whole_dependencies(lengths.iter().flat_map(|r| &registers[r.index()]));
            let element = whole_dependencies(&registers[element.index()]);
            tensors.push(RuntimeTensorDependencies { shape, element });
            return Ok(());
        }
        SolveRuntimeTensorOperation::Constrain { tensor, .. } => {
            let dependencies = tensors
                .get(tensor.index())
                .ok_or(SolveProgramConstructionError::UnknownRegister { provenance })?;
            tensors.push(dependencies.clone());
            return Ok(());
        }
        SolveRuntimeTensorOperation::Size {
            destination,
            tensor,
            axis,
        } => (*destination, *tensor, std::slice::from_ref(axis), false),
        SolveRuntimeTensorOperation::Sum {
            destination,
            tensor,
        } => (*destination, *tensor, &[], true),
        SolveRuntimeTensorOperation::Index {
            destination,
            tensor,
            indices,
        } => (*destination, *tensor, indices, true),
        SolveRuntimeTensorOperation::ProjectView {
            destination,
            tensor,
            axes,
            ..
        } => {
            projected_indices = axes
                .iter()
                .filter_map(|axis| axis.index_register())
                .collect::<Vec<_>>();
            (*destination, *tensor, &projected_indices, true)
        }
        SolveRuntimeTensorOperation::UpdateElement {
            tensor,
            indices,
            element,
            ..
        } => {
            let source = tensors
                .get(tensor.index())
                .ok_or(SolveProgramConstructionError::UnknownRegister { provenance })?;
            let coordinates = indices.iter().flat_map(|index| &registers[index.index()]);
            let element = whole_dependencies(
                source
                    .element
                    .iter()
                    .chain(coordinates)
                    .chain(&registers[element.index()]),
            );
            tensors.push(RuntimeTensorDependencies {
                shape: source.shape.clone(),
                element,
            });
            return Ok(());
        }
        SolveRuntimeTensorOperation::Publish { .. } => return Ok(()),
    };
    let dependencies = tensors
        .get(tensor.index())
        .ok_or(SolveProgramConstructionError::UnknownRegister { provenance })?;
    let selected_values = if reads_values {
        dependencies.element.as_slice()
    } else {
        &[]
    };
    let indices = indices.iter().flat_map(|index| &registers[index.index()]);
    registers[destination.index()] = whole_dependencies(
        dependencies
            .shape
            .iter()
            .chain(selected_values)
            .chain(indices),
    );
    Ok(())
}

/// Runtime argument dependencies are widened over all results. Fixed arguments
/// retain the callee's per-output summary for fixed results.
pub(super) fn derive_runtime_call(
    (arguments, runtime_arguments): (&[SolveRegisterId], &[crate::SolveRuntimeTensorId]),
    (destinations, runtime_destinations): (&[SolveRegisterId], &[crate::SolveRuntimeTensorId]),
    registers: &mut [Vec<SolveCallDependency>],
    tensors: &mut Vec<RuntimeTensorDependencies>,
) {
    if runtime_arguments.is_empty() && runtime_destinations.is_empty() {
        return;
    }
    let runtime_sources = whole_dependencies(runtime_arguments.iter().flat_map(|argument| {
        let source = &tensors[argument.index()];
        source.shape.iter().chain(&source.element)
    }));
    let every_argument = whole_dependencies(
        arguments
            .iter()
            .flat_map(|arg| &registers[arg.index()])
            .chain(&runtime_sources),
    );
    if !runtime_sources.is_empty() {
        for destination in destinations {
            let dependencies = &mut registers[destination.index()];
            *dependencies = whole_dependencies(dependencies.iter().chain(&runtime_sources));
        }
    }
    tensors.extend(
        runtime_destinations
            .iter()
            .map(|_| RuntimeTensorDependencies {
                shape: every_argument.clone(),
                element: Vec::new(),
            }),
    );
}

fn whole_dependencies<'a>(
    dependencies: impl IntoIterator<Item = &'a SolveCallDependency>,
) -> Vec<SolveCallDependency> {
    let mut whole = Dependencies::default();
    for dependency in dependencies {
        whole.insert(dependency.widened());
    }
    whole.finish()
}

/// One access policy supplies both per-output coordinate projection and the
/// shared whole-input union. Region results retain their conservative rule.
enum OperationAccess<'operation> {
    Whole,
    Pointwise,
    Transpose,
    Element(&'operation [u32]),
    Slice(&'operation [u32]),
    Matrix {
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
    },
}

fn operation_access(operation: &SolveOperation) -> OperationAccess<'_> {
    match operation {
        SolveOperation::Unary { .. }
        | SolveOperation::Convert { .. }
        | SolveOperation::Binary { .. }
        | SolveOperation::Compare { .. }
        | SolveOperation::Select { .. }
        | SolveOperation::Scale { .. }
        | SolveOperation::BroadcastBinary { .. }
        | SolveOperation::Fill { .. } => OperationAccess::Pointwise,
        SolveOperation::Transpose { .. } => OperationAccess::Transpose,
        SolveOperation::ProjectElement { indices, .. } => OperationAccess::Element(indices),
        SolveOperation::ProjectSlice { origin, .. } => OperationAccess::Slice(origin),
        SolveOperation::MatrixMultiply { lhs, rhs, .. } => OperationAccess::Matrix {
            lhs: *lhs,
            rhs: *rhs,
        },
        _ => OperationAccess::Whole,
    }
}

pub(super) fn access(
    body: &TypedProgram,
    operation: &SolveOperation,
    output: SolveRegisterId,
    input: SolveRegisterId,
) -> Option<Coordinates> {
    let output_dimensions = body.register_types()[output.index()].dimensions();
    let input_dimensions = body.register_types()[input.index()].dimensions();
    let rank = output_dimensions.len();
    match operation_access(operation) {
        OperationAccess::Pointwise => pointwise_access(output_dimensions, input_dimensions),
        OperationAccess::Transpose => {
            let mut axes: Vec<_> = (0..rank)
                .map(|axis| AffineForm::unit_binder(axis, rank))
                .collect();
            axes.swap(0, 1);
            Some(Coordinates::access(rank, &[], axes))
        }
        OperationAccess::Element(indices) => Some(Coordinates::access(
            0,
            &[],
            indices
                .iter()
                .map(|&index| AffineForm::constant(i64::from(index), 0))
                .collect(),
        )),
        OperationAccess::Slice(origin) => Some(Coordinates::access(
            rank,
            &[],
            origin
                .iter()
                .enumerate()
                .map(|(axis, &start)| {
                    let mut form = AffineForm::unit_binder(axis, rank);
                    form.constant = i64::from(start);
                    form
                })
                .collect(),
        )),
        // The closed operand visitor supplies a conservative whole-input rule
        // for reductions, assembly, dynamic indexing, updates, and regions.
        OperationAccess::Whole => Some(whole_access(rank, input_dimensions)),
        OperationAccess::Matrix { .. } => None,
    }
}

fn pointwise_access(output: &[u32], input: &[u32]) -> Option<Coordinates> {
    if output == input {
        return Some(Coordinates::identity(output.len()));
    }
    input
        .is_empty()
        .then(|| Coordinates::access(output.len(), &[], Vec::new()))
}

fn matrix_accesses(lhs: &[u32], rhs: &[u32]) -> [Coordinates; 2] {
    // Typed matrix construction admits exactly these four MLS products.
    let row_rank = usize::from(lhs.len() == 2);
    let output_rank = row_rank + usize::from(rhs.len() == 2);
    let free_axis = output_rank;
    let inner = lhs[lhs.len() - 1];
    let left = (0..row_rank).chain([free_axis]);
    let right = std::iter::once(free_axis).chain(row_rank..output_rank);
    [left.collect::<Vec<_>>(), right.collect()].map(|axes| {
        Coordinates::access(
            output_rank,
            &[inner],
            axes.into_iter()
                .map(|axis| AffineForm::unit_binder(axis, output_rank + 1))
                .collect(),
        )
    })
}

/// Consume every coordinate of an intermediate value without broadening the
/// original input coordinates from which that intermediate was constructed.
pub(super) fn whole_access(output_rank: usize, input: &[u32]) -> Coordinates {
    Coordinates::access(
        output_rank,
        input,
        (0..input.len())
            .map(|axis| AffineForm::unit_binder(output_rank + axis, output_rank + input.len()))
            .collect(),
    )
}
