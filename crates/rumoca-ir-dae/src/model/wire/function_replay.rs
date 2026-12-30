mod scoped_branches;

use super::*;
use scoped_branches::{BranchReplayFrame, ConditionalReplayFrame};
use serde::Serialize;
use serde::ser::SerializeSeq;

pub(super) struct FunctionArenaOutput<'storage> {
    functions: &'storage [FunctionEntry],
    folds: &'storage [FunctionFoldEntry],
}

impl<'storage> FunctionArenaOutput<'storage> {
    pub(super) const fn new(
        functions: &'storage [FunctionEntry],
        folds: &'storage [FunctionFoldEntry],
    ) -> Self {
        Self { functions, folds }
    }
}

impl Serialize for FunctionArenaOutput<'_> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        let mut sequence = serializer.serialize_seq(Some(self.functions.len()))?;
        for function in self.functions {
            let output = function_output(function, self.folds);
            sequence.serialize_element(&output)?;
        }
        sequence.end()
    }
}

fn function_output<'storage>(
    function: &'storage FunctionEntry,
    folds: &[FunctionFoldEntry],
) -> FunctionEntryWire<&'storage rumoca_core::VarName> {
    let output_count = function.output_values.len();
    let (outputs, locals) = function.values.split_at(output_count);
    let definition = function
        .definition
        .as_ref()
        .expect("finalized function has a body");
    let (statements, external) = match definition {
        FunctionBodyEntry::Modelica(body) => {
            (project_statements(function, folds, &body.statements), None)
        }
        FunctionBodyEntry::External(body) => (
            Vec::new(),
            Some(ExternalBodyInput {
                purity: body.purity,
                language: body.language,
                symbol: &body.symbol,
                arguments: body.arguments.clone(),
                result: body.result,
                result_enumeration: body.result_enumeration.clone(),
                linkage: body.linkage.clone(),
            }),
        ),
    };
    FunctionEntryWire {
        construction_start: function.construction_start,
        construction_end: function.construction_end,
        name: &function.name,
        parameters: function
            .parameter_values
            .iter()
            .map(|value| FunctionNamedValueWire {
                name: &value.name,
                value_type: value.value_type,
                declaration: value.declaration,
            })
            .collect(),
        outputs: named_values(outputs),
        locals: named_values(locals),
        statements,
        external,
        derivatives: function
            .derivatives
            .iter()
            .map(|derivative| FunctionDerivativeWire {
                target: derivative.target,
                inputs: derivative.inputs.clone(),
                previous: derivative.previous,
                priority: derivative.priority,
                provenance: derivative.provenance,
            })
            .collect(),
        inline: function.inline,
        absent_parameters: function.absent_parameters.clone(),
        declaration: function.declaration,
    }
}

fn reconstruct_available_derivatives<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    links: &mut [Vec<FunctionDerivativeId<'dae>>],
) -> Result<(), DaeConstructionError> {
    loop {
        let mut added = 0;
        for (function, entries) in wire.functions.iter().take(ids.functions.len()).enumerate() {
            added +=
                reconstruct_function_derivatives(dae, ids, links, function, &entries.derivatives)?;
        }
        if added == 0 {
            return Ok(());
        }
    }
}

fn reconstruct_function_derivatives<'dae>(
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    links: &mut [Vec<FunctionDerivativeId<'dae>>],
    function: usize,
    entries: &[FunctionDerivativeWire],
) -> Result<usize, DaeConstructionError> {
    let before = links[function].len();
    while let Some(entry) = entries.get(links[function].len()) {
        let Some(link) = reconstruct_derivative(dae, ids, links, function, entry)? else {
            break;
        };
        links[function].push(link);
    }
    Ok(links[function].len() - before)
}

fn reconstruct_derivative<'dae>(
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    links: &[Vec<FunctionDerivativeId<'dae>>],
    function: usize,
    entry: &FunctionDerivativeWire,
) -> Result<Option<FunctionDerivativeId<'dae>>, DaeConstructionError> {
    if entry.target as usize >= ids.functions.len() {
        return Ok(None);
    }
    let target = mapped(
        &ids.functions,
        entry.target,
        "derivative function",
        entry.provenance,
    )?;
    let previous = match entry.previous {
        Some((owner, ordinal)) => {
            let Some(previous) = links
                .get(owner as usize)
                .and_then(|links| links.get(ordinal as usize))
            else {
                return Ok(None);
            };
            Some(*previous)
        }
        None => None,
    };
    dae.functions(|functions| match previous {
        Some(previous) => functions.next_derivative(
            ids.functions[function],
            previous,
            target,
            entry.inputs.iter().copied(),
            entry.priority,
            entry.provenance,
        ),
        None => functions.first_derivative(
            ids.functions[function],
            target,
            entry.inputs.iter().copied(),
            entry.priority,
            entry.provenance,
        ),
    })
    .map(Some)
}

fn named_values(
    values: &[FunctionValueEntry],
) -> Vec<FunctionNamedValueWire<&rumoca_core::VarName>> {
    values
        .iter()
        .map(|value| FunctionNamedValueWire {
            name: &value.name,
            value_type: value.value_type,
            declaration: value.declaration,
        })
        .collect()
}

fn project_statements(
    function: &FunctionEntry,
    folds: &[FunctionFoldEntry],
    statements: &[FunctionStatementWire],
) -> Vec<FunctionStatementInput> {
    statements
        .iter()
        .map(|statement| match statement {
            FunctionStatementWire::RequireAssigned {
                target,
                definition,
                carried,
                ..
            } => FunctionStatementInput::RequireAssigned {
                target: *target,
                carried: *carried,
                provenance: function.definitions[*definition as usize].provenance,
            },
            FunctionStatementWire::ScopedConditional { owner } => {
                project_scoped_conditional(function, folds, *owner)
            }
            FunctionStatementWire::Assignment { definition } => {
                let definition = &function.definitions[*definition as usize];
                FunctionStatementInput::Assignment {
                    target: definition.target,
                    rhs: definition.rhs,
                    provenance: definition.provenance,
                }
            }
            FunctionStatementWire::AssignmentGroup { definitions } => {
                FunctionStatementInput::AssignmentGroup {
                    assignments: definitions
                        .iter()
                        .map(|definition| {
                            let definition = &function.definitions[*definition as usize];
                            FunctionAssignmentInput {
                                target: definition.target,
                                rhs: definition.rhs,
                                provenance: definition.provenance,
                            }
                        })
                        .collect(),
                }
            }
            FunctionStatementWire::Procedure {
                function,
                arguments,
                provenance,
            } => FunctionStatementInput::Procedure {
                function: *function,
                arguments: arguments.clone(),
                provenance: *provenance,
            },
            FunctionStatementWire::Assertion {
                condition,
                message,
                level,
                provenance,
            } => FunctionStatementInput::Assertion {
                condition: *condition,
                message: *message,
                level: *level,
                provenance: *provenance,
            },
            FunctionStatementWire::For {
                fold: fold_ordinal,
                statements,
                provenance,
            } => {
                let fold = &folds[function.folds[*fold_ordinal as usize] as usize];
                FunctionStatementInput::For {
                    domain: fold.domain,
                    targets: fold.targets.clone(),
                    iteration_locals: fold.iteration_locals.clone(),
                    continuation: fold.continuation,
                    statements: project_statements(function, folds, statements),
                    begin_provenance: fold.provenance,
                    finish_provenance: *provenance,
                }
            }
        })
        .collect()
}

fn project_scoped_conditional(
    function: &FunctionEntry,
    folds: &[FunctionFoldEntry],
    owner: u32,
) -> FunctionStatementInput {
    let conditional = &function.conditionals[owner as usize];
    let project = |ordinal: u32| {
        let branch = &function.branches[ordinal as usize];
        FunctionBranchInput {
            expressions: branch.expressions.clone(),
            statements: project_statements(function, folds, &branch.statements),
            provenance: branch.declaration,
        }
    };
    FunctionStatementInput::Conditional {
        conditions: conditional.conditions.clone(),
        branches: conditional.branches.iter().copied().map(project).collect(),
        fallback: project(conditional.fallback),
        provenance: conditional.declaration,
    }
}

pub(super) fn reconstruct<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
) -> Result<(), DaeConstructionError> {
    let mut links = vec![Vec::new(); wire.functions.len()];
    for component in function_graph::function_components(wire)? {
        while ids.expressions.len() < component.construction_start {
            if !super::reconstruct_next_expression(wire, dae, ids)? {
                return Err(malformed("function construction prefix"));
            }
        }
        if ids.expressions.len() != component.construction_start {
            return Err(malformed("function construction boundary"));
        }
        if component.recursive {
            reconstruct_recursive_component(
                wire,
                dae,
                ids,
                &component.functions,
                component.expression_end,
            )?;
        } else {
            reconstruct_acyclic_function(
                wire,
                dae,
                ids,
                component.functions[0],
                component.expression_end,
            )?;
        }
        reconstruct_available_derivatives(wire, dae, ids, &mut links)?;
    }
    if links
        .iter()
        .zip(&wire.functions)
        .any(|(links, function)| links.len() != function.derivatives.len())
    {
        return Err(malformed("function derivative predecessor or target"));
    }
    while ids.next_wire_expression < wire.expressions.nodes.len() {
        let expression = wire_expression(wire, ids.next_wire_expression)?;
        match expression.node {
            ExprNodeWire::FunctionValue { .. }
            | ExprNodeWire::FunctionFoldParameter { .. }
            | ExprNodeWire::FunctionFoldOutput { .. }
            | ExprNodeWire::FunctionConditionalOutput { .. } => {
                return Err(malformed("expressions.nodes.function_scope"));
            }
            _ => {
                if !super::reconstruct_next_expression(wire, dae, ids)? {
                    return Err(malformed("expressions.nodes"));
                }
            }
        }
    }
    expect_expression_arena_consumed(wire, dae, ids)
}

fn reconstruct_acyclic_function<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    function_index: usize,
    expression_end: usize,
) -> Result<(), DaeConstructionError> {
    let signature = function_signature(wire, ids, function_index)?;
    let (function, ()) = dae.function(signature, |dae, reservation| {
        expect_ordinal(
            "function",
            function_index,
            reservation.function().index(),
            wire.functions[function_index].declaration,
        )?;
        ids.functions.push(reservation.function());
        reconstruct_function_values(
            &wire.functions[function_index],
            dae,
            &ids.types,
            &reservation,
        )?;
        replay_component(wire, dae, ids, vec![reservation], expression_end)
    })?;
    expect_ordinal(
        "function",
        function_index,
        function.index(),
        wire.functions[function_index].declaration,
    )
}

fn reconstruct_recursive_component<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    function_indices: &[usize],
    expression_end: usize,
) -> Result<(), DaeConstructionError> {
    let mut signatures = function_indices
        .iter()
        .map(|&index| function_signature(wire, ids, index))
        .collect::<Result<Vec<_>, _>>()?
        .into_iter();
    let first = signatures
        .next()
        .expect("wire function components are nonempty");
    dae.recursive_functions(first, signatures, |dae, reservations| {
        for (&index, reservation) in function_indices.iter().zip(&reservations) {
            expect_ordinal(
                "function",
                index,
                reservation.function().index(),
                wire.functions[index].declaration,
            )?;
            ids.functions.push(reservation.function());
        }
        for (&index, reservation) in function_indices.iter().zip(&reservations) {
            reconstruct_function_values(&wire.functions[index], dae, &ids.types, reservation)?;
        }
        replay_component(wire, dae, ids, reservations, expression_end)
    })?;
    Ok(())
}

fn function_signature<'dae>(
    wire: &StorageWire,
    ids: &WireIds<'dae>,
    index: usize,
) -> Result<FunctionSignature<'dae>, DaeConstructionError> {
    let function = &wire.functions[index];
    Ok(FunctionSignature::new(
        function.name.clone(),
        map_function_value_types(&ids.types, &function.parameters)?,
        map_function_value_types(&ids.types, &function.outputs)?,
        function.declaration,
    )
    .with_inline(function.inline)
    .with_absent_parameters(function.absent_parameters.iter().copied()))
}

fn replay_component<'group, 'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    reservations: Vec<FunctionReservation<'group, 'dae>>,
    expression_end: usize,
) -> Result<(), DaeConstructionError> {
    let mut functions = begin_functions(wire, dae, reservations)?;
    while ids.expressions.len() < expression_end {
        for function in &mut functions {
            advance_branch_boundaries(wire, dae, ids, function)?;
        }
        if wire
            .expressions
            .model_contexts
            .get(ids.next_wire_expression)
            != Some(&None)
            || ids
                .model_conditional_closes
                .contains_key(&(ids.expressions.len() as u32))
        {
            return Err(malformed("function global construction scope"));
        }
        let expression = wire_expression(wire, ids.next_wire_expression)?;
        match expression.node {
            ExprNodeWire::FunctionValue {
                function,
                value,
                definition_ordinal,
            } => replay_read(
                wire,
                dae,
                ids,
                &mut functions,
                (*function, *value, *definition_ordinal),
            )?,
            ExprNodeWire::FunctionFoldParameter { function } => {
                replay_loop_entry(wire, dae, ids, &mut functions, *function)?;
            }
            ExprNodeWire::FunctionFoldOutput { function } => {
                replay_loop_exit(wire, dae, ids, &mut functions, *function)?;
            }
            ExprNodeWire::FunctionConditionalOutput { function } => {
                replay_conditional_output(
                    wire,
                    dae,
                    ids,
                    &mut functions,
                    *function,
                    expression.provenance,
                )?;
            }
            ExprNodeWire::RuntimeQuotientOwner {
                kind: QuotientOwnerKindWire::Function { function },
                builtin,
                lhs,
                rhs,
            } => {
                replay_function_quotient(
                    dae,
                    ids,
                    &mut functions,
                    (*function, *builtin, *lhs, *rhs),
                    expression.provenance,
                )?;
            }
            _ => {
                if !super::reconstruct_next_expression(wire, dae, ids)? {
                    return Err(malformed("expressions.nodes"));
                }
            }
        }
    }
    finish_functions(wire, dae, ids, functions)
}

struct FunctionReplay<'wire, 'group, 'dae> {
    function_index: usize,
    operations: Vec<ReplayOp<'wire>>,
    next_operation: usize,
    branch_boundaries: Vec<(usize, u32)>,
    capability: Option<ReplayCapability<'group, 'dae>>,
    branches: Vec<BranchReplayFrame<'dae>>,
    conditionals: Vec<ConditionalReplayFrame<'wire, 'dae>>,
}

enum ReplayCapability<'group, 'dae> {
    Body(FunctionBody<'dae>),
    Fold(FunctionLoop<'dae>),
    /// An MLS §12.9 external body keeps its reservation until its checked
    /// interface replays; it never opens a Modelica body build state.
    External(FunctionReservation<'group, 'dae>),
}

#[derive(Clone, Copy)]
enum ReplayOp<'wire> {
    RequireAssigned {
        target: u32,
        carried: bool,
        provenance: DaeProvenance,
    },
    BeginConditional {
        conditions: &'wire [u32],
        branch_count: usize,
        provenance: DaeProvenance,
    },
    BeginBranch {
        expression: u32,
        provenance: DaeProvenance,
    },
    EndBranch {
        expression: u32,
    },
    EndConditional,
    Assign(AssignmentInput),
    AssignGroup(AssignmentGroupInput<'wire>),
    Procedure {
        function: u32,
        arguments: &'wire [u32],
        provenance: DaeProvenance,
    },
    Assert(AssertionInput),
    BeginFold(FoldInput<'wire>),
    Continue(ContinuationInput),
    EndFold(FoldEnd),
}

#[derive(Clone, Copy)]
struct AssignmentGroupInput<'wire> {
    assignments: &'wire [FunctionAssignmentInput],
}

#[derive(Clone, Copy)]
struct AssignmentInput {
    target: u32,
    rhs: u32,
    provenance: DaeProvenance,
}

#[derive(Clone, Copy)]
struct AssertionInput {
    condition: u32,
    message: u32,
    level: crate::AssertionLevel,
    provenance: DaeProvenance,
}

#[derive(Clone, Copy)]
struct FoldInput<'wire> {
    domain: u32,
    targets: &'wire [u32],
    iteration_locals: &'wire [u32],
    continuation: Option<u32>,
    provenance: DaeProvenance,
}

#[derive(Clone, Copy)]
struct ContinuationInput {
    condition: u32,
    provenance: DaeProvenance,
}

#[derive(Clone, Copy)]
struct FoldEnd {
    target_count: usize,
    provenance: DaeProvenance,
}

fn begin_functions<'wire, 'group, 'dae>(
    wire: &'wire StorageWire,
    dae: &mut DaeConstruction<'dae>,
    reservations: Vec<FunctionReservation<'group, 'dae>>,
) -> Result<Vec<FunctionReplay<'wire, 'group, 'dae>>, DaeConstructionError> {
    reservations
        .into_iter()
        .map(|reservation| {
            let function_index = reservation.function().index() as usize;
            let function = function_wire(
                wire,
                function_index,
                function_declaration(wire, function_index),
            )?;
            if function.external.is_some() {
                if !function.statements.is_empty() {
                    return Err(malformed("functions.external"));
                }
                return Ok(FunctionReplay {
                    function_index,
                    operations: Vec::new(),
                    next_operation: 0,
                    branch_boundaries: Vec::new(),
                    capability: Some(ReplayCapability::External(reservation)),
                    branches: Vec::new(),
                    conditionals: Vec::new(),
                });
            }
            let body =
                dae.functions(|functions| functions.begin(reservation, function.declaration))?;
            let operations = flatten_operations(&function.statements)?;
            let branch_boundaries = operations
                .iter()
                .enumerate()
                .filter_map(|(index, operation)| match *operation {
                    ReplayOp::BeginBranch { expression, .. }
                    | ReplayOp::EndBranch { expression } => Some((index, expression)),
                    _ => None,
                })
                .collect::<Vec<_>>();
            if branch_boundaries.iter().any(|&(_, expression)| {
                expression < function.construction_start || expression > function.construction_end
            }) || branch_boundaries
                .windows(2)
                .any(|pair| pair[0].1 > pair[1].1)
            {
                return Err(malformed("functions.statements.branch.expressions"));
            }
            Ok(FunctionReplay {
                function_index,
                operations,
                next_operation: 0,
                branch_boundaries,
                capability: Some(ReplayCapability::Body(body)),
                branches: Vec::new(),
                conditionals: Vec::new(),
            })
        })
        .collect()
}

fn flatten_operations(
    statements: &[FunctionStatementInput],
) -> Result<Vec<ReplayOp<'_>>, DaeConstructionError> {
    let mut operations = Vec::new();
    push_statement_operations(&mut operations, statements)?;
    Ok(operations)
}

fn push_statement_operations<'wire>(
    operations: &mut Vec<ReplayOp<'wire>>,
    statements: &'wire [FunctionStatementInput],
) -> Result<(), DaeConstructionError> {
    for statement in statements {
        push_statement_operation(operations, statement)?;
    }
    Ok(())
}

fn push_statement_operation<'wire>(
    operations: &mut Vec<ReplayOp<'wire>>,
    statement: &'wire FunctionStatementInput,
) -> Result<(), DaeConstructionError> {
    match statement {
        FunctionStatementInput::RequireAssigned {
            target,
            carried,
            provenance,
        } => operations.push(ReplayOp::RequireAssigned {
            target: *target,
            carried: *carried,
            provenance: *provenance,
        }),
        FunctionStatementInput::Assignment {
            target,
            rhs,
            provenance,
        } => operations.push(ReplayOp::Assign(AssignmentInput {
            target: *target,
            rhs: *rhs,
            provenance: *provenance,
        })),
        FunctionStatementInput::AssignmentGroup { assignments } => {
            operations.push(ReplayOp::AssignGroup(AssignmentGroupInput { assignments }))
        }
        FunctionStatementInput::Procedure {
            function,
            arguments,
            provenance,
        } => operations.push(ReplayOp::Procedure {
            function: *function,
            arguments,
            provenance: *provenance,
        }),
        FunctionStatementInput::Assertion {
            condition,
            message,
            level,
            provenance,
        } => operations.push(ReplayOp::Assert(AssertionInput {
            condition: *condition,
            message: *message,
            level: *level,
            provenance: *provenance,
        })),
        FunctionStatementInput::For {
            domain,
            targets,
            iteration_locals,
            continuation,
            statements,
            begin_provenance,
            finish_provenance,
        } => {
            push_fold_operations(
                operations,
                FoldInput {
                    domain: *domain,
                    targets,
                    iteration_locals,
                    continuation: *continuation,
                    provenance: *begin_provenance,
                },
                statements,
                *finish_provenance,
            )?;
        }
        FunctionStatementInput::Conditional {
            conditions,
            branches,
            fallback,
            provenance,
        } => {
            if conditions.len() != branches.len() {
                return Err(malformed("functions.statements.conditional"));
            }
            operations.push(ReplayOp::BeginConditional {
                conditions,
                branch_count: branches.len() + 1,
                provenance: *provenance,
            });
            for branch in branches.iter().chain(std::iter::once(fallback)) {
                operations.push(ReplayOp::BeginBranch {
                    expression: branch.expressions.start,
                    provenance: branch.provenance,
                });
                push_statement_operations(operations, &branch.statements)?;
                operations.push(ReplayOp::EndBranch {
                    expression: branch.expressions.end,
                });
            }
            operations.push(ReplayOp::EndConditional);
        }
    }
    Ok(())
}

fn push_fold_operations<'wire>(
    operations: &mut Vec<ReplayOp<'wire>>,
    begin: FoldInput<'wire>,
    statements: &'wire [FunctionStatementInput],
    finish: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    operations.push(ReplayOp::BeginFold(begin));
    if let Some(condition) = begin.continuation {
        operations.push(ReplayOp::Continue(ContinuationInput {
            condition,
            provenance: begin.provenance,
        }));
    }
    push_statement_operations(operations, statements)?;
    operations.push(ReplayOp::EndFold(FoldEnd {
        target_count: begin.targets.len(),
        provenance: finish,
    }));
    Ok(())
}

/// Replay one function-owned dynamic quotient through the exact open body.
///
/// The record carries only the semantic inputs; the body-capability
/// constructor re-runs operand prevalidation and admission, records the
/// owner, and produces exactly the one quotient node — no token and no
/// stream markers exist for the event-free kind.
fn replay_function_quotient<'dae>(
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    functions: &mut [FunctionReplay<'_, '_, 'dae>],
    record: (u32, PureBuiltin, u32, u32),
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let (function_raw, builtin, lhs, rhs) = record;
    let lhs = mapped(&ids.expressions, lhs, "expression", provenance)?;
    let rhs = mapped(&ids.expressions, rhs, "expression", provenance)?;
    let state = function_state_mut(functions, function_raw, provenance)?;
    let body = active_body(state, provenance)?;
    let quotient = dae.function_runtime_quotient(body, builtin, [lhs, rhs], provenance)?;
    if quotient.index() as usize != ids.expressions.len() {
        return Err(malformed("expressions.nodes.function_quotient_owner"));
    }
    ids.expressions.push(quotient);
    ids.next_wire_expression += 1;
    ids.owner_operand_extra += 2;
    // The function owner occupies its global owner ordinal so later model
    // markers keep naming the construction-issued sequence.
    ids.quotient_replays.push(PendingOwnerSlot::Function);
    Ok(())
}

fn replay_conditional_output<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    functions: &mut [FunctionReplay<'_, '_, 'dae>],
    function: u32,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let state = function_state_mut(functions, function, provenance)?;
    apply_ready_operations(wire, dae, ids, state)?;
    match state.operations.get(state.next_operation).copied() {
        Some(ReplayOp::EndConditional) => scoped_branches::end_conditional(wire, dae, ids, state)?,
        Some(ReplayOp::RequireAssigned {
            target,
            carried,
            provenance: action_at,
        }) if action_at == provenance => {
            scoped_branches::require_assigned(wire, dae, ids, state, (target, carried), action_at)?;
        }
        _ => return Err(malformed("expressions.nodes.function_conditional_output")),
    }
    state.next_operation += 1;
    Ok(())
}

fn replay_read<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    functions: &mut [FunctionReplay<'_, '_, 'dae>],
    identity: (u32, u32, u32),
) -> Result<(), DaeConstructionError> {
    let (function_raw, value_raw, definition_ordinal) = identity;
    let expression = wire_expression(wire, ids.next_wire_expression)?;
    let provenance = expression.provenance;
    let state = function_state_mut(functions, function_raw, provenance)?;
    expect_function_value(wire, state.function_index, value_raw, provenance)?;
    advance_to_definition(
        wire,
        dae,
        ids,
        state,
        value_raw,
        definition_ordinal,
        provenance,
    )?;
    let body = body_for_definition(dae, state, value_raw, definition_ordinal, provenance)?;
    let value = FunctionValueId::from_raw(function_raw, value_raw);
    let rebuilt = dae.functions(|functions| functions.read(body, value, provenance))?;
    record_expression(dae, ids, rebuilt, provenance)
}

/// Replay lexical transitions at their issuance point. Closing a branch
/// restores the enclosing definitions before replay of the sibling begins.
fn advance_branch_boundaries<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
) -> Result<(), DaeConstructionError> {
    let boundary = state
        .branch_boundaries
        .partition_point(|&(operation, _)| operation < state.next_operation);
    for index in boundary..state.branch_boundaries.len() {
        let (operation, expression) = state.branch_boundaries[index];
        if expression as usize > ids.expressions.len() {
            break;
        }
        if (expression as usize) < ids.expressions.len() {
            return Err(malformed("functions.statements.branch.expressions"));
        }
        while state.next_operation <= operation {
            if !apply_next_ready_operation(wire, dae, ids, state)? {
                return Err(malformed("functions.statements.branch.expressions"));
            }
        }
    }
    Ok(())
}

fn advance_to_definition<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
    value: u32,
    definition: u32,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    loop {
        let current = current_definition_ordinal(dae, state, value, provenance)?;
        if current == Some(definition) {
            return Ok(());
        }
        if let Some(current) = current
            && current > definition
        {
            return Err(DaeConstructionError::InvalidFunctionValueRead {
                value,
                expected_definition: Some(current),
                found_definition: definition,
                span: provenance.span(),
            });
        }
        if !apply_next_ready_operation(wire, dae, ids, state)? {
            break;
        }
    }
    body_for_definition(dae, state, value, definition, provenance).map(|_| ())
}

fn current_definition_ordinal<'dae>(
    dae: &mut DaeConstruction<'dae>,
    state: &FunctionReplay<'_, '_, 'dae>,
    value: u32,
    provenance: DaeProvenance,
) -> Result<Option<u32>, DaeConstructionError> {
    let body = match state
        .capability
        .as_ref()
        .ok_or_else(|| incomplete("function capability", state.function_index, provenance))?
    {
        ReplayCapability::Body(body) => body,
        ReplayCapability::Fold(body) => body.body(),
        ReplayCapability::External(_) => return Err(malformed("functions.external")),
    };
    let value = FunctionValueId::from_raw(state.function_index as u32, value);
    match dae.functions(|functions| functions.current_definition_id(body, value, provenance)) {
        Ok(definition) => Ok(Some(FunctionDefinitionId::ordinal(definition))),
        Err(DaeConstructionError::IncompleteDefinition {
            kind: "function value",
            index,
            ..
        }) if index == value.ordinal() => Ok(None),
        Err(error) => Err(error),
    }
}

fn apply_next_ready_operation<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
) -> Result<bool, DaeConstructionError> {
    let Some(operation) = state.operations.get(state.next_operation).copied() else {
        return Ok(false);
    };
    match operation {
        ReplayOp::RequireAssigned { .. } => return Ok(false),
        ReplayOp::BeginConditional {
            conditions,
            branch_count,
            provenance,
        } => {
            scoped_branches::begin_conditional(state, conditions, branch_count, provenance);
        }
        ReplayOp::BeginBranch {
            expression,
            provenance,
        } => {
            if expression as usize > ids.expressions.len() {
                return Ok(false);
            }
            scoped_branches::begin_branch(dae, state, provenance)?;
        }
        ReplayOp::EndBranch { expression } => {
            if expression as usize > ids.expressions.len() {
                return Ok(false);
            }
            scoped_branches::end_branch(dae, state)?;
        }
        ReplayOp::EndConditional => {
            if scoped_branches::projection_count(dae, state)? != 0 {
                return Ok(false);
            }
            scoped_branches::end_conditional(wire, dae, ids, state)?;
        }
        ReplayOp::Assign(assignment) => {
            if assignment.rhs as usize >= ids.expressions.len() {
                return Ok(false);
            }
            apply_assignment(wire, dae, ids, state, assignment)?;
        }
        ReplayOp::AssignGroup(group) => {
            if group
                .assignments
                .iter()
                .any(|assignment| assignment.rhs as usize >= ids.expressions.len())
            {
                return Ok(false);
            }
            apply_assignment_group(wire, dae, ids, state, group)?;
        }
        ReplayOp::Procedure {
            function,
            arguments,
            provenance,
        } => {
            if arguments
                .iter()
                .any(|&raw| raw as usize >= ids.expressions.len())
            {
                return Ok(false);
            }
            let target = mapped(&ids.functions, function, "function", provenance)?;
            let arguments = arguments
                .iter()
                .map(|&raw| mapped_expression(ids, raw, provenance))
                .collect::<Result<Vec<_>, _>>()?;
            let body = active_body(state, provenance)?;
            dae.functions(|functions| functions.procedure(body, target, &arguments, provenance))?;
        }
        ReplayOp::Assert(assertion) => {
            if [assertion.condition, assertion.message]
                .into_iter()
                .any(|expression| expression as usize >= ids.expressions.len())
            {
                return Ok(false);
            }
            apply_assertion(dae, ids, state, assertion)?;
        }
        ReplayOp::BeginFold(input) => {
            if !input.targets.is_empty() {
                return Ok(false);
            }
            let function = checked_u32(state.function_index, "function", input.provenance)?;
            enter_loop(wire, dae, ids, state, function, input)?;
        }
        ReplayOp::Continue(input) => {
            if input.condition as usize >= ids.expressions.len() {
                return Ok(false);
            }
            apply_continuation(dae, ids, state, input)?;
        }
        ReplayOp::EndFold(input) => {
            if input.target_count != 0 {
                return Ok(false);
            }
            let function = checked_u32(state.function_index, "function", input.provenance)?;
            exit_loop(wire, dae, ids, state, function, input)?;
        }
    }
    state.next_operation += 1;
    Ok(true)
}

fn apply_ready_operations<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
) -> Result<(), DaeConstructionError> {
    while apply_next_ready_operation(wire, dae, ids, state)? {}
    Ok(())
}

fn apply_continuation<'dae>(
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
    input: ContinuationInput,
) -> Result<(), DaeConstructionError> {
    let condition = mapped_expression(ids, input.condition, input.provenance)?;
    match state.capability.as_mut() {
        Some(ReplayCapability::Fold(loop_body)) => dae.functions(|functions| {
            functions.continue_loop_while(loop_body, condition, input.provenance)
        }),
        _ => Err(malformed("functions.statements.continuation")),
    }
}

fn apply_assertion<'dae>(
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
    input: AssertionInput,
) -> Result<(), DaeConstructionError> {
    let condition = mapped_expression(ids, input.condition, input.provenance)?;
    let message = mapped_expression(ids, input.message, input.provenance)?;
    let capability = state.capability.as_mut().ok_or_else(|| {
        incomplete(
            "function capability",
            state.function_index,
            input.provenance,
        )
    })?;
    dae.functions(|functions| match capability {
        ReplayCapability::Body(body) => {
            functions.assertion_with_level(body, condition, message, input.level, input.provenance)
        }
        ReplayCapability::Fold(loop_body) => functions.assertion_loop_with_level(
            loop_body,
            condition,
            message,
            input.level,
            input.provenance,
        ),
        ReplayCapability::External(_) => Err(malformed("functions.external")),
    })
}

fn apply_assignment<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
    input: AssignmentInput,
) -> Result<(), DaeConstructionError> {
    let target = checked_assignment_target(wire, state.function_index, input)?;
    let rhs = mapped_expression(ids, input.rhs, input.provenance)?;
    let capability = state.capability.as_mut().ok_or_else(|| {
        incomplete(
            "function capability",
            state.function_index,
            input.provenance,
        )
    })?;
    dae.functions(|functions| match capability {
        ReplayCapability::Body(body) => functions.assign(body, target, rhs, input.provenance),
        ReplayCapability::Fold(body) => functions.assign_loop(body, target, rhs, input.provenance),
        ReplayCapability::External(_) => Err(malformed("functions.external")),
    })
}

fn apply_assignment_group<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
    group: AssignmentGroupInput<'_>,
) -> Result<(), DaeConstructionError> {
    let inputs = group.assignments;
    let provenance = inputs
        .first()
        .map(|input| input.provenance)
        .ok_or_else(|| malformed("functions.statements.assignment_group"))?;
    if inputs.iter().any(|input| input.provenance != provenance) {
        return Err(malformed(
            "functions.statements.assignment_group.provenance",
        ));
    }
    let assignments = inputs
        .iter()
        .map(|input| {
            Ok((
                checked_assignment_target(
                    wire,
                    state.function_index,
                    AssignmentInput {
                        target: input.target,
                        rhs: input.rhs,
                        provenance: input.provenance,
                    },
                )?,
                mapped_expression(ids, input.rhs, input.provenance)?,
            ))
        })
        .collect::<Result<Vec<_>, DaeConstructionError>>()?;
    let capability = state
        .capability
        .as_mut()
        .ok_or_else(|| incomplete("function capability", state.function_index, provenance))?;
    dae.functions(|functions| match capability {
        ReplayCapability::Body(body) => functions.assign_all(body, &assignments, provenance),
        ReplayCapability::Fold(body) => functions.assign_all_loop(body, &assignments, provenance),
        ReplayCapability::External(_) => Err(malformed("functions.external")),
    })
}

fn active_body<'state, 'dae>(
    state: &'state FunctionReplay<'_, '_, 'dae>,
    provenance: DaeProvenance,
) -> Result<&'state FunctionBody<'dae>, DaeConstructionError> {
    match state
        .capability
        .as_ref()
        .ok_or_else(|| incomplete("function capability", state.function_index, provenance))?
    {
        ReplayCapability::Body(body) => Ok(body),
        ReplayCapability::Fold(body) => Ok(body.body()),
        ReplayCapability::External(_) => Err(malformed("functions.external")),
    }
}

fn body_for_definition<'state, 'wire, 'group, 'dae>(
    dae: &mut DaeConstruction<'dae>,
    state: &'state FunctionReplay<'wire, 'group, 'dae>,
    value: u32,
    definition: u32,
    provenance: DaeProvenance,
) -> Result<&'state FunctionBody<'dae>, DaeConstructionError> {
    let body = active_body(state, provenance)?;
    let value_id = FunctionValueId::from_raw(state.function_index as u32, value);
    let current =
        dae.functions(|functions| functions.current_definition_id(body, value_id, provenance))?;
    if current.ordinal() == definition {
        Ok(body)
    } else {
        Err(DaeConstructionError::InvalidFunctionValueRead {
            value,
            expected_definition: Some(current.ordinal()),
            found_definition: definition,
            span: provenance.span(),
        })
    }
}

fn replay_loop_entry<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    functions: &mut [FunctionReplay<'_, '_, 'dae>],
    function_raw: u32,
) -> Result<(), DaeConstructionError> {
    let provenance = wire_expression(wire, ids.next_wire_expression)?.provenance;
    let state = function_state_mut(functions, function_raw, provenance)?;
    apply_ready_operations(wire, dae, ids, state)?;
    let pending_fold = dae.storage.functions[state.function_index].folds.len();
    let Some(ReplayOp::BeginFold(input)) = state.operations.get(state.next_operation).copied()
    else {
        return Err(incomplete("function fold begin", pending_fold, provenance));
    };
    enter_loop(wire, dae, ids, state, function_raw, input)?;
    state.next_operation += 1;
    Ok(())
}

fn enter_loop<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
    function_raw: u32,
    input: FoldInput<'_>,
) -> Result<(), DaeConstructionError> {
    let targets =
        checked_loop_targets(wire, state.function_index, input.targets, input.provenance)?;
    let iteration_locals = checked_loop_targets(
        wire,
        state.function_index,
        input.iteration_locals,
        input.provenance,
    )?;
    let capability = state.capability.take().ok_or_else(|| {
        incomplete(
            "function capability",
            state.function_index,
            input.provenance,
        )
    })?;
    let expression_start = ids.expressions.len();
    let definition_start = dae.storage.functions[state.function_index]
        .definitions
        .len();
    let domain = mapped(&ids.domains, input.domain, "domain", input.provenance)?;
    let loop_body = dae.functions(|functions| match capability {
        ReplayCapability::Body(parent) => functions.begin_loop_with_iteration_locals(
            parent,
            domain,
            targets,
            iteration_locals,
            input.provenance,
        ),
        ReplayCapability::Fold(parent) => functions.begin_nested_loop_with_iteration_locals(
            parent,
            domain,
            targets,
            iteration_locals,
            input.provenance,
        ),
        ReplayCapability::External(_) => Err(malformed("functions.external")),
    })?;
    record_generated_group(
        wire,
        dae,
        ids,
        GeneratedGroupReplay {
            function: function_raw,
            target_count: input.targets.len(),
            group: GeneratedGroup::Parameter,
            expression_start,
            definition_start,
        },
    )?;
    state.capability = Some(ReplayCapability::Fold(loop_body));
    Ok(())
}

fn replay_loop_exit<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    functions: &mut [FunctionReplay<'_, '_, 'dae>],
    function_raw: u32,
) -> Result<(), DaeConstructionError> {
    let provenance = wire_expression(wire, ids.next_wire_expression)?.provenance;
    let state = function_state_mut(functions, function_raw, provenance)?;
    apply_ready_operations(wire, dae, ids, state)?;
    let open_fold = dae.storage.functions[state.function_index]
        .folds
        .len()
        .saturating_sub(1);
    let Some(ReplayOp::EndFold(input)) = state.operations.get(state.next_operation).copied() else {
        return Err(incomplete("function fold end", open_fold, provenance));
    };
    exit_loop(wire, dae, ids, state, function_raw, input)?;
    state.next_operation += 1;
    Ok(())
}

fn exit_loop<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    state: &mut FunctionReplay<'_, '_, 'dae>,
    function_raw: u32,
    input: FoldEnd,
) -> Result<(), DaeConstructionError> {
    let expression_start = ids.expressions.len();
    let definition_start = dae.storage.functions[state.function_index]
        .definitions
        .len();
    let capability = state.capability.take().ok_or_else(|| {
        incomplete(
            "function capability",
            state.function_index,
            input.provenance,
        )
    })?;
    let ReplayCapability::Fold(body) = capability else {
        return Err(malformed("functions.statements.fold"));
    };
    let has_enclosing_loop = body.has_enclosing_loop();
    let capability = dae.functions(|functions| {
        if has_enclosing_loop {
            functions
                .finish_nested_loop(body, input.provenance)
                .map(ReplayCapability::Fold)
        } else {
            functions
                .finish_loop(body, input.provenance)
                .map(ReplayCapability::Body)
        }
    })?;
    record_generated_group(
        wire,
        dae,
        ids,
        GeneratedGroupReplay {
            function: function_raw,
            target_count: input.target_count,
            group: GeneratedGroup::Output,
            expression_start,
            definition_start,
        },
    )?;
    state.capability = Some(capability);
    Ok(())
}

fn finish_functions<'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    mut functions: Vec<FunctionReplay<'_, '_, 'dae>>,
) -> Result<(), DaeConstructionError> {
    for state in &mut functions {
        apply_ready_operations(wire, dae, ids, state)?;
        if state.next_operation != state.operations.len() {
            return Err(incomplete(
                "function operation",
                state.next_operation,
                function_declaration(wire, state.function_index),
            ));
        }
        let capability = state.capability.take().ok_or_else(|| {
            incomplete(
                "function capability",
                state.function_index,
                function_declaration(wire, state.function_index),
            )
        })?;
        match capability {
            ReplayCapability::Body(body) => {
                dae.functions(|functions| {
                    functions.define(body, function_declaration(wire, state.function_index))
                })?;
            }
            ReplayCapability::External(reservation) => {
                replay_external_body(wire, dae, ids, state.function_index, reservation)?;
            }
            ReplayCapability::Fold(_) => {
                return Err(incomplete(
                    "function fold",
                    state.function_index,
                    function_declaration(wire, state.function_index),
                ));
            }
        }
    }
    Ok(())
}

/// Replay one MLS §12.9 external interface through its checked construction op.
///
/// Wire columns supply only raw ordinals; every argument, produced output, and
/// link fact re-enters the IR through `define_external`, so a forged interface
/// fails exactly where a forged production interface would.
fn replay_external_body<'group, 'dae>(
    wire: &StorageWire,
    dae: &mut DaeConstruction<'dae>,
    ids: &WireIds<'dae>,
    function_index: usize,
    reservation: FunctionReservation<'group, 'dae>,
) -> Result<(), DaeConstructionError> {
    let declaration = function_declaration(wire, function_index);
    let function = function_wire(wire, function_index, declaration)?;
    let external = function
        .external
        .as_ref()
        .ok_or_else(|| malformed("functions.external"))?;
    let function_raw = checked_u32(function_index, "function", declaration)?;
    let mut arguments = Vec::with_capacity(external.arguments.len());
    for argument in &external.arguments {
        arguments.push(match argument {
            ExternalArgumentEntry::Input(expression) => {
                ExternalArgument::Input(mapped_expression(ids, *expression, declaration)?)
            }
            ExternalArgumentEntry::Output(value) => {
                expect_function_value(wire, function_index, *value, declaration)?;
                ExternalArgument::Output(FunctionValueId::from_raw(function_raw, *value))
            }
        });
    }
    let result = match external.result {
        Some(value) => {
            expect_function_value(wire, function_index, value, declaration)?;
            Some(FunctionValueId::from_raw(function_raw, value))
        }
        None => None,
    };
    let body = ExternalFunctionBody::new(
        external.purity,
        external.language,
        external.symbol.clone(),
        arguments,
        result,
        external.linkage.clone(),
    )
    .with_result_enumeration(external.result_enumeration.as_deref());
    dae.functions(|functions| functions.define_external(reservation, body, declaration))
}

#[derive(Clone, Copy)]
enum GeneratedGroup {
    Parameter,
    Output,
    Conditional,
}

struct GeneratedGroupReplay {
    function: u32,
    target_count: usize,
    group: GeneratedGroup,
    expression_start: usize,
    definition_start: usize,
}

fn record_generated_group<'dae>(
    wire: &StorageWire,
    dae: &DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    replay: GeneratedGroupReplay,
) -> Result<(), DaeConstructionError> {
    let expected_expression_end = replay
        .expression_start
        .checked_add(replay.target_count)
        .ok_or_else(|| malformed("expressions.nodes"))?;
    let expected_definition_end = replay
        .definition_start
        .checked_add(replay.target_count)
        .ok_or_else(|| malformed("functions.statements"))?;
    if dae.storage.expressions.nodes.len() != expected_expression_end
        || dae.storage.functions[replay.function as usize]
            .definitions
            .len()
            != expected_definition_end
    {
        return Err(malformed("functions.statements"));
    }
    for raw in replay.expression_start..expected_expression_end {
        // Fold-generated nodes keep one wire record per node, so the
        // emitted-record cursor tracks the source ordinal one-for-one here.
        let expression = wire_expression(wire, ids.next_wire_expression)?;
        expect_generated_node(expression.node, replay.function, replay.group)?;
        let raw = u32::try_from(raw).map_err(|_| malformed("expressions.nodes"))?;
        record_expression(dae, ids, ExprId::from_raw(raw), expression.provenance)?;
    }
    Ok(())
}

/// A generated node names only the function whose fold transition issued it.
///
/// The fold ordinal, carried position, and defining assignment that node holds
/// in the arena are results of `begin_loop`/`finish_loop`, so replay re-issues
/// them here instead of reading them back from wire columns.
fn expect_generated_node(
    node: &ExprNodeWire,
    function: u32,
    group: GeneratedGroup,
) -> Result<(), DaeConstructionError> {
    let matches = match (node, group) {
        (
            ExprNodeWire::FunctionFoldParameter {
                function: found_function,
            },
            GeneratedGroup::Parameter,
        )
        | (
            ExprNodeWire::FunctionFoldOutput {
                function: found_function,
            },
            GeneratedGroup::Output,
        )
        | (
            ExprNodeWire::FunctionConditionalOutput {
                function: found_function,
            },
            GeneratedGroup::Conditional,
        ) => *found_function == function,
        _ => false,
    };
    if matches {
        Ok(())
    } else {
        Err(malformed("expressions.nodes"))
    }
}

fn record_expression<'dae>(
    dae: &DaeConstruction<'dae>,
    ids: &mut WireIds<'dae>,
    rebuilt: ExprId<'dae>,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let index = ids.expressions.len();
    if rebuilt.index() as usize != index {
        return Err(malformed("expressions.nodes"));
    }
    if dae.storage.expressions.provenance[index] != provenance {
        return Err(DaeConstructionError::ShapeMismatch {
            span: provenance.span(),
        });
    }
    ids.expressions.push(rebuilt);
    ids.next_wire_expression += 1;
    Ok(())
}

fn checked_loop_targets<'dae>(
    wire: &StorageWire,
    function_index: usize,
    targets: &[u32],
    provenance: DaeProvenance,
) -> Result<Vec<FunctionValueId<'dae>>, DaeConstructionError> {
    targets
        .iter()
        .map(|target| {
            expect_function_value(wire, function_index, *target, provenance)?;
            Ok(FunctionValueId::from_raw(
                checked_u32(function_index, "function", provenance)?,
                *target,
            ))
        })
        .collect()
}

fn checked_assignment_target<'dae>(
    wire: &StorageWire,
    function_index: usize,
    input: AssignmentInput,
) -> Result<FunctionValueId<'dae>, DaeConstructionError> {
    expect_function_value(wire, function_index, input.target, input.provenance)?;
    Ok(FunctionValueId::from_raw(
        checked_u32(function_index, "function", input.provenance)?,
        input.target,
    ))
}

fn expect_function_value(
    wire: &StorageWire,
    function_index: usize,
    value: u32,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let function = function_wire(wire, function_index, provenance)?;
    let count = function
        .outputs
        .len()
        .checked_add(function.locals.len())
        .ok_or_else(|| malformed("functions.values"))?;
    if (value as usize) < count {
        Ok(())
    } else {
        Err(unknown("function value", value, provenance))
    }
}

fn function_state_mut<'state, 'wire, 'group, 'dae>(
    functions: &'state mut [FunctionReplay<'wire, 'group, 'dae>],
    raw: u32,
    provenance: DaeProvenance,
) -> Result<&'state mut FunctionReplay<'wire, 'group, 'dae>, DaeConstructionError> {
    functions
        .iter_mut()
        .find(|state| state.function_index == raw as usize)
        .ok_or_else(|| unknown("function", raw, provenance))
}

fn function_wire(
    wire: &StorageWire,
    index: usize,
    provenance: DaeProvenance,
) -> Result<&FunctionEntryWire, DaeConstructionError> {
    wire.functions
        .get(index)
        .ok_or_else(|| unknown("function", index as u32, provenance))
}

fn function_declaration(wire: &StorageWire, index: usize) -> DaeProvenance {
    wire.functions[index].declaration
}
