use super::*;

#[derive(Clone, Copy)]
pub(super) struct AlgorithmEnvironment<'scope, 'shape, 'dae> {
    pub(super) coordinates: &'scope HashMap<VarName, Coordinate<'dae>>,
    pub(super) functions: &'scope FunctionRegistry<'shape, 'dae>,
    pub(super) tensor_loops: Option<&'scope HashMap<Span, ModelEventTensorLoopPlan>>,
    pub(super) function_calls: Option<&'scope HashMap<Span, ModelEventFunctionCallPlan>>,
    pub(super) when_writes: Option<&'scope analysis::WhenWrites>,
    /// Original section seeds for action operands evaluated after settlement.
    pub(super) entry_values: Option<&'scope HashMap<VarName, dae::ExprId<'dae>>>,
    pub(super) transaction_steps: Option<&'scope RefCell<Vec<dae::ModelEventStep<'dae>>>>,
    /// See [`AlgorithmStatementContext::deferred_reals`].
    pub(super) deferred_reals: Option<&'scope RefCell<Vec<(VarName, dae::DaeProvenance)>>>,
}

impl<'scope, 'dae> AlgorithmEnvironment<'scope, '_, 'dae> {
    fn sampled_entry(
        self,
        owner: AlgorithmOwner<'dae>,
    ) -> Option<expression::SampledEntry<'scope, 'dae>> {
        Some(expression::SampledEntry {
            coordinates: self.coordinates,
            clock: owner.activation().owner_clock?,
            seeds: self.entry_values?,
            writes: self.when_writes?.sampled()?,
        })
    }
}

#[derive(Clone, Copy)]
struct AlgorithmOwner<'dae> {
    discrete_owner: Option<DiscreteValueOwnerHandle>,
    /// The enclosing `if`/`when` branch activation, or `None` at the section's
    /// own statement level.
    ///
    /// This stays optional because it answers a question only a *branch* can
    /// answer: whether a condition written here composes with an enclosing one
    /// or is itself the event trigger. It is not the activation a statement
    /// executes under — [`AlgorithmOwner::activation`] is.
    parent: Option<EventGuard<'dae>>,
    /// The section's unconditional activation, issued once for the whole
    /// algorithm section before any statement is lowered.
    unconditional: EventGuard<'dae>,
    span: Span,
}

impl<'dae> AlgorithmOwner<'dae> {
    /// The activation every statement beneath this owner executes under.
    ///
    /// MLS §11.1.2 runs the statements of an algorithm section that are not
    /// inside a `when` every time the section runs, so a statement written
    /// outside every branch does not lack an activation — its activation is
    /// `true`. Reading it through this one accessor is what keeps the discrete
    /// value definition, the model-event transaction step, and the assertion
    /// guard of the same statement on the same condition.
    fn activation(&self) -> EventGuard<'dae> {
        self.parent.unwrap_or(self.unconditional)
    }
}

/// Issue the unconditional activation of one model algorithm section.
///
/// One section owns exactly one such activation, minted before its first
/// statement, so every consumer of a top-level statement borrows the same
/// checked `Always` condition instead of minting a private one per statement.
fn unconditional_algorithm_activation<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    span: Span,
) -> Result<EventGuard<'dae>, dae::DaeConstructionError> {
    let always = always_condition(construction, span)?;
    Ok(EventGuard {
        trigger: always,
        condition: always,
        owner_clock: None,
        branch_provenance: dae::DaeProvenance::generated(
            dae::DaeGeneration::AlgorithmEquation,
            span,
        )?,
        always: true,
        parent_activation: None,
        statement: None,
    })
}

pub(super) struct ModelAlgorithmsRequest<'scope, 'shape, 'dae> {
    pub(super) flat: &'scope flat::Model,
    pub(super) environment: AlgorithmEnvironment<'scope, 'shape, 'dae>,
    pub(super) plans: &'scope [ModelAlgorithmPlan],
    pub(super) topology: &'scope DiscreteValueTopologyPlan,
}

pub(super) fn lower_algorithms<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    request: ModelAlgorithmsRequest<'_, '_, 'dae>,
) -> Result<(), dae::DaeConstructionError> {
    debug_assert_eq!(request.flat.algorithms.len(), request.plans.len());
    // Claim every sampled algorithm coordinate before lowering any body. A
    // consumer is allowed to precede its producer in Flat order; the unique
    // clock owner is an analysis fact, not an artifact of lowering order.
    for (algorithm, plan) in request.flat.algorithms.iter().zip(request.plans) {
        preclaim_algorithm_plan(construction, request.environment, algorithm, plan)?;
    }
    for (algorithm, plan) in request.flat.algorithms.iter().zip(request.plans) {
        lower_algorithm_plan(construction, discrete_values, &request, algorithm, plan)?;
    }
    Ok(())
}

fn preclaim_algorithm_plan<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    algorithm: &flat::Algorithm,
    plan: &ModelAlgorithmPlan,
) -> Result<(), dae::DaeConstructionError> {
    let environment = match plan {
        ModelAlgorithmPlan::Sections { sections } => {
            for (section, plan) in sections {
                preclaim_algorithm_plan(construction, environment, section, plan)?;
            }
            return Ok(());
        }
        ModelAlgorithmPlan::Event {
            tensor_loops,
            function_calls,
        } => AlgorithmEnvironment {
            tensor_loops: Some(tensor_loops),
            function_calls: Some(function_calls),
            ..environment
        },
        _ => environment,
    };
    preclaim_algorithm_clock_targets(construction, environment, &algorithm.statements, None)
}

#[expect(
    clippy::too_many_lines,
    reason = "exhaustive ModelAlgorithmPlan lowering keeps every checked plan variant visible"
)]
fn lower_algorithm_plan<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    request: &ModelAlgorithmsRequest<'_, '_, 'dae>,
    algorithm: &flat::Algorithm,
    plan: &ModelAlgorithmPlan,
) -> Result<(), dae::DaeConstructionError> {
    if let ModelAlgorithmPlan::Sections { sections } = plan {
        for (section, plan) in sections {
            lower_algorithm_plan(construction, discrete_values, request, section, plan)?;
        }
        return Ok(());
    }
    let owner_provenance =
        dae::DaeProvenance::generated(dae::DaeGeneration::AlgorithmEquation, algorithm.span)?;
    // A lone tuple call lowers as its multi-output equation, which owns its
    // discrete receivers itself; a second owner here would define them twice.
    let discrete_owner = if matches!(plan, ModelAlgorithmPlan::DeclarativeFunctionCall { .. }) {
        None
    } else {
        discrete_values.owner(
            owner_provenance,
            model_algorithm_targets(request.flat, algorithm),
            request.environment.coordinates,
            request.topology,
        )?
    };
    let mut lowering = ModelAlgorithmLowering {
        construction,
        discrete_values,
        discrete_owner,
        coordinates: request.environment.coordinates,
        functions: request.environment.functions,
    };
    match plan {
        ModelAlgorithmPlan::Sections { .. } => {
            unreachable!("sections are lowered one section at a time above")
        }
        ModelAlgorithmPlan::Assertions { assertions } => {
            super::lower_assertions(
                lowering.construction,
                lowering.coordinates,
                lowering.functions,
                assertions,
            )?;
        }
        ModelAlgorithmPlan::DeclarativeFunctionCall { receivers, plan } => {
            let [
                rumoca_core::Statement::FunctionCall {
                    comp, args, span, ..
                },
            ] = algorithm.statements.as_slice()
            else {
                unreachable!("a declarative function-call plan owns one call statement")
            };
            multi_output_equations::lower_multi_output_source(
                lowering.construction,
                lowering.coordinates,
                lowering.functions,
                multi_output_equations::MultiOutputSource {
                    receivers,
                    name: comp,
                    arguments: args,
                    provenance: dae::DaeProvenance::source(*span)?,
                    occurrence: None,
                },
                plan,
                owner_provenance,
                Some(multi_output_equations::MultiOutputDiscreteOwners {
                    discrete_values: lowering.discrete_values,
                    topology: request.topology,
                    owner_clock: None,
                }),
            )?;
        }
        ModelAlgorithmPlan::Declarative { target } => {
            lower_declarative_model_algorithm(&mut lowering, algorithm, target)?;
        }
        ModelAlgorithmPlan::TotalArrayDefinition {
            target,
            domain,
            binder_spans,
        } => {
            lower_total_array_model_algorithm(
                &mut lowering,
                algorithm,
                target,
                domain,
                binder_spans,
            )?;
        }
        ModelAlgorithmPlan::SeparatedArraySum {
            array_target,
            scalar_target,
            domain,
            binder_spans,
        } => {
            lower_separated_array_sum_model_algorithm(
                &mut lowering,
                algorithm,
                array_target,
                scalar_target,
                domain,
                binder_spans,
            )?;
        }
        ModelAlgorithmPlan::Event {
            tensor_loops,
            function_calls,
        } => {
            let targets = model_algorithm_targets(request.flat, algorithm);
            let mut values = seed_event_algorithm_values(
                lowering.construction,
                request.environment.coordinates,
                targets.iter().cloned(),
                algorithm.span,
            )?;
            let transaction_steps = RefCell::new(Vec::new());
            let entry_values = needs_action_entry(&algorithm.statements, function_calls, false)
                .then(|| values.clone());
            let environment = AlgorithmEnvironment {
                entry_values: entry_values.as_ref(),
                tensor_loops: Some(tensor_loops),
                function_calls: Some(function_calls),
                transaction_steps: Some(&transaction_steps),
                ..request.environment
            };
            let unconditional =
                unconditional_algorithm_activation(lowering.construction, algorithm.span)?;
            lower_algorithm_statements(
                lowering.construction,
                lowering.discrete_values,
                environment,
                AlgorithmOwner {
                    discrete_owner,
                    parent: None,
                    unconditional,
                    span: algorithm.span,
                },
                &mut values,
                &algorithm.statements,
            )?;
            if targets.is_empty() {
                debug_assert!(transaction_steps.borrow().is_empty());
                return Ok(());
            }
            // A model-event transaction is the atomic owner of a clocked
            // section (MLS §16.5). An unclocked section is owned by the B.1c
            // owners and discrete `Real` equations its statements already
            // issued (MLS §11.1.2, Appendix B), so it has no transaction.
            if !transaction_steps
                .borrow()
                .iter()
                .any(|step| step.clock().is_some())
            {
                return Ok(());
            }
            let transaction_targets = targets
                .into_iter()
                .map(|target| model_event_target(request.environment.coordinates[&target]));
            lowering.construction.model_events(|events| {
                events.transaction(
                    transaction_targets,
                    transaction_steps.into_inner(),
                    owner_provenance,
                )
            })?;
        }
    }
    Ok(())
}

/// A sampled print reads its arguments at the statement, even outside an
/// `if`. Guarded actions also need the values used to select their branch.
fn needs_action_entry(
    statements: &[rumoca_core::Statement],
    calls: &HashMap<Span, ModelEventFunctionCallPlan>,
    guarded: bool,
) -> bool {
    use rumoca_core::Statement;
    statements.iter().any(|statement| match statement {
        Statement::Assert { .. } => guarded,
        Statement::FunctionCall { span, .. } => calls[span].terminal_print,
        Statement::When { blocks, .. } => blocks
            .iter()
            .any(|block| needs_action_entry(&block.stmts, calls, guarded)),
        Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            cond_blocks
                .iter()
                .any(|block| needs_action_entry(&block.stmts, calls, true))
                || else_block
                    .as_ref()
                    .is_some_and(|block| needs_action_entry(block, calls, true))
        }
        _ => false,
    })
}

fn seed_event_algorithm_values<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    targets: impl IntoIterator<Item = VarName>,
    span: Span,
) -> Result<HashMap<VarName, dae::ExprId<'dae>>, dae::DaeConstructionError> {
    let provenance = dae::DaeProvenance::generated(dae::DaeGeneration::AlgorithmEquation, span)?;
    let mut values = HashMap::new();
    for target in targets {
        let coordinate = match coordinates[&target] {
            Coordinate::DiscreteReal(id) => dae::CoordinateInput::PreDiscreteReal(id),
            Coordinate::DiscreteValue(id) => dae::CoordinateInput::PreDiscreteValue(id),
            _ => continue,
        };
        let value = construction
            .expressions(|expressions| expressions.at(provenance).coordinate(coordinate))?;
        values.insert(target, value);
    }
    Ok(values)
}

fn preclaim_algorithm_clock_targets<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    statements: &[rumoca_core::Statement],
    inherited: Option<dae::ClockId<'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    if let Some(clock) = inherited {
        return own_clocked_algorithm_targets(
            construction,
            environment.coordinates,
            clock,
            environment
                .function_calls
                .expect("event analysis supplies clocked function-call plans"),
            statements,
        );
    }
    for statement in statements {
        match statement {
            rumoca_core::Statement::When { blocks, .. } => {
                let clock = chain_owner_clock(
                    blocks
                        .iter()
                        .map(|block| condition_owner_clock(environment.functions, &block.cond))
                        .collect::<Result<Vec<_>, _>>()?,
                );
                for block in blocks {
                    preclaim_algorithm_clock_targets(
                        construction,
                        environment,
                        &block.stmts,
                        clock,
                    )?;
                }
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    let clock = condition_owner_clock(environment.functions, &block.cond)?;
                    preclaim_algorithm_clock_targets(
                        construction,
                        environment,
                        &block.stmts,
                        clock,
                    )?;
                }
                if let Some(statements) = else_block {
                    preclaim_algorithm_clock_targets(construction, environment, statements, None)?;
                }
            }
            rumoca_core::Statement::For { equations, .. } => {
                preclaim_algorithm_clock_targets(construction, environment, equations, None)?;
            }
            _ => {}
        }
    }
    Ok(())
}

fn lower_algorithm_statements<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    values: &mut HashMap<VarName, dae::ExprId<'dae>>,
    statements: &[rumoca_core::Statement],
) -> Result<(), dae::DaeConstructionError> {
    if let (Some(handle), Some(guard)) = (owner.discrete_owner, owner.parent) {
        discrete_values.record_branch_parent(handle, guard)?;
    }
    for (index, statement) in statements.iter().enumerate() {
        let writes = match statement {
            rumoca_core::Statement::When { blocks, .. } => {
                let mut later = HashSet::new();
                collect_algorithm_writes(&statements[index + 1..], &mut later);
                Some(analysis::WhenWrites::new(blocks, later))
            }
            _ => None,
        };
        let environment = AlgorithmEnvironment {
            when_writes: writes.as_ref().or(environment.when_writes),
            ..environment
        };
        lower_algorithm_statement(
            construction,
            discrete_values,
            environment,
            owner,
            values,
            statement,
        )?;
        if let Some(writes) = writes {
            values.retain(|key, _| !writes.releases(key));
        }
    }
    Ok(())
}

fn lower_algorithm_statement<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    values: &mut HashMap<VarName, dae::ExprId<'dae>>,
    statement: &rumoca_core::Statement,
) -> Result<(), dae::DaeConstructionError> {
    let context = algorithm_statement_context(environment, owner, values);
    match statement {
        rumoca_core::Statement::Assignment { comp, value, span } => {
            lower_algorithm_assignment_statement(
                construction,
                discrete_values,
                environment,
                owner,
                values,
                AlgorithmAssignment {
                    comp,
                    value,
                    span: *span,
                },
            )
        }
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            span,
        } => lower_algorithm_if(
            construction,
            discrete_values,
            environment,
            AlgorithmIfInput {
                owner,
                values,
                blocks: cond_blocks,
                fallback: else_block.as_deref().unwrap_or_default(),
                span: *span,
            },
        ),
        rumoca_core::Statement::When { blocks, span } => lower_algorithm_when(
            construction,
            discrete_values,
            environment,
            owner,
            values,
            blocks,
            *span,
        ),
        rumoca_core::Statement::FunctionCall {
            comp,
            args,
            outputs: _,
            span,
        } => {
            let updates = lower_algorithm_call_statement(
                construction,
                discrete_values,
                owner,
                context,
                AlgorithmFunctionCall {
                    component: comp,
                    arguments: args,
                    span: *span,
                    plan: &environment
                        .function_calls
                        .expect("event analysis supplies function-call receiver plans")[span],
                },
            )?;
            record_model_event_step(environment, owner, &updates, *span)?;
            values.extend(updates);
            Ok(())
        }
        rumoca_core::Statement::For {
            equations, span, ..
        } => {
            let updates = lower_algorithm_for_statement(
                construction,
                discrete_values,
                environment,
                owner.discrete_owner,
                context,
                equations,
                *span,
            )?;
            record_model_event_step(environment, owner, &updates, *span)?;
            values.extend(updates);
            Ok(())
        }
        rumoca_core::Statement::Assert {
            condition,
            message,
            level,
            span,
        } => lower_algorithm_assertion(
            construction,
            environment,
            owner,
            condition,
            message,
            level.as_deref(),
            *span,
        ),
        _ => unreachable!("algorithm analysis restricts the checked statement grammar"),
    }
}

/// One algorithm assignment, as written in source.
struct AlgorithmAssignment<'a> {
    comp: &'a rumoca_core::ComponentReference,
    value: &'a Expression,
    span: rumoca_core::Span,
}

/// Lower one algorithm assignment, routing a direct call assignment through the
/// event-call path when construction issued a call plan for it.
fn lower_algorithm_assignment_statement<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    values: &mut HashMap<VarName, dae::ExprId<'dae>>,
    assignment: AlgorithmAssignment<'_>,
) -> Result<(), dae::DaeConstructionError> {
    let AlgorithmAssignment { comp, value, span } = assignment;
    let context = algorithm_statement_context(environment, owner, values);
    if let Some(plan) = environment
        .function_calls
        .and_then(|plans| plans.get(&span))
    {
        let Expression::FunctionCall { name, args, .. } = value else {
            unreachable!("event call proof is issued only for direct call assignments")
        };
        let updates = lower_algorithm_call_statement(
            construction,
            discrete_values,
            owner,
            context,
            AlgorithmFunctionCall {
                component: name,
                arguments: args,
                span,
                plan,
            },
        )?;
        record_model_event_step(environment, owner, &updates, span)?;
        values.extend(updates);
        return Ok(());
    }
    let updates = lower_algorithm_assignment(
        construction,
        discrete_values,
        owner.discrete_owner,
        context,
        comp,
        value,
        span,
    )?;
    record_model_event_step(environment, owner, &updates, span)?;
    values.extend(updates);
    Ok(())
}

fn model_event_target(coordinate: Coordinate<'_>) -> dae::ModelEventTarget<'_> {
    match coordinate {
        Coordinate::DiscreteReal(variable) => dae::ModelEventTarget::DiscreteReal(variable),
        Coordinate::DiscreteValue(variable) => dae::ModelEventTarget::DiscreteValue(variable),
        _ => unreachable!("event-algorithm analysis restricts transaction targets"),
    }
}

fn record_model_event_step<'dae>(
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    updates: &[(VarName, dae::ExprId<'dae>)],
    span: Span,
) -> Result<(), dae::DaeConstructionError> {
    let Some(steps) = environment.transaction_steps else {
        return Ok(());
    };
    if updates.is_empty() {
        return Ok(());
    }
    let guard = owner.activation();
    let provenance = dae::DaeProvenance::source(span)?;
    let definitions = updates.iter().map(|(target, value)| {
        dae::ModelEventDefinition::new(
            model_event_target(environment.coordinates[target]),
            *value,
            provenance,
        )
    });
    steps.borrow_mut().push(dae::ModelEventStep::new(
        guard.trigger,
        guard.condition,
        guard.owner_clock,
        definitions,
        provenance,
    ));
    Ok(())
}

fn algorithm_statement_context<'scope, 'shape, 'dae>(
    environment: AlgorithmEnvironment<'scope, 'shape, 'dae>,
    owner: AlgorithmOwner<'dae>,
    values: &'scope HashMap<VarName, dae::ExprId<'dae>>,
) -> AlgorithmStatementContext<'scope, 'shape, 'dae> {
    AlgorithmStatementContext {
        coordinates: environment.coordinates,
        functions: environment.functions,
        values,
        sampled_entry: environment.sampled_entry(owner),
        parent: Some(owner.activation()),
        owner_span: owner.span,
        deferred_reals: environment.deferred_reals,
    }
}

fn lower_algorithm_call_statement<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    owner: AlgorithmOwner<'dae>,
    context: AlgorithmStatementContext<'_, '_, 'dae>,
    call: AlgorithmFunctionCall<'_>,
) -> Result<Vec<(VarName, dae::ExprId<'dae>)>, dae::DaeConstructionError> {
    if call.plan.terminal_print {
        lower_algorithm_print(construction, owner, context, &call)?;
        return Ok(Vec::new());
    }
    lower_algorithm_function_call(
        construction,
        discrete_values,
        owner.discrete_owner,
        context,
        call,
    )
}

fn lower_algorithm_for_statement<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    discrete_owner: Option<DiscreteValueOwnerHandle>,
    context: AlgorithmStatementContext<'_, '_, 'dae>,
    statements: &[rumoca_core::Statement],
    span: Span,
) -> Result<Vec<(VarName, dae::ExprId<'dae>)>, dae::DaeConstructionError> {
    let plan = &environment
        .tensor_loops
        .expect("event analysis supplies tensor-loop plans")[&span];
    lower_algorithm_tensor_loop(
        construction,
        discrete_values,
        discrete_owner,
        context,
        plan,
        statements,
        span,
    )
}

fn lower_algorithm_assertion<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    condition: &Expression,
    message: &Expression,
    level: Option<&Expression>,
    span: Span,
) -> Result<(), dae::DaeConstructionError> {
    let activation = owner.activation();
    let provenance = dae::DaeProvenance::source(span)?;
    let operand = |construction: &mut dae::DaeConstruction<'dae>, expression: &Expression| {
        if let Some(writes) = environment
            .when_writes
            .and_then(analysis::WhenWrites::sampled)
        {
            return lower_scoped_model_algorithm_expression(
                construction,
                environment.coordinates,
                environment.functions,
                ScopedValues::Assertion(writes),
                activation.owner_clock,
                &HashMap::new(),
                expression,
            );
        }
        lower_expression(
            construction,
            environment.coordinates,
            environment.functions,
            expression,
            None,
        )
    };
    if settled_assertion_level(level, span)? == dae::AssertionLevel::Warning {
        let holds = operand(construction, condition)?;
        let message = operand(construction, message)?;
        construction.events(|events| {
            events.warning(
                activation.trigger,
                activation.condition,
                holds,
                message,
                provenance,
            )
        })?;
        return Ok(());
    }
    // MLS 3.7 §11.2.7 and §8.6: a when body runs only on its activation, so a
    // relation in an assertion there is evaluated only at that event and is not
    // a crossing function. As the when-equation body does
    // (`lower_body_condition`), it lowers to a discrete value with no relation
    // roots; only an unconditional algorithm assertion keeps them.
    let condition = if activation.always {
        lower_condition(
            construction,
            LoweringSymbols::model(environment.coordinates, environment.functions),
            condition,
        )?
        .0
    } else {
        let value = operand(construction, condition)?;
        let lowered = construction.conditions(|conditions| conditions.reserve(provenance))?;
        construction.conditions(|conditions| {
            conditions.define(lowered, dae::ConditionInput::Discrete(value), provenance)
        })?;
        lowered
    };
    let failed = negate_condition(construction, condition, span)?;
    // An unconditional activation contributes nothing to conjoin: the failure
    // condition alone is the action guard.
    let action_guard = if activation.always {
        failed
    } else {
        combine_conditions(construction, activation.condition, failed, false, span)?
    };
    let trigger = activation.trigger;
    let message = operand(construction, message)?;
    construction.events(|events| events.assert(trigger, action_guard, message, provenance))?;
    Ok(())
}

struct AlgorithmIfInput<'values, 'source, 'dae> {
    owner: AlgorithmOwner<'dae>,
    values: &'values mut HashMap<VarName, dae::ExprId<'dae>>,
    blocks: &'source [rumoca_core::StatementBlock],
    fallback: &'source [rumoca_core::Statement],
    span: Span,
}

fn lower_algorithm_if<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    input: AlgorithmIfInput<'_, '_, 'dae>,
) -> Result<(), dae::DaeConstructionError> {
    let AlgorithmIfInput {
        owner,
        values,
        blocks,
        fallback: else_block,
        span,
    } = input;
    let incoming = values.clone();
    let mut previous = None;
    let mut condition_values = Vec::with_capacity(blocks.len());
    let mut branch_values = Vec::with_capacity(blocks.len());
    for block in blocks {
        let (condition_value, condition, owner_clock) =
            lower_algorithm_if_condition(construction, environment, owner, &incoming, &block.cond)?;
        condition_values.push(condition_value);
        let available = match previous {
            Some(previous) => {
                let not_previous = negate_condition(construction, previous, span)?;
                combine_conditions(construction, condition, not_previous, false, span)?
            }
            None => condition,
        };
        let condition_span = block
            .cond
            .span()
            .expect("analysis proves algorithm condition provenance");
        let guard = algorithm_if_guard(
            construction,
            owner,
            available,
            owner_clock,
            condition_span,
            span,
        )?;
        if let Some(clock) = guard.owner_clock {
            own_clocked_algorithm_targets(
                construction,
                environment.coordinates,
                clock,
                environment
                    .function_calls
                    .expect("event analysis supplies clocked function-call plans"),
                &block.stmts,
            )?;
        }
        let mut branch = incoming.clone();
        lower_algorithm_statements(
            construction,
            discrete_values,
            environment,
            AlgorithmOwner {
                parent: Some(guard),
                span,
                ..owner
            },
            &mut branch,
            &block.stmts,
        )?;
        branch_values.push(branch);
        previous = Some(match previous {
            Some(previous) => combine_conditions(construction, previous, condition, true, span)?,
            None => condition,
        });
    }
    let mut fallback = incoming.clone();
    if !else_block.is_empty() {
        lower_algorithm_else(
            construction,
            discrete_values,
            environment,
            AlgorithmElseInput {
                owner,
                previous,
                values: &mut fallback,
                statements: else_block,
                span,
            },
        )?;
    }
    let updates = join_algorithm_if_values(
        construction,
        values,
        AlgorithmIfJoin {
            environment,
            sampled_entry: environment.sampled_entry(owner),
            incoming: &incoming,
            conditions: &condition_values,
            branches: &branch_values,
            fallback: &fallback,
            span,
        },
    )?;
    record_model_event_join(environment, owner, &updates, span)
}

fn lower_algorithm_if_condition<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    values: &HashMap<VarName, dae::ExprId<'dae>>,
    expression: &Expression,
) -> Result<
    (
        Option<dae::ExprId<'dae>>,
        dae::ConditionId<'dae>,
        Option<dae::ClockId<'dae>>,
    ),
    dae::DaeConstructionError,
> {
    let model = LoweringSymbols::model(environment.coordinates, environment.functions);
    if is_event_condition(expression) {
        let (condition, clock) = lower_condition(construction, model, expression)?;
        return Ok((None, condition, clock));
    }
    // MLS §11.1.2: the branch activation and the value used to join its
    // assignments read the same definitions at entry to this statement.
    let entry = environment.sampled_entry(owner);
    let symbols = LoweringSymbols {
        values: Some(ScopedValues::sequential(values, entry.as_ref())),
        owner_clock: owner.activation().owner_clock,
        ..model
    };
    let value = lower_expression_scoped(construction, symbols, &HashMap::new(), expression, None)?;
    if owner.parent.is_none() {
        let (condition, clock) = lower_condition(construction, symbols, expression)?;
        return Ok((Some(value), condition, clock));
    }
    let span = expression
        .span()
        .expect("analysis proves event-algorithm condition provenance");
    let provenance = dae::DaeProvenance::source(span)?;
    let condition = construction.conditions(|conditions| conditions.reserve(provenance))?;
    construction.conditions(|conditions| {
        conditions.define(condition, dae::ConditionInput::Discrete(value), provenance)
    })?;
    Ok((Some(value), condition, None))
}

struct AlgorithmIfJoin<'scope, 'shape, 'values, 'dae> {
    environment: AlgorithmEnvironment<'scope, 'shape, 'dae>,
    sampled_entry: Option<expression::SampledEntry<'scope, 'dae>>,
    incoming: &'values HashMap<VarName, dae::ExprId<'dae>>,
    conditions: &'values [Option<dae::ExprId<'dae>>],
    branches: &'values [HashMap<VarName, dae::ExprId<'dae>>],
    fallback: &'values HashMap<VarName, dae::ExprId<'dae>>,
    span: Span,
}

fn join_algorithm_if_values<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    values: &mut HashMap<VarName, dae::ExprId<'dae>>,
    input: AlgorithmIfJoin<'_, '_, '_, 'dae>,
) -> Result<Vec<(VarName, dae::ExprId<'dae>)>, dae::DaeConstructionError> {
    let Some(conditions) = input.conditions.iter().copied().collect::<Option<Vec<_>>>() else {
        // An event guard has no pure Boolean SSA value. Analysis marks every
        // value written beneath it unavailable to later sequential reads, so
        // the enclosing value environment deliberately remains unchanged.
        return Ok(Vec::new());
    };
    // Ordered by name: each target's joined conditional is issued in this
    // order, so a hash order (an interned id, which depends on what the
    // process interned before) would renumber the expressions between
    // compiles of the same model (SPEC_0021, deterministic output).
    let mut targets = std::collections::BTreeSet::new();
    targets.extend(input.fallback.iter().filter_map(|(target, value)| {
        (input.incoming.get(target) != Some(value)).then_some(target.clone())
    }));
    for branch in input.branches {
        targets.extend(branch.iter().filter_map(|(target, value)| {
            (input.incoming.get(target) != Some(value)).then_some(target.clone())
        }));
    }
    let provenance =
        dae::DaeProvenance::generated(dae::DaeGeneration::AlgorithmEquation, input.span)?;
    let mut updates = Vec::with_capacity(targets.len());
    for target in targets {
        let fallback =
            algorithm_ssa_value(construction, &input, input.fallback, &target, provenance)?;
        let mut arms = Vec::with_capacity(input.branches.len());
        for branch in input.branches {
            arms.push(algorithm_ssa_value(
                construction,
                &input,
                branch,
                &target,
                provenance,
            )?);
        }
        let joined = construction.expressions(|expressions| {
            expressions
                .at(provenance)
                .conditional(conditions.iter().copied().zip(arms), fallback)
        })?;
        values.insert(target.clone(), joined);
        updates.push((target, joined));
    }
    Ok(updates)
}

/// Retain the construction-issued SSA join that gives a source `if` one
/// value per target under its enclosing activation.
///
/// The guarded source steps remain in the transaction as ordered provenance.
/// This generated step is the checked bridge from those steps to the lazy
/// conditional expression consumed by executable lowering; it prevents a
/// backend from reconstructing independent source `if` statements as one
/// mutually-exclusive guarded-assignment ladder.
fn record_model_event_join<'dae>(
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    updates: &[(VarName, dae::ExprId<'dae>)],
    span: Span,
) -> Result<(), dae::DaeConstructionError> {
    let Some(steps) = environment.transaction_steps else {
        return Ok(());
    };
    if updates.is_empty() {
        return Ok(());
    }
    let activation = owner.activation();
    let provenance = dae::DaeProvenance::generated(dae::DaeGeneration::AlgorithmEquation, span)?;
    let definitions = updates.iter().map(|(target, value)| {
        dae::ModelEventDefinition::new(
            model_event_target(environment.coordinates[target]),
            *value,
            provenance,
        )
    });
    steps.borrow_mut().push(dae::ModelEventStep::new(
        activation.trigger,
        activation.condition,
        activation.owner_clock,
        definitions,
        provenance,
    ));
    Ok(())
}

fn algorithm_ssa_value<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    input: &AlgorithmIfJoin<'_, '_, '_, 'dae>,
    branch: &HashMap<VarName, dae::ExprId<'dae>>,
    target: &VarName,
    provenance: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let value = branch.get(target).or_else(|| input.incoming.get(target));
    let value = match &input.sampled_entry {
        Some(entry) => entry.read(construction, target, value, provenance)?,
        None => value.copied(),
    };
    if let Some(value) = value {
        return Ok(value);
    }
    construction.expressions(|expressions| {
        expressions
            .at(provenance)
            .coordinate(input.environment.coordinates[target].current())
    })
}

fn algorithm_if_guard<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    owner: AlgorithmOwner<'dae>,
    available: dae::ConditionId<'dae>,
    owner_clock: Option<dae::ClockId<'dae>>,
    provenance_span: Span,
    span: Span,
) -> Result<EventGuard<'dae>, dae::DaeConstructionError> {
    let branch_provenance = dae::DaeProvenance::source(provenance_span)?;
    match owner.parent {
        Some(parent) => Ok(EventGuard {
            trigger: parent.trigger,
            condition: combine_conditions(construction, parent.condition, available, false, span)?,
            owner_clock: parent.owner_clock.or(owner_clock),
            branch_provenance,
            always: false,
            parent_activation: Some(ParentActivation::When {
                trigger: parent.trigger,
                guard: parent.condition,
            }),
            statement: parent.statement,
        }),
        None => Ok(EventGuard {
            // MLS §11.2.6: an ordinary if selects an arm every time the
            // section executes. Only a clock supplies a separate activation.
            trigger: if owner_clock.is_some() {
                available
            } else {
                owner.unconditional.trigger
            },
            condition: available,
            owner_clock,
            branch_provenance,
            always: false,
            parent_activation: Some(ParentActivation::Section),
            statement: Some(span),
        }),
    }
}

struct AlgorithmElseInput<'values, 'source, 'dae> {
    owner: AlgorithmOwner<'dae>,
    previous: Option<dae::ConditionId<'dae>>,
    values: &'values mut HashMap<VarName, dae::ExprId<'dae>>,
    statements: &'source [rumoca_core::Statement],
    span: Span,
}

fn lower_algorithm_else<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    input: AlgorithmElseInput<'_, '_, 'dae>,
) -> Result<(), dae::DaeConstructionError> {
    let AlgorithmElseInput {
        owner,
        previous,
        values,
        statements,
        span,
    } = input;
    let available = match previous {
        Some(previous) => negate_condition(construction, previous, span)?,
        None => always_condition(construction, span)?,
    };
    let guard = algorithm_if_guard(construction, owner, available, None, span, span)?;
    lower_algorithm_statements(
        construction,
        discrete_values,
        environment,
        AlgorithmOwner {
            parent: Some(guard),
            span,
            ..owner
        },
        values,
        statements,
    )
}

fn lower_algorithm_when<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    values: &mut HashMap<VarName, dae::ExprId<'dae>>,
    blocks: &[rumoca_core::StatementBlock],
    span: Span,
) -> Result<(), dae::DaeConstructionError> {
    let owner_clock = chain_owner_clock(
        blocks
            .iter()
            .map(|block| condition_owner_clock(environment.functions, &block.cond))
            .collect::<Result<Vec<_>, _>>()?,
    );
    let mut guarded_blocks = Vec::with_capacity(blocks.len());
    for block in blocks {
        let (mut condition, block_clock) = lower_condition(
            construction,
            LoweringSymbols::model(environment.coordinates, environment.functions),
            &block.cond,
        )?;
        if block_clock.is_some() && owner_clock.is_none() {
            condition = unowned_tick_activation(construction, condition, span)?;
        }
        // MLS §8.3.5 activates each branch of a `when`/`elsewhen` chain on its
        // own rising edge; the textual order of the branches resolves the
        // simultaneous ones. See `lower_chain_guards` for the equation form —
        // the algorithm form has to agree with it or the same chain would mean
        // two things depending on which section it was written in.
        let available = condition;
        let guard = match owner.parent {
            Some(parent) => EventGuard {
                trigger: available,
                condition: combine_conditions(
                    construction,
                    parent.condition,
                    available,
                    false,
                    span,
                )?,
                owner_clock: parent.owner_clock.or(owner_clock),
                branch_provenance: dae::DaeProvenance::source(
                    block
                        .cond
                        .span()
                        .expect("analysis proves algorithm condition provenance"),
                )?,
                always: false,
                parent_activation: Some(ParentActivation::When {
                    trigger: parent.trigger,
                    guard: parent.condition,
                }),
                statement: parent.statement,
            },
            None => EventGuard {
                trigger: available,
                condition: available,
                owner_clock,
                branch_provenance: dae::DaeProvenance::source(
                    block
                        .cond
                        .span()
                        .expect("analysis proves algorithm condition provenance"),
                )?,
                always: false,
                parent_activation: Some(ParentActivation::Section),
                statement: Some(span),
            },
        };
        guarded_blocks.push((block, guard));
    }
    for (block, guard) in &guarded_blocks {
        if let Some(clock) = guard.owner_clock {
            own_clocked_algorithm_targets(
                construction,
                environment.coordinates,
                clock,
                environment
                    .function_calls
                    .expect("event analysis supplies clocked function-call plans"),
                &block.stmts,
            )?;
        }
    }
    let holds = chain_holds(environment.coordinates, blocks, span)?.into_iter();
    for ((block, guard), held) in guarded_blocks.iter().zip(holds) {
        lower_algorithm_when_block(
            construction,
            discrete_values,
            environment,
            AlgorithmOwner {
                parent: Some(*guard),
                span,
                ..owner
            },
            values.clone(),
            &block.stmts,
            &held,
        )?;
    }
    retain_chain_values(discrete_values, owner.discrete_owner, &guarded_blocks)?;
    Ok(())
}

/// Discrete-value targets of one `when`/`elsewhen` chain: every block retains
/// every target, so an active earlier block wins even where it assigns nothing
/// (MLS 3.7 §§11.1.2, 11.2.7). Discrete `Real` targets are held per block by
/// [`lower_algorithm_when_block`].
fn retain_chain_values<'dae>(
    discrete_values: &mut DiscreteValueStaging<'dae>,
    owner: Option<DiscreteValueOwnerHandle>,
    guarded_blocks: &[(&rumoca_core::StatementBlock, EventGuard<'dae>)],
) -> Result<(), dae::DaeConstructionError> {
    let Some(owner) = owner else {
        return Ok(());
    };
    let guards = guarded_blocks
        .iter()
        .map(|(_, guard)| *guard)
        .collect::<Vec<_>>();
    discrete_values.retain_when_branches(owner, &guards)
}

/// The targets each block of one algorithm `when`/`elsewhen` chain must hold
/// (see [`later_block_targets`]), resolved to model coordinates.
///
/// An event action in a later block is refused: an earlier block becoming
/// active at the same instant must suppress it (MLS §8.3.5), and a guard cannot
/// yet name another block's rising edge.
fn chain_holds(
    coordinates: &HashMap<VarName, Coordinate<'_>>,
    blocks: &[rumoca_core::StatementBlock],
    span: Span,
) -> Result<Vec<Vec<VarName>>, dae::DaeConstructionError> {
    if let Some(span) = blocks
        .iter()
        .skip(1)
        .find_map(|block| later_block_action(&block.stmts))
    {
        return Err(dae::DaeConstructionError::UnsupportedLaterWhenAction { span });
    }
    later_block_targets(blocks)
        .into_iter()
        .map(|names| resolve_held_targets(coordinates, names, span))
        .collect()
}

/// The first event action (not an assignment) in a block's statements.
fn later_block_action(statements: &[rumoca_core::Statement]) -> Option<Span> {
    statements.iter().find_map(|statement| match statement {
        rumoca_core::Statement::Reinit { span, .. }
        | rumoca_core::Statement::Assert { span, .. } => Some(*span),
        rumoca_core::Statement::FunctionCall { outputs, span, .. }
            if outputs.iter().all(Option::is_none) =>
        {
            Some(*span)
        }
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => cond_blocks
            .iter()
            .find_map(|block| later_block_action(&block.stmts))
            .or_else(|| else_block.as_deref().and_then(later_block_action)),
        rumoca_core::Statement::For { equations, .. } => later_block_action(equations),
        rumoca_core::Statement::While { block, .. } => later_block_action(&block.stmts),
        _ => None,
    })
}

/// Resolve written base names to the model coordinates they write: the name
/// itself, or every coordinate it overlaps (a record's fields).
fn resolve_held_targets(
    coordinates: &HashMap<VarName, Coordinate<'_>>,
    names: Vec<VarName>,
    span: Span,
) -> Result<Vec<VarName>, dae::DaeConstructionError> {
    let mut resolved = Vec::with_capacity(names.len());
    for name in names {
        if coordinates.contains_key(&name) {
            resolved.push(name);
            continue;
        }
        let mut leaves = coordinates
            .keys()
            .filter(|key| names_overlap(&name, key))
            .cloned()
            .collect::<Vec<_>>();
        if leaves.is_empty() {
            return Err(dae::DaeConstructionError::UnresolvedAlgorithmHoldTarget {
                target: name,
                span,
            });
        }
        leaves.sort_by(|lhs, rhs| lhs.as_str().cmp(rhs.as_str()));
        resolved.extend(leaves);
    }
    resolved.sort_by(|lhs, rhs| lhs.as_str().cmp(rhs.as_str()));
    resolved.dedup();
    Ok(resolved)
}

/// For each block of one `when`/`elsewhen` chain, the targets a LATER block writes.
///
/// MLS §8.3.5: when several blocks of the chain become active at one instant,
/// only the first runs. Definitions resolve that per target in textual order,
/// which is exact only if the earlier block defines the target too: an
/// equation chain always does, an algorithm block need not. Each block
/// therefore holds every later-written target it does not otherwise change.
fn later_block_targets(blocks: &[rumoca_core::StatementBlock]) -> Vec<Vec<VarName>> {
    let writes = blocks
        .iter()
        .map(|block| {
            let mut written = HashSet::new();
            collect_algorithm_writes(&block.stmts, &mut written);
            written
        })
        .collect::<Vec<_>>();
    (0..blocks.len())
        .map(|index| {
            let mut later = writes[index + 1..]
                .iter()
                .flatten()
                .cloned()
                .collect::<HashSet<_>>()
                .into_iter()
                .collect::<Vec<_>>();
            later.sort_by(|lhs, rhs| lhs.as_str().cmp(rhs.as_str()));
            later
        })
        .collect()
}

/// Lower one `when`/`elsewhen` block, then issue one definition per discrete
/// `Real` it writes, from its value after the block's last statement
/// (MLS §11.1.2).
///
/// `held` are the targets a later block of the chain writes. The block holds
/// each discrete `Real` among them at its entry value (`pre`) unless it writes
/// it, so that when this block is active a later block's definition cannot win.
/// Discrete-value targets get the same guarantee from the chain's
/// `retain_when_branches`, so they are not held here.
fn lower_algorithm_when_block<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    environment: AlgorithmEnvironment<'_, '_, 'dae>,
    owner: AlgorithmOwner<'dae>,
    mut branch_values: HashMap<VarName, dae::ExprId<'dae>>,
    statements: &[rumoca_core::Statement],
    held: &[VarName],
) -> Result<(), dae::DaeConstructionError> {
    let deferred = RefCell::new(Vec::new());
    let activation = owner.activation();
    for target in held {
        if let Some(Coordinate::DiscreteReal(_)) = environment.coordinates.get(target) {
            deferred
                .borrow_mut()
                .push((target.clone(), activation.branch_provenance));
        }
    }
    lower_algorithm_statements(
        construction,
        discrete_values,
        AlgorithmEnvironment {
            deferred_reals: Some(&deferred),
            ..environment
        },
        owner,
        &mut branch_values,
        statements,
    )?;
    for (target, provenance) in deferred.into_inner() {
        let value = *branch_values.get(&target).ok_or_else(|| {
            dae::DaeConstructionError::MissingAlgorithmBlockValue {
                target: target.clone(),
                span: provenance.span(),
            }
        })?;
        lower_when_assignment(
            construction,
            discrete_values,
            owner.discrete_owner,
            environment.coordinates[&target],
            owner.activation(),
            value,
            provenance,
        )?;
    }
    Ok(())
}

/// Lower one terminal print (MLS 3.7 §12.9) to the event action that reports
/// its message each time its `when` activation is active. An impure call is
/// legal only inside a `when` statement of a model algorithm (MLS §12.3).
fn lower_algorithm_print<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    owner: AlgorithmOwner<'dae>,
    context: AlgorithmStatementContext<'_, '_, 'dae>,
    call: &AlgorithmFunctionCall<'_>,
) -> Result<(), dae::DaeConstructionError> {
    let activation = owner.activation();
    if activation.always {
        return Err(dae::DaeConstructionError::IllegalImpureCallContext {
            name: call.component.var_name().clone(),
            span: call.span,
        });
    }
    let Some(message) = call.arguments.first() else {
        return Err(dae::DaeConstructionError::InvalidArity {
            expected: 1,
            found: 0,
            span: call.span,
        });
    };
    // Only a sampled update has retained tick-entry history. Its message
    // uses the same reaching definitions as any other call at this statement.
    let message = if context.sampled_entry.is_some() {
        algorithm::lower_algorithm_expression(construction, context, message)?
    } else {
        lower_expression(
            construction,
            context.coordinates,
            context.functions,
            message,
            None,
        )?
    };
    let provenance = dae::DaeProvenance::source(call.span)?;
    construction.events(|events| {
        events.print(
            activation.trigger,
            activation.condition,
            message,
            provenance,
        )
    })?;
    Ok(())
}
