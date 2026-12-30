use super::analysis::when_function_call_plan;
use super::*;

/// The activation of a section that is not a `when`.
///
/// An unguarded algorithm section and an `assert` in an equation,
/// initial-equation, or initial-algorithm section both run because the section
/// runs — MLS §8.3.7 violates an assertion because its condition *is* false, not
/// because it became false — so their activation is a level.
///
/// This is [`dae::ConditionInput::Always`] and deliberately *not* a literal
/// `true`. A model author's `when true then` is a real `when`: §8.3.5.1 starts
/// its activation buffer at the condition's own value and §8.6 holds
/// `pre(b) = b` before integration, so it has no rising edge and never runs.
/// Lowering the two to the same node made "is this a `when`?" a question about
/// expression shape, and answered it wrong for every source `when <literal>`.
pub(super) fn always_condition<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    owner_span: Span,
) -> Result<dae::ConditionId<'dae>, dae::DaeConstructionError> {
    let provenance =
        dae::DaeProvenance::generated(dae::DaeGeneration::ConditionLowering, owner_span)?;
    let condition = construction.conditions(|conditions| conditions.reserve(provenance))?;
    construction.conditions(|conditions| {
        conditions.define(condition, dae::ConditionInput::Always, provenance)
    })?;
    Ok(condition)
}

#[derive(Clone, Copy)]
pub(super) struct WhenChainsRequest<'input, 'shape, 'dae> {
    coordinates: &'input HashMap<VarName, Coordinate<'dae>>,
    functions: &'input FunctionRegistry<'shape, 'dae>,
    clocks: &'input LoweredClocks<'dae>,
    chains: &'input [flat::WhenChain],
    flat: &'input flat::Model,
    topology: &'input DiscreteValueTopologyPlan,
    when_owners: &'input HashMap<WhenBranchKey, ClockPlan>,
    function_calls: &'input HashMap<WhenFunctionCallKey, ModelEventFunctionCallPlan>,
}

impl<'input, 'shape, 'dae> WhenChainsRequest<'input, 'shape, 'dae> {
    pub(super) fn new(
        coordinates: &'input HashMap<VarName, Coordinate<'dae>>,
        functions: &'input FunctionRegistry<'shape, 'dae>,
        clocks: &'input LoweredClocks<'dae>,
        flat: &'input flat::Model,
        analysis: &'input Analysis,
    ) -> Self {
        Self {
            coordinates,
            functions,
            clocks,
            chains: &flat.when_chains,
            flat,
            topology: &analysis.discrete_value_topology,
            when_owners: &analysis.clocked_when_owners,
            function_calls: &analysis.when_function_calls,
        }
    }
}

struct WhenLowering<'work, 'input, 'shape, 'dae> {
    construction: &'work mut dae::DaeConstruction<'dae>,
    discrete_values: &'work mut DiscreteValueStaging<'dae>,
    request: WhenChainsRequest<'input, 'shape, 'dae>,
    target_owners: WhenTargetOwners,
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct WhenSourceOwner(u32);

#[derive(Clone, Copy)]
struct WhenSemanticOwners {
    source: WhenSourceOwner,
    discrete_value: Option<DiscreteValueOwnerHandle>,
}

#[derive(Default)]
struct WhenTargetOwners {
    states: Vec<Option<WhenSourceOwner>>,
    discrete_reals: Vec<Option<WhenSourceOwner>>,
}

impl WhenTargetOwners {
    fn claim_state(
        &mut self,
        target: dae::StateId<'_>,
        owner: WhenSourceOwner,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        claim_when_target(
            &mut self.states,
            target.index(),
            owner,
            "reinitialization owner",
            span,
        )
    }

    fn claim_discrete_real(
        &mut self,
        target: dae::DiscreteRealId<'_>,
        owner: WhenSourceOwner,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        claim_when_target(
            &mut self.discrete_reals,
            target.index(),
            owner,
            "discrete Real when owner",
            span,
        )
    }
}

fn claim_when_target(
    targets: &mut Vec<Option<WhenSourceOwner>>,
    target: u32,
    owner: WhenSourceOwner,
    kind: &'static str,
    span: Span,
) -> Result<(), dae::DaeConstructionError> {
    let index = target as usize;
    if targets.len() <= index {
        targets.resize(index + 1, None);
    }
    match targets[index] {
        Some(existing) if existing != owner => {
            Err(dae::DaeConstructionError::DuplicateDefinition {
                kind,
                index: target,
                span,
            })
        }
        Some(_) => Ok(()),
        None => {
            targets[index] = Some(owner);
            Ok(())
        }
    }
}

pub(super) fn lower_when_chains<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    request: WhenChainsRequest<'_, '_, 'dae>,
) -> Result<(), dae::DaeConstructionError> {
    let chains = request.chains;
    let mut lowering = WhenLowering {
        construction,
        discrete_values,
        request,
        target_owners: WhenTargetOwners::default(),
    };
    for (index, chain) in chains.iter().enumerate() {
        let source_owner =
            WhenSourceOwner(u32::try_from(index).expect("Flat when-owner count fits in u32"));
        lowering.lower_chain(source_owner, chain)?;
    }
    Ok(())
}

fn when_chain_discrete_value_targets<'dae>(
    chain: &flat::WhenChain,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    function_calls: &HashMap<WhenFunctionCallKey, ModelEventFunctionCallPlan>,
    flat: &flat::Model,
) -> Vec<VarName> {
    let mut targets = HashSet::new();
    for branch in chain.branches() {
        collect_when_targets(&branch.equations, function_calls, &mut targets, flat);
    }
    let mut targets = targets
        .into_iter()
        .filter(|target| matches!(coordinates[target], Coordinate::DiscreteValue(_)))
        .collect::<Vec<_>>();
    targets.sort_by_key(|target| match coordinates[target] {
        Coordinate::DiscreteValue(target) => target.index(),
        _ => unreachable!("targets are filtered to discrete-value coordinates"),
    });
    targets
}

fn collect_when_targets(
    equations: &[flat::WhenEquation],
    function_calls: &HashMap<WhenFunctionCallKey, ModelEventFunctionCallPlan>,
    targets: &mut HashSet<VarName>,
    flat: &flat::Model,
) {
    for equation in equations {
        match equation {
            flat::WhenEquation::Assign { target, .. } => {
                targets.insert(target.clone());
            }
            flat::WhenEquation::AssignElement { .. } => {}
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => collect_conditional_targets(
                branches,
                else_branch.as_deref(),
                function_calls,
                targets,
                flat,
            ),
            flat::WhenEquation::FunctionCallOutputs {
                outputs: receivers,
                span,
                ..
            } => {
                targets.extend(
                    when_function_call_plan(flat, function_calls, receivers, *span)
                        .expect("analysis checked the receiver InstanceIds and issued plans")
                        .receiver_targets()
                        .cloned(),
                );
            }
            flat::WhenEquation::Reinit { .. }
            | flat::WhenEquation::Assert { .. }
            | flat::WhenEquation::Invoke { .. }
            | flat::WhenEquation::Terminate { .. } => {}
        }
    }
}

fn collect_conditional_targets(
    branches: &[(Expression, Vec<flat::WhenEquation>)],
    else_branch: Option<&[flat::WhenEquation]>,
    function_calls: &HashMap<WhenFunctionCallKey, ModelEventFunctionCallPlan>,
    targets: &mut HashSet<VarName>,
    flat: &flat::Model,
) {
    for (_, equations) in branches {
        collect_when_targets(equations, function_calls, targets, flat);
    }
    if let Some(equations) = else_branch {
        collect_when_targets(equations, function_calls, targets, flat);
    }
}

impl<'shape, 'dae> WhenLowering<'_, '_, 'shape, 'dae> {
    fn lower_chain(
        &mut self,
        source_owner: WhenSourceOwner,
        chain: &flat::WhenChain,
    ) -> Result<(), dae::DaeConstructionError> {
        let provenance = dae::DaeProvenance::source(chain.span())?;
        let mut targets = when_chain_discrete_value_targets(
            chain,
            self.request.coordinates,
            self.request.function_calls,
            self.request.flat,
        )
        .into_iter()
        .map(|name| {
            let Coordinate::DiscreteValue(target) = self.request.coordinates[&name] else {
                unreachable!()
            };
            target.into()
        })
        .collect::<Vec<_>>();
        for branch in chain.branches() {
            self.collect_selected_targets(&branch.equations, &mut targets)?;
        }
        let discrete_value =
            self.discrete_values
                .mixed_owner(provenance, targets, self.request.topology)?;
        let guards = self.lower_chain_guards(source_owner.0 as usize, chain)?;
        self.own_chain_clocks(chain, &guards)?;
        let owners = WhenSemanticOwners {
            source: source_owner,
            discrete_value,
        };
        for (branch, guard) in chain.branches().zip(guards) {
            self.lower_equations(owners, guard, &branch.equations)?;
        }
        Ok(())
    }

    /// The activation of each branch of a `when`/`elsewhen` chain (MLS §8.3.5).
    ///
    /// Each branch is activated by *its own* rising edge and by nothing else:
    /// §8.3.5 activates the equations of a when-equation *"only at the instant
    /// when the scalar expression or any of the elements of the vector expression
    /// becomes true"*, and §8.3.5.1 spells the chain out as one if-expression per
    /// assigned variable whose arms are `edge(b1)`, `edge(b2)`, … over one
    /// `Boolean bi` per branch condition. An `elsewhen` therefore carries no
    /// condition of its own beyond its own edge.
    ///
    /// What the earlier branches do own is *priority*, and §8.3.5.4 (the Single
    /// Assignment Rule applied to when-equations) scopes that precisely: the
    /// chain form *"can be used to resolve assignment conflicts since the first
    /// of the when/elsewhen parts are given higher priority than
    /// later ones"*. A conflict exists only where two arms of the same
    /// if-expression are selected at one instant, i.e. where two branch edges
    /// coincide — and the arms are ordered, so the earlier one wins. §8.3.5.1
    /// also requires every branch of a chain to assign the same component
    /// references, so ordering the arms is the whole of the resolution.
    ///
    /// Subtracting the earlier branches' *level* here instead — guarding branch
    /// `i` with `cond_i and not (cond_1 or …)` — outlaws far more than a
    /// conflict: a `cond_1` that stays true suppresses every later branch for the
    /// rest of the run, so `when time > 0.3 then y = 1; elsewhen time > 0.7 then
    /// y = 2;` held `y = 1` where OpenModelica reaches `y = 2` at `t = 0.7`.
    fn lower_chain_guards(
        &mut self,
        chain_index: usize,
        chain: &flat::WhenChain,
    ) -> Result<Vec<EventGuard<'dae>>, dae::DaeConstructionError> {
        let mut guards = Vec::with_capacity(chain.branch_count());
        for (branch_index, branch) in chain.branches().enumerate() {
            let key = WhenBranchKey {
                chain: chain_index,
                branch: branch_index,
            };
            let (condition, owner_clock) = self.lower_condition(branch, key)?;
            guards.push(EventGuard {
                trigger: condition,
                condition,
                owner_clock,
                branch_provenance: dae::DaeProvenance::source(branch.span)?,
                always: false,
                parent_activation: None,
                statement: None,
            });
        }
        let owner_clock = chain_owner_clock(guards.iter().map(|guard| guard.owner_clock));
        for guard in &mut guards {
            if guard.owner_clock.is_some() && owner_clock.is_none() {
                let tick = unowned_tick_activation(self.construction, guard.trigger, chain.span())?;
                guard.trigger = tick;
                guard.condition = tick;
            }
            guard.owner_clock = owner_clock;
        }
        Ok(guards)
    }

    fn own_chain_clocks(
        &mut self,
        chain: &flat::WhenChain,
        guards: &[EventGuard<'dae>],
    ) -> Result<(), dae::DaeConstructionError> {
        for (branch, guard) in chain.branches().zip(guards) {
            if let Some(clock) = guard.owner_clock {
                own_clocked_targets(self.construction, self.request, clock, &branch.equations)?;
            }
        }
        Ok(())
    }
}

fn own_clocked_target<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    clock: dae::ClockId<'dae>,
    target: &VarName,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    construction.clocks(|clocks| match coordinates[target] {
        Coordinate::DiscreteReal(variable) => {
            clocks.own_discrete_real(clock, variable, provenance)?;
            Ok(())
        }
        Coordinate::DiscreteValue(variable) => {
            clocks.own_discrete_value(clock, variable, provenance)?;
            Ok(())
        }
        _ => unreachable!("clock analysis accepts only discrete clocked targets"),
    })
}

fn own_clocked_targets<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    request: WhenChainsRequest<'_, '_, 'dae>,
    clock: dae::ClockId<'dae>,
    equations: &[flat::WhenEquation],
) -> Result<(), dae::DaeConstructionError> {
    let coordinates = request.coordinates;
    for equation in equations {
        match equation {
            flat::WhenEquation::Assign { target, .. } => {
                let provenance = dae::DaeProvenance::source(equation.span())?;
                own_clocked_target(construction, coordinates, clock, target, provenance)?;
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => {
                for (_, branch) in branches {
                    own_clocked_targets(construction, request, clock, branch)?;
                }
                if let Some(else_branch) = else_branch {
                    own_clocked_targets(construction, request, clock, else_branch)?;
                }
            }
            flat::WhenEquation::AssignElement { target, span, .. } => {
                own_clocked_target(
                    construction,
                    coordinates,
                    clock,
                    target.var_name(),
                    dae::DaeProvenance::source(*span)?,
                )?;
            }
            flat::WhenEquation::Reinit { .. }
            | flat::WhenEquation::Assert { .. }
            | flat::WhenEquation::Invoke { .. }
            | flat::WhenEquation::Terminate { .. } => {}
            flat::WhenEquation::FunctionCallOutputs {
                outputs: receivers,
                span,
                ..
            } => {
                own_clocked_function_outputs(
                    construction,
                    coordinates,
                    clock,
                    request.function_calls[&when_function_call_key(request.flat, receivers, *span)
                        .expect("analysis checked the receiver InstanceIds")]
                        .outputs(),
                    *span,
                )?;
            }
        }
    }
    Ok(())
}

impl<'shape, 'dae> WhenLowering<'_, '_, 'shape, 'dae> {
    fn lower_condition(
        &mut self,
        branch: &flat::WhenBranch,
        key: WhenBranchKey,
    ) -> Result<(dae::ConditionId<'dae>, Option<dae::ClockId<'dae>>), dae::DaeConstructionError>
    {
        let expression = &branch.condition;
        let Some((clock, span)) = self.branch_clock(branch, key)? else {
            let (condition, periodic) = lower_condition(
                self.construction,
                LoweringSymbols::model(self.request.coordinates, self.request.functions),
                expression,
            )?;
            // MLS §3.7.5/§8.3.5 Boolean sample when-equations retain their
            // exact ticks without imposing a §16 value partition. Source
            // Clock branches take the separately certified path below;
            // DAE-C21 algorithm transactions keep their scheduled owner.
            let condition = if periodic.is_some() {
                unowned_tick_activation(self.construction, condition, branch.span)?
            } else {
                condition
            };
            return Ok((condition, None));
        };
        let provenance = dae::DaeProvenance::source(span)?;
        let condition = self
            .construction
            .conditions(|conditions| conditions.reserve(provenance))?;
        self.construction.conditions(|conditions| {
            conditions.define(condition, dae::ConditionInput::Clock(clock), provenance)
        })?;
        Ok((condition, Some(clock)))
    }

    /// The periodic clock this `when` branch is triggered by, if it has one.
    ///
    /// A branch either names its clock coordinate directly or uses the MLS
    /// §16.5.1 inferred-clock form `when Clock()`, whose owner the clock-domain
    /// analysis already proved for the branch occurrence.
    fn branch_clock(
        &self,
        branch: &flat::WhenBranch,
        key: WhenBranchKey,
    ) -> Result<Option<(dae::ClockId<'dae>, Span)>, dae::DaeConstructionError> {
        if let Expression::VarRef {
            name,
            subscripts,
            span,
        } = &branch.condition
        {
            let clock = subscripts
                .is_empty()
                .then(|| {
                    self.request
                        .clocks
                        .by_coordinate
                        .get(name.var_name())
                        .copied()
                })
                .flatten();
            return Ok(clock.map(|clock| (clock, *span)));
        }
        if !is_inferred_clock_condition(&branch.condition) {
            return Ok(None);
        }
        let plan = self
            .request
            .when_owners
            .get(&key)
            .ok_or(dae::DaeConstructionError::MissingClockDomainOwner { span: branch.span })?;
        let clock = self.request.clocks.id(plan, branch.span)?;
        Ok(Some((clock, branch.span)))
    }
}

impl<'shape, 'dae> WhenLowering<'_, '_, 'shape, 'dae> {
    fn lower_equations(
        &mut self,
        owners: WhenSemanticOwners,
        guard: EventGuard<'dae>,
        equations: &[flat::WhenEquation],
    ) -> Result<(), dae::DaeConstructionError> {
        for equation in equations {
            self.lower_equation(owners, guard, equation)?;
        }
        Ok(())
    }

    fn lower_equation(
        &mut self,
        owners: WhenSemanticOwners,
        guard: EventGuard<'dae>,
        equation: &flat::WhenEquation,
    ) -> Result<(), dae::DaeConstructionError> {
        match equation {
            flat::WhenEquation::Assign { target, value, .. } => {
                self.lower_assignment(owners, guard, target, value, equation.span())
            }
            flat::WhenEquation::AssignElement {
                target,
                subscripts,
                value,
                span,
                ..
            } => self.lower_element_assignment(owners, guard, target, subscripts, value, *span),
            flat::WhenEquation::Reinit { state, value, .. } => {
                self.lower_reinit(owners.source, guard, state, value, equation.span())
            }
            flat::WhenEquation::Assert {
                condition,
                message,
                level,
                ..
            } => self.lower_assert(guard, condition, message, level.as_deref(), equation.span()),
            flat::WhenEquation::Terminate { message, .. } => {
                self.lower_terminate(guard, message, equation.span())
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => self.lower_conditional(
                owners,
                guard,
                branches,
                else_branch.as_deref(),
                equation.span(),
            ),
            flat::WhenEquation::Invoke { function, span, .. } => {
                self.lower_invocation(guard, function, *span)
            }
            flat::WhenEquation::FunctionCallOutputs {
                function,
                outputs,
                span,
                origin: _,
            } => self.lower_function_call_outputs(owners, guard, function, outputs, *span),
        }
    }

    fn lower_assignment(
        &mut self,
        owners: WhenSemanticOwners,
        guard: EventGuard<'dae>,
        target: &VarName,
        value: &Expression,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let provenance = dae::DaeProvenance::source(span)?;
        let coordinate = self.request.coordinates[target];
        if let Coordinate::DiscreteReal(target) = coordinate {
            self.target_owners
                .claim_discrete_real(target, owners.source, span)?;
        }
        let value = self.lower_body_value(guard, value)?;
        lower_when_assignment(
            self.construction,
            self.discrete_values,
            owners.discrete_value,
            coordinate,
            guard,
            value,
            provenance,
        )
    }

    fn collect_selected_targets(
        &mut self,
        equations: &[flat::WhenEquation],
        targets: &mut Vec<dae::DiscreteValueTarget<'dae>>,
    ) -> Result<(), dae::DaeConstructionError> {
        for equation in equations {
            self.collect_selected_equation_targets(equation, targets)?;
        }
        Ok(())
    }

    fn collect_selected_equation_targets(
        &mut self,
        equation: &flat::WhenEquation,
        targets: &mut Vec<dae::DiscreteValueTarget<'dae>>,
    ) -> Result<(), dae::DaeConstructionError> {
        match equation {
            flat::WhenEquation::AssignElement {
                target,
                subscripts,
                span,
                ..
            } => {
                let selection = selected_when_target(self.request.flat, target, subscripts, *span)
                    .expect("analysis checked selected target identity and bounds");
                if let Coordinate::DiscreteValue(parent) =
                    self.request.functions.coordinate_instances[&selection.instance]
                {
                    let target = self.construction.discrete_value_element(
                        parent,
                        &selection.indices,
                        dae::DaeProvenance::source(*span)?,
                    )?;
                    targets.push(target);
                }
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => {
                for (_, equations) in branches {
                    self.collect_selected_targets(equations, targets)?;
                }
                if let Some(equations) = else_branch {
                    self.collect_selected_targets(equations, targets)?;
                }
            }
            _ => {}
        }
        Ok(())
    }

    fn lower_element_assignment(
        &mut self,
        owners: WhenSemanticOwners,
        guard: EventGuard<'dae>,
        target: &rumoca_core::Reference,
        subscripts: &[Subscript],
        value: &Expression,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let selection = selected_when_target(self.request.flat, target, subscripts, span)
            .expect("analysis checked selected target identity and bounds");
        let provenance = dae::DaeProvenance::source(span)?;
        let value = self.lower_body_value(guard, value)?;
        match self.request.functions.coordinate_instances[&selection.instance] {
            Coordinate::DiscreteValue(parent) => {
                let target = self.construction.discrete_value_element(
                    parent,
                    &selection.indices,
                    provenance,
                )?;
                let owner = owners.discrete_value.ok_or(
                    dae::DaeConstructionError::InvalidDiscreteTopologyPlan {
                        target: target.index(),
                        span,
                    },
                )?;
                self.discrete_values
                    .when(super::discrete_values::DiscreteWhenAssignment {
                        owner,
                        trigger: guard.trigger,
                        guard: guard.condition,
                        parent: guard.parent_activation,
                        statement: guard.statement,
                        target,
                        value,
                        branch_provenance: guard.branch_provenance,
                        action_provenance: provenance,
                    })
            }
            Coordinate::DiscreteReal(_) => {
                let reference = Expression::VarRef {
                    name: target.clone(),
                    subscripts: subscripts.to_vec(),
                    span,
                };
                let lhs = self.lower_body_value(guard, &reference)?;
                let residual = self.construction.expressions(|expressions| {
                    expressions
                        .at(provenance)
                        .binary(dae::BinaryOperator::Subtract, lhs, value)
                })?;
                self.construction.discrete(|equations| {
                    equations.when_real_assignment(
                        guard.trigger,
                        guard.condition,
                        provenance,
                        lhs,
                        residual,
                    )
                })?;
                Ok(())
            }
            _ => unreachable!("analysis admitted only discrete coordinates"),
        }
    }

    /// A value the when body reads, in the owning partition's clock scope
    /// when the body is clocked.
    fn lower_body_value(
        &mut self,
        guard: EventGuard<'dae>,
        value: &Expression,
    ) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
        match guard.owner_clock {
            Some(clock) => lower_clocked_expression(
                self.construction,
                self.request.coordinates,
                self.request.functions,
                clock,
                value,
                None,
            ),
            None => lower_expression(
                self.construction,
                self.request.coordinates,
                self.request.functions,
                value,
                None,
            ),
        }
    }

    fn lower_invocation(
        &mut self,
        guard: EventGuard<'dae>,
        function: &Expression,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let Expression::FunctionCall { name, args, .. } = function else {
            unreachable!("analysis certified an event function call")
        };
        if let Some(message) = terminal_print::terminal_print_message(self.request.flat, name, args)
        {
            let message = self.lower_body_value(guard, message)?;
            let provenance = dae::DaeProvenance::source(span)?;
            self.construction.events(|events| {
                events.print(guard.trigger, guard.condition, message, provenance)
            })?;
            return Ok(());
        }
        let arguments = args
            .iter()
            .map(|arg| self.lower_body_value(guard, arg))
            .collect::<Result<Vec<_>, _>>()?;
        lower_event_invocation(
            self.construction,
            self.request.functions,
            guard,
            (name, args),
            arguments,
            span,
        )
    }

    /// MLS §8.3.5 `(a, b) = f(x)` in a when body.
    ///
    /// The call is one canonical DAE call whose selected results are
    /// projected by ordinal, and every receiver is then assigned under the
    /// branch activation exactly like a single-target when equation. Analysis
    /// proved each receiver's type and shape and that a call with several
    /// receivers is pure, so the projections may be evaluated independently.
    fn lower_function_call_outputs(
        &mut self,
        owners: WhenSemanticOwners,
        guard: EventGuard<'dae>,
        function: &Expression,
        outputs: &[VarName],
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let Expression::FunctionCall { name, args, .. } = function else {
            unreachable!("analysis proves when function-call outputs call one function")
        };
        let key = when_function_call_key(self.request.flat, outputs, span)
            .expect("analysis checked the receiver InstanceIds");
        let plan = &self.request.function_calls[&key];
        let selected = self.request.functions.select(
            name,
            args,
            self.request.functions.shapes.model_values(),
            span,
        )?;
        let arguments = args
            .iter()
            .map(|argument| self.lower_body_value(guard, argument))
            .collect::<Result<Vec<_>, _>>()?;
        let provenance = dae::DaeProvenance::source(span)?;
        let receivers = plan
            .outputs()
            .iter()
            .enumerate()
            .filter_map(|(ordinal, output)| output.as_ref().map(|output| (ordinal, output)))
            .collect::<Vec<_>>();
        let values = self.construction.expressions(|expressions| {
            expressions.at(provenance).call_results(
                selected,
                receivers.iter().map(|(ordinal, _)| *ordinal),
                arguments.iter().copied(),
            )
        })?;
        for ((_, output), value) in receivers.into_iter().zip(values) {
            for (target, projection) in output.receivers() {
                self.lower_call_receiver(owners, guard, target, value, projection, span)?;
            }
        }
        Ok(())
    }

    fn lower_call_receiver(
        &mut self,
        owners: WhenSemanticOwners,
        guard: EventGuard<'dae>,
        target: &VarName,
        mut value: dae::ExprId<'dae>,
        projection: &[usize],
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let provenance = dae::DaeProvenance::source(span)?;
        for ordinal in projection {
            value = self
                .construction
                .expressions(|expressions| expressions.at(provenance).field(value, *ordinal))?;
        }
        let coordinate = self.request.coordinates[target];
        if let Coordinate::DiscreteReal(target) = coordinate {
            self.target_owners
                .claim_discrete_real(target, owners.source, span)?;
        }
        lower_when_assignment(
            self.construction,
            self.discrete_values,
            owners.discrete_value,
            coordinate,
            guard,
            value,
            provenance,
        )
    }
    fn lower_reinit(
        &mut self,
        source_owner: WhenSourceOwner,
        guard: EventGuard<'dae>,
        state: &VarName,
        value: &Expression,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let Coordinate::State(state) = self.request.coordinates[state] else {
            unreachable!("analysis accepts only state reinitialization")
        };
        self.target_owners.claim_state(state, source_owner, span)?;
        let value = lower_expression(
            self.construction,
            self.request.coordinates,
            self.request.functions,
            value,
            None,
        )?;
        let provenance = dae::DaeProvenance::source(span)?;
        self.construction.events(|events| {
            events.reinitialize(guard.trigger, guard.condition, state, value, provenance)
        })?;
        Ok(())
    }

    fn lower_assert(
        &mut self,
        guard: EventGuard<'dae>,
        condition: &Expression,
        message: &Expression,
        level: Option<&Expression>,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let provenance = dae::DaeProvenance::source(span)?;
        if settled_assertion_level(level, span)? == dae::AssertionLevel::Warning {
            let holds = lower_expression(
                self.construction,
                self.request.coordinates,
                self.request.functions,
                condition,
                None,
            )?;
            let message = lower_expression(
                self.construction,
                self.request.coordinates,
                self.request.functions,
                message,
                None,
            )?;
            self.construction.events(|events| {
                events.warning(guard.trigger, guard.condition, holds, message, provenance)
            })?;
            return Ok(());
        }
        let condition = self.lower_body_condition(guard, condition, span)?;
        let failed = negate_condition(self.construction, condition, span)?;
        let action_guard =
            combine_conditions(self.construction, guard.condition, failed, false, span)?;
        let message = lower_expression(
            self.construction,
            self.request.coordinates,
            self.request.functions,
            message,
            None,
        )?;
        self.construction
            .events(|events| events.assert(guard.trigger, action_guard, message, provenance))?;
        Ok(())
    }

    fn lower_terminate(
        &mut self,
        guard: EventGuard<'dae>,
        message: &Expression,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let message = lower_expression(
            self.construction,
            self.request.coordinates,
            self.request.functions,
            message,
            None,
        )?;
        let provenance = dae::DaeProvenance::source(span)?;
        self.construction.events(|events| {
            events.terminate(guard.trigger, guard.condition, message, provenance)
        })?;
        Ok(())
    }
}

/// An empty call may discard returned values or have no declared results.
/// In both cases the original call belongs to the current event activation.
pub(super) fn lower_event_invocation<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    functions: &FunctionRegistry<'_, 'dae>,
    guard: EventGuard<'dae>,
    (name, args): (&rumoca_core::Reference, &[Expression]),
    arguments: Vec<dae::ExprId<'dae>>,
    span: Span,
) -> Result<(), dae::DaeConstructionError> {
    let (key, function) =
        functions.select_with_key(name, args, functions.shapes.model_values(), span)?;
    let certificate = functions
        .shapes
        .certificate(&key)
        .expect("the selected specialization is certified");
    let provenance = dae::DaeProvenance::source(span)?;
    if certificate.results.is_empty() {
        construction.events(|events| {
            events.procedure(
                guard.trigger,
                guard.condition,
                function,
                &arguments,
                provenance,
            )
        })?;
    } else {
        let call = construction
            .expressions(|expressions| expressions.at(provenance).call(function, 0, arguments))?;
        construction
            .events(|events| events.invoke(guard.trigger, guard.condition, call, provenance))?;
    }
    Ok(())
}

pub(super) fn lower_when_assignment<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    discrete_owner: Option<DiscreteValueOwnerHandle>,
    target: Coordinate<'dae>,
    guard: EventGuard<'dae>,
    value: dae::ExprId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    match target {
        Coordinate::DiscreteReal(target) => {
            let lhs = construction.expressions(|expressions| {
                expressions
                    .at(provenance)
                    .coordinate(dae::CoordinateInput::DiscreteReal(target))
            })?;
            let residual = generated_residual(construction, provenance, lhs, value)?;
            construction.discrete(|discrete| {
                if guard.always {
                    discrete.real_equation(provenance, |equation| equation.residual(residual))
                } else {
                    discrete.when_real_assignment(
                        guard.trigger,
                        guard.condition,
                        provenance,
                        lhs,
                        residual,
                    )
                }
            })?;
            Ok(())
        }
        Coordinate::DiscreteValue(target) => {
            let owner = discrete_owner
                .expect("a discrete-value event assignment has one semantic B.1c owner");
            if guard.always {
                discrete_values.always(owner, target, value, guard.branch_provenance, provenance)
            } else {
                discrete_values.when(super::discrete_values::DiscreteWhenAssignment {
                    owner,
                    trigger: guard.trigger,
                    guard: guard.condition,
                    parent: guard.parent_activation,
                    statement: guard.statement,
                    target: target.into(),
                    value,
                    branch_provenance: guard.branch_provenance,
                    action_provenance: provenance,
                })
            }
        }
        _ => unreachable!("analysis accepts only discrete when targets"),
    }
}

impl<'shape, 'dae> WhenLowering<'_, '_, 'shape, 'dae> {
    fn lower_conditional(
        &mut self,
        owners: WhenSemanticOwners,
        parent: EventGuard<'dae>,
        branches: &[(Expression, Vec<flat::WhenEquation>)],
        else_branch: Option<&[flat::WhenEquation]>,
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        // A conditional that selects clock structure is decided at translation
        // (MLS §16.7), exactly as clock analysis decided which of its arms'
        // conversions relate partitions; only the selected arm is built.
        if let Some(selected) = self.statically_selected_clock_structure(branches, else_branch) {
            return self.lower_equations(owners, parent, selected);
        }
        let mut previous = None;
        for (condition, equations) in branches {
            previous = Some(
                self.lower_conditional_branch(owners, parent, previous, condition, equations)?,
            );
        }
        if let Some(equations) = else_branch.filter(|branch| !branch.is_empty()) {
            self.lower_conditional_else(owners, parent, previous, equations, span)?;
        }
        Ok(())
    }

    /// The condition of an `if` inside a `when` body.
    ///
    /// In a clocked body the condition is a clocked Boolean value of the
    /// partition (MLS §16.2.1): it reads the partition's `previous` and
    /// clocked coordinates and is evaluated once at the tick, so it is lowered
    /// in the partition's clock scope. MLS §8.5 gives every when body
    /// implicit `noEvent`, so its condition owns no activation relation.
    fn lower_body_condition(
        &mut self,
        parent: EventGuard<'dae>,
        condition: &Expression,
        span: Span,
    ) -> Result<dae::ConditionId<'dae>, dae::DaeConstructionError> {
        let value = self.lower_body_value(parent, condition)?;
        let provenance = dae::DaeProvenance::source(span)?;
        let lowered = self
            .construction
            .conditions(|conditions| conditions.reserve(provenance))?;
        self.construction.conditions(|conditions| {
            conditions.define(lowered, dae::ConditionInput::Discrete(value), provenance)
        })?;
        Ok(lowered)
    }

    /// The arm a clock-structure conditional selects under the parameter
    /// values, or `None` when the conditional is an ordinary run-time branch.
    fn statically_selected_clock_structure<'equations>(
        &self,
        branches: &'equations [(Expression, Vec<flat::WhenEquation>)],
        else_branch: Option<&'equations [flat::WhenEquation]>,
    ) -> Option<&'equations [flat::WhenEquation]> {
        if !when_conditional_selects_clock_structure(self.request.flat, branches, else_branch) {
            return None;
        }
        for (condition, equations) in branches {
            if eval_expr(condition, self.request.functions.constants)
                .ok()?
                .as_bool()?
            {
                return Some(equations);
            }
        }
        Some(else_branch.unwrap_or_default())
    }

    fn lower_conditional_branch(
        &mut self,
        owners: WhenSemanticOwners,
        parent: EventGuard<'dae>,
        previous: Option<dae::ConditionId<'dae>>,
        condition: &Expression,
        equations: &[flat::WhenEquation],
    ) -> Result<dae::ConditionId<'dae>, dae::DaeConstructionError> {
        let branch_span = condition
            .span()
            .expect("analysis proves conditional when provenance");
        let condition = self.lower_body_condition(parent, condition, branch_span)?;
        let available = match previous {
            Some(previous) => {
                let not_previous = negate_condition(self.construction, previous, branch_span)?;
                combine_conditions(
                    self.construction,
                    condition,
                    not_previous,
                    false,
                    branch_span,
                )?
            }
            None => condition,
        };
        let guard_condition = combine_conditions(
            self.construction,
            parent.condition,
            available,
            false,
            branch_span,
        )?;
        let guard = EventGuard {
            trigger: parent.trigger,
            condition: guard_condition,
            owner_clock: parent.owner_clock,
            branch_provenance: dae::DaeProvenance::source(branch_span)?,
            always: false,
            parent_activation: Some(ParentActivation::When {
                trigger: parent.trigger,
                guard: parent.condition,
            }),
            statement: parent.statement,
        };
        self.lower_equations(owners, guard, equations)?;
        match previous {
            Some(previous) => {
                combine_conditions(self.construction, previous, condition, true, branch_span)
            }
            None => Ok(condition),
        }
    }

    fn lower_conditional_else(
        &mut self,
        owners: WhenSemanticOwners,
        parent: EventGuard<'dae>,
        previous: Option<dae::ConditionId<'dae>>,
        equations: &[flat::WhenEquation],
        span: Span,
    ) -> Result<(), dae::DaeConstructionError> {
        let condition = match previous {
            Some(previous) => {
                let available = negate_condition(self.construction, previous, span)?;
                combine_conditions(self.construction, parent.condition, available, false, span)?
            }
            None => parent.condition,
        };
        let guard = EventGuard {
            trigger: parent.trigger,
            condition,
            owner_clock: parent.owner_clock,
            branch_provenance: dae::DaeProvenance::source(span)?,
            always: false,
            parent_activation: Some(ParentActivation::When {
                trigger: parent.trigger,
                guard: parent.condition,
            }),
            statement: parent.statement,
        };
        self.lower_equations(owners, guard, equations)
    }
}
