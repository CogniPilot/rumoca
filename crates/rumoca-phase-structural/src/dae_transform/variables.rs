//! Reserve and define the rebuilt variables, carrying the demotion decision.
//!
//! Reservation is where a proved role change actually happens: a selected
//! state can become algebraic, while requested coordinates and Pantelides
//! frontier algebraics can become states. Other variables keep their source role.
//! [`TargetVariable`] records the resulting role so later stages can translate
//! coordinates without re-deriving the decision, and definition replays the
//! full attribute set once the rebuilt expressions backing them exist.

use rumoca_ir_dae as dae;

pub(super) enum TargetVariable<'dae> {
    Parameter(dae::ParameterId<'dae>),
    Input(dae::InputId<'dae>),
    State(dae::StateId<'dae>),
    Algebraic(dae::AlgebraicId<'dae>),
    DiscreteReal(dae::DiscreteRealId<'dae>),
    DiscreteValue(dae::DiscreteValueId<'dae>),
}

impl Copy for TargetVariable<'_> {}

impl Clone for TargetVariable<'_> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<'dae> TargetVariable<'dae> {
    pub(super) fn variable(self) -> dae::VariableId<'dae> {
        match self {
            Self::Parameter(id) => id.into(),
            Self::Input(id) => id.into(),
            Self::State(id) => id.into(),
            Self::Algebraic(id) => id.into(),
            Self::DiscreteReal(id) => id.into(),
            Self::DiscreteValue(id) => id.into(),
        }
    }
}

/// The representative coordinate an eliminated alias member reads through.
#[derive(Clone, Copy)]
pub(super) struct ValueAlias<'dae> {
    pub(super) representative: TargetVariable<'dae>,
    pub(super) negated: bool,
}

/// The derivative of a state declared algebraic in this reconstruction.
#[derive(Clone, Copy)]
pub(super) enum DemotedDerivative<'dae> {
    Inert,
    Alias {
        anchor: dae::StateId<'dae>,
        negated: bool,
    },
}

pub(super) struct ReservedVariable<'dae> {
    pub(super) identity: TargetVariable<'dae>,
    pub(super) derivative_alias: Option<dae::AlgebraicId<'dae>>,
    /// STRUCT-T02: every read of this coordinate is replaced by its class
    /// representative, negated when the alias is a negation.
    pub(super) value_alias: Option<ValueAlias<'dae>>,
    /// STRUCT-T10(a): every read of this parameter is replaced by its value.
    pub(super) folded: Option<std::sync::Arc<super::evaluable_parameters::FoldedValue>>,
    pub(super) demoted_derivative: Option<DemotedDerivative<'dae>>,
    pub(super) formal_derivatives: Vec<dae::AlgebraicId<'dae>>,
    pub(super) instance_binding: Option<dae::ExprId<'dae>>,
    reservation: Option<dae::VariableReservation<'dae>>,
}

pub(super) fn reserve_variables<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    types: &[dae::ValueTypeId<'target>],
    demoted: &[u32],
    promoted: &[u32],
) -> Result<Vec<ReservedVariable<'target>>, dae::DaeConstructionError> {
    target.variables(|variables| {
        source
            .variables()
            .map(|(_, variable)| {
                reserve_variable(
                    variables,
                    variable,
                    types[variable.value_type_id().index() as usize],
                    demoted,
                    promoted,
                )
            })
            .collect()
    })
}

fn reserve_variable<'target>(
    variables: &mut dae::Variables<'_, 'target>,
    variable: dae::VariableView<'_>,
    value_type: dae::ValueTypeId<'target>,
    demoted: &[u32],
    promoted: &[u32],
) -> Result<ReservedVariable<'target>, dae::DaeConstructionError> {
    let name = variable.name().clone();
    let declaration = variable.declaration();
    let (identity, reservation) = match variable.role() {
        dae::VariableRole::Parameter => {
            let (id, reservation) = variables.reserve_parameter(name, value_type, declaration)?;
            (TargetVariable::Parameter(id), reservation)
        }
        dae::VariableRole::Constant => {
            let (id, reservation) = variables.reserve_constant(name, value_type, declaration)?;
            (TargetVariable::Parameter(id), reservation)
        }
        dae::VariableRole::Input => {
            let variability = input_variability(variable.variability());
            let (id, reservation) =
                variables.reserve_input(name, value_type, variability, declaration)?;
            (TargetVariable::Input(id), reservation)
        }
        dae::VariableRole::State if demoted.contains(&variable.id().index()) => {
            let (id, reservation) = variables.reserve_algebraic(name, value_type, declaration)?;
            (TargetVariable::Algebraic(id), reservation)
        }
        dae::VariableRole::State => {
            let (id, reservation) = variables.reserve_state(name, value_type, declaration)?;
            (TargetVariable::State(id), reservation)
        }
        dae::VariableRole::Algebraic | dae::VariableRole::Output
            if promoted.contains(&variable.id().index()) =>
        {
            let (id, reservation) = variables.reserve_state(name, value_type, declaration)?;
            (TargetVariable::State(id), reservation)
        }
        dae::VariableRole::Algebraic => {
            let (id, reservation) = variables.reserve_algebraic(name, value_type, declaration)?;
            (TargetVariable::Algebraic(id), reservation)
        }
        dae::VariableRole::Output => {
            let (id, reservation) = variables.reserve_output(name, value_type, declaration)?;
            (TargetVariable::Algebraic(id), reservation)
        }
        dae::VariableRole::DiscreteReal => {
            let (id, reservation) =
                variables.reserve_discrete_real(name, value_type, declaration)?;
            (TargetVariable::DiscreteReal(id), reservation)
        }
        dae::VariableRole::DiscreteValue => {
            let (id, reservation) =
                variables.reserve_discrete_value(name, value_type, declaration)?;
            (TargetVariable::DiscreteValue(id), reservation)
        }
    };
    Ok(ReservedVariable {
        identity,
        derivative_alias: None,
        value_alias: None,
        folded: None,
        demoted_derivative: None,
        formal_derivatives: Vec::new(),
        instance_binding: None,
        reservation: Some(reservation),
    })
}

fn input_variability(variability: dae::ExpressionVariability) -> dae::InputVariability {
    if variability == dae::ExpressionVariability::Continuous {
        dae::InputVariability::Continuous
    } else {
        dae::InputVariability::Discrete
    }
}

pub(super) fn define_variables<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    variables: &mut [ReservedVariable<'target>],
) -> Result<(), dae::DaeConstructionError> {
    target.variables(|target| {
        for ((_, source), reserved) in source.variables().zip(variables) {
            let Some(reservation) = reserved.reservation.take() else {
                continue;
            };
            define_variable(
                target,
                source,
                reservation,
                reserved.instance_binding,
                |id| expressions[id.index() as usize],
            )?;
        }
        Ok(())
    })
}

/// Define static variables as soon as every expression backing their
/// attributes has been replayed.
///
/// Compact shaped builtins derive their extents by following parameter
/// bindings. Replaying the expression arena behind a wall of still-reserved
/// variables would therefore discard a fact the source construction already
/// established. Structural reconstruction calls this at the same expression
/// milestones encoded by the source arena, so the ordinary checked builtin
/// constructor can derive the fact again.
pub(super) fn define_static_variables_at<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    rebuilt: &[Option<dae::ExprId<'target>>],
    variables: &mut [ReservedVariable<'target>],
    indices: &[usize],
) -> Result<(), dae::DaeConstructionError> {
    target.variables(|target| {
        for &index in indices {
            let source_id = source
                .variable_id(index)
                .expect("finalized static-variable ordinal resolves");
            let source = source
                .variable(source_id)
                .expect("finalized static-variable identity resolves");
            let reservation = variables[index]
                .reservation
                .take()
                .expect("static variable is defined at exactly one replay milestone");
            define_variable(
                target,
                source,
                reservation,
                variables[index].instance_binding,
                |id| {
                    rebuilt[id.index() as usize].expect(
                        "static-variable attribute expression was replayed at its milestone",
                    )
                },
            )?;
        }
        Ok(())
    })
}

fn define_variable<'target>(
    target: &mut dae::Variables<'_, 'target>,
    source: dae::VariableView<'_>,
    reservation: dae::VariableReservation<'target>,
    instance_binding: Option<dae::ExprId<'target>>,
    expression: impl Fn(dae::ExprId<'_>) -> dae::ExprId<'target>,
) -> Result<(), dae::DaeConstructionError> {
    let attributes = dae::VariableAttributes {
        component_ref: source.component_reference().cloned(),
        binding: instance_binding.or_else(|| source.binding().map(&expression)),
        table_clock: source.table_clock().map(|clock| clock.map(&expression)),
        start: source.start().map(&expression),
        start_confidence: source.start_confidences().to_vec(),
        fixed: source.fixed().map(<[bool]>::to_vec),
        min: source.minimum().map(&expression),
        max: source.maximum().map(&expression),
        nominal: source.nominal().map(expression),
        unit: source.unit().map(str::to_owned),
        display_unit: source.display_unit().map(str::to_owned),
        state_select: source.state_select(),
        description: source.description().map(str::to_owned),
        enumeration: source.enumeration().cloned(),
        physical: source.physical().clone(),
        causality: source.causality(),
        declared_causality: source.declared_causality(),
        is_tunable: instance_binding.is_none() && source.is_tunable(),
        is_held: source.is_held(),
        evaluable: source.is_evaluable(),
        origin: source.origin(),
    };
    target.define(reservation, attributes, source.declaration())
}

/// The coordinate input that reads an alias representative.
pub(super) fn value_alias_coordinate(alias: ValueAlias<'_>) -> dae::CoordinateInput<'_> {
    match alias.representative {
        TargetVariable::State(id) => dae::CoordinateInput::State(id),
        TargetVariable::Algebraic(id) => dae::CoordinateInput::Algebraic(id),
        _ => unreachable!("an alias representative is a continuous state or algebraic"),
    }
}
