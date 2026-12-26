use super::*;

pub(super) fn lower_equation_systems<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    discrete_values: &mut DiscreteValueStaging<'dae>,
    flat: &flat::Model,
    analysis: &Analysis,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
) -> Result<(), dae::DaeConstructionError> {
    let continuous_excluded_families = analysis
        .derived_parameter_families
        .union(&analysis.scalar_owned_families)
        .copied()
        .collect::<HashSet<_>>();
    let initial_excluded_families = initial_excluded_families(analysis);
    let mut excluded_equation_rows = analysis.continuous_family_rows.clone();
    excluded_equation_rows.extend(&analysis.clock_equation_rows);
    excluded_equation_rows.extend(&analysis.derived_parameter_rows);
    let no_clocked_owners = HashMap::new();
    let no_semi_linear_rules = SemiLinearRules::default();
    let no_aggregate_connections = AggregateDiscreteConnections::default();
    let mut excluded_initial_rows = analysis.initialization_family_rows.clone();
    excluded_initial_rows.extend(&analysis.initial_discrete_equation_rows);
    excluded_initial_rows.extend(
        analysis
            .initial_parameter_equations
            .iter()
            .map(|definition| definition.row),
    );
    lower_equations(
        construction,
        discrete_values,
        coordinates,
        functions,
        EquationRows {
            flat,
            equations: &flat.equations,
            excluded: &excluded_equation_rows,
            records: &analysis.record_equations,
            multi_output: &analysis.multi_output_equations,
            roles: &analysis.roles,
            connection_ranks: &analysis.discrete_connection_ranks,
            aggregate_connections: &analysis.aggregate_discrete_connections,
            topology: &analysis.discrete_value_topology,
            clocked_owners: &analysis.clocked_equation_owners,
            clocks,
            semi_linear: &analysis.semi_linear_rules,
            initialization: false,
        },
    )?;
    lower_structured_equations(
        construction,
        discrete_values,
        coordinates,
        functions,
        StructuredEquationRows {
            equations: &flat.equations,
            families: analysis.templates.continuous(flat),
            excluded_families: &continuous_excluded_families,
            environment: Some(StructuredEquationEnvironment {
                semi_linear: &analysis.semi_linear_rules,
                flat,
                roles: &analysis.roles,
                topology: &analysis.discrete_value_topology,
                connection_ranks: &analysis.discrete_connection_ranks,
                aggregate_connections: &analysis.aggregate_discrete_connections,
                clocked_owners: &analysis.clocked_equation_owners,
                clocks,
            }),
            initialization: false,
        },
    )?;
    lower_equations(
        construction,
        discrete_values,
        coordinates,
        functions,
        EquationRows {
            flat,
            equations: &flat.initial_equations,
            excluded: &excluded_initial_rows,
            records: &analysis.initial_record_equations,
            multi_output: &analysis.initial_multi_output_equations,
            roles: &analysis.roles,
            connection_ranks: &analysis.discrete_connection_ranks,
            aggregate_connections: &no_aggregate_connections,
            topology: &analysis.discrete_value_topology,
            clocked_owners: &no_clocked_owners,
            clocks,
            // MLS §3.7.4.5's rules are stated for the model equations; an
            // initial equation is lowered exactly as written.
            semi_linear: &no_semi_linear_rules,
            initialization: true,
        },
    )?;
    lower_structured_equations(
        construction,
        discrete_values,
        coordinates,
        functions,
        StructuredEquationRows {
            equations: &flat.initial_equations,
            families: analysis.templates.initialization(flat),
            excluded_families: &initial_excluded_families,
            environment: None,
            initialization: true,
        },
    )?;
    lower_initial_algorithm_states(construction, coordinates, functions, analysis)
}

fn lower_initial_algorithm_states<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    analysis: &Analysis,
) -> Result<(), dae::DaeConstructionError> {
    let mut states = analysis.initial_state_values.iter().collect::<Vec<_>>();
    states.sort_by(|(left, _), (right, _)| left.as_str().cmp(right.as_str()));
    for (target, value) in states {
        let Some(coordinate @ Coordinate::State(_)) = coordinates.get(target).copied() else {
            return Err(dae::DaeConstructionError::InvalidVariableRole {
                name: target.clone(),
                span: value.span,
            });
        };
        let owner =
            dae::DaeProvenance::generated(dae::DaeGeneration::AlgorithmEquation, value.span)?;
        let lhs = construction
            .expressions(|expressions| expressions.at(owner).coordinate(coordinate.current()))?;
        let rhs = lower_expression(
            construction,
            coordinates,
            functions,
            &value.expression,
            None,
        )?;
        let residual = generated_residual(construction, owner, lhs, rhs)?;
        construction
            .initialization(|system| system.component_value_equation(owner, residual, None))?;
    }
    Ok(())
}

pub(super) fn lower_equation_expression<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    owner_clock: Option<dae::ClockId<'dae>>,
    expression: &Expression,
    generated_root: Option<dae::DaeGeneration>,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let normalized = normalize_conditional_residual(expression);
    let expression = normalized.as_ref().unwrap_or(expression);
    let generated_root = normalized
        .is_some()
        .then_some(dae::DaeGeneration::ConditionLowering)
        .or(generated_root);
    match owner_clock {
        Some(clock) => lower_clocked_expression(
            construction,
            coordinates,
            functions,
            clock,
            expression,
            generated_root,
        ),
        None => lower_expression(
            construction,
            coordinates,
            functions,
            expression,
            generated_root,
        ),
    }
}

/// Initialization families that own none of their rows: families of typed
/// initial discrete-value definitions and families whose rows keep their
/// scalar owners (whole-record equalities, MLS 3.7 §10.6.1, and binder-selected
/// branches).
fn initial_excluded_families(analysis: &Analysis) -> HashSet<usize> {
    analysis
        .initial_discrete_families
        .union(&analysis.initial_scalar_owned_families)
        .copied()
        .collect()
}
