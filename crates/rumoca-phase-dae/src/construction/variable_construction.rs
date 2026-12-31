mod plan;
mod start_confidence;

use super::*;

pub(super) use plan::{VariableConstructionPlan, plan_variable_construction};

pub(super) struct VariableIdentityPass<'flat, 'dae> {
    pub(super) coordinates: ModelCoordinates<'dae>,
    pub(super) reserved: Vec<Option<ReservedVariable<'flat, 'dae>>>,
}

pub(super) fn insert_variable_identities<'flat, 'dae>(
    flat: &'flat flat::Model,
    analysis: &Analysis,
    construction: &mut dae::DaeConstruction<'dae>,
    value_types: &HashMap<VarName, dae::ValueTypeId<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    plan: &VariableConstructionPlan,
    table_bindings: &native_tables::TableBindings<'_>,
) -> Result<VariableIdentityPass<'flat, 'dae>, dae::DaeConstructionError> {
    let mut coordinates = ModelCoordinates::new();
    let mut reserved = (0..flat.variables.len()).map(|_| None).collect::<Vec<_>>();
    for (source_ordinal, (name, variable)) in flat.variables.iter().enumerate() {
        let Some(role) = analysis.roles[name].runtime() else {
            continue;
        };
        let provenance = dae::DaeProvenance::source(variable.source_span)?;
        let value_type = value_types[name];
        let scalar_type = effective_variable_scalar_type(flat, variable)
            .expect("analysis accepts only primitive value types");
        if !plan
            .variable(source_ordinal)
            .requires_reservation(source_ordinal)
        {
            let coordinate = insert_complete_variable(
                construction,
                VariableDefinitionContext {
                    flat,
                    coordinates: &coordinates,
                    functions,
                    assigned_discrete_targets: &analysis.assigned_discrete_targets,
                    derived_parameters: &analysis.derived_parameters,
                    initial_parameters: &analysis.initial_parameters,
                    evaluable_parameters: &analysis.evaluable_parameters,
                    table_bindings,
                },
                VariableSpec {
                    flat: variable,
                    role,
                    scalar_type,
                    value_type,
                },
            )?;
            coordinates.insert(variable, coordinate);
            continue;
        }
        let (coordinate, definition) =
            reserve_variable_identity(construction, variable, role, value_type, provenance)?;
        coordinates.insert(variable, coordinate);
        reserved[source_ordinal] = Some(ReservedVariable {
            flat: variable,
            role,
            scalar_type,
            value_type,
            definition,
        });
    }
    Ok(VariableIdentityPass {
        coordinates,
        reserved,
    })
}

fn reserve_variable_identity<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    variable: &flat::Variable,
    role: RuntimeVariableRole,
    value_type: dae::ValueTypeId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<(Coordinate<'dae>, dae::VariableReservation<'dae>), dae::DaeConstructionError> {
    construction.variables(|variables| match role {
        RuntimeVariableRole::Parameter => {
            let (id, definition) =
                variables.reserve_parameter(variable.name.clone(), value_type, provenance)?;
            Ok((Coordinate::Parameter(id), definition))
        }
        RuntimeVariableRole::Constant => {
            let (id, definition) =
                variables.reserve_constant(variable.name.clone(), value_type, provenance)?;
            Ok((Coordinate::Parameter(id), definition))
        }
        RuntimeVariableRole::Input => {
            let (id, definition) = variables.reserve_input(
                variable.name.clone(),
                value_type,
                planned_input_variability(variable),
                provenance,
            )?;
            Ok((Coordinate::Input(id), definition))
        }
        RuntimeVariableRole::State => {
            let (id, definition) =
                variables.reserve_state(variable.name.clone(), value_type, provenance)?;
            Ok((Coordinate::State(id), definition))
        }
        RuntimeVariableRole::Algebraic => {
            let (id, definition) =
                variables.reserve_algebraic(variable.name.clone(), value_type, provenance)?;
            Ok((Coordinate::Algebraic(id), definition))
        }
        RuntimeVariableRole::Output => {
            let (id, definition) =
                variables.reserve_output(variable.name.clone(), value_type, provenance)?;
            Ok((Coordinate::Algebraic(id), definition))
        }
        RuntimeVariableRole::DiscreteReal => {
            let (id, definition) =
                variables.reserve_discrete_real(variable.name.clone(), value_type, provenance)?;
            Ok((Coordinate::DiscreteReal(id), definition))
        }
        RuntimeVariableRole::DiscreteValue => {
            let (id, definition) =
                variables.reserve_discrete_value(variable.name.clone(), value_type, provenance)?;
            Ok((Coordinate::DiscreteValue(id), definition))
        }
    })
}

pub(super) fn define_reserved_variables<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    context: VariableDefinitionContext<'_, 'dae>,
    plan: &VariableConstructionPlan,
    mut reserved: Vec<Option<ReservedVariable<'_, 'dae>>>,
) -> Result<(), dae::DaeConstructionError> {
    for component in plan.definition_components() {
        for &source_ordinal in &component.members {
            let Some(reserved) = reserved[source_ordinal].take() else {
                continue;
            };
            define_reserved_variable(construction, context, reserved)?;
        }
    }
    debug_assert!(reserved.iter().all(Option::is_none));
    Ok(())
}

/// Everything a variable definition reads besides the variable itself.
#[derive(Clone, Copy)]
pub(super) struct VariableDefinitionContext<'scope, 'dae> {
    pub(super) flat: &'scope flat::Model,
    pub(super) coordinates: &'scope HashMap<VarName, Coordinate<'dae>>,
    pub(super) functions: &'scope FunctionRegistry<'scope, 'dae>,
    pub(super) assigned_discrete_targets: &'scope HashSet<VarName>,
    pub(super) derived_parameters: &'scope HashMap<VarName, DerivedParameterPlan>,
    /// `fixed = false` parameters an initial algorithm determines (MLS §8.6).
    pub(super) initial_parameters: &'scope HashMap<VarName, Expression>,
    /// Parameters STRUCT-T10(a) may fold (MLS §18.6).
    pub(super) evaluable_parameters: &'scope HashSet<VarName>,
    /// The one-based id of each native table handle (MLS §12.9.7).
    pub(super) table_bindings: &'scope native_tables::TableBindings<'scope>,
}

#[derive(Clone, Copy)]
struct VariableSpec<'flat, 'dae> {
    flat: &'flat flat::Variable,
    role: RuntimeVariableRole,
    scalar_type: dae::ScalarType,
    value_type: dae::ValueTypeId<'dae>,
}

fn define_reserved_variable<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    context: VariableDefinitionContext<'_, 'dae>,
    reserved: ReservedVariable<'_, 'dae>,
) -> Result<(), dae::DaeConstructionError> {
    let declaration = dae::DaeProvenance::source(reserved.flat.source_span)?;
    let attributes = lower_variable_attributes(
        construction,
        context,
        VariableSpec {
            flat: reserved.flat,
            role: reserved.role,
            scalar_type: reserved.scalar_type,
            value_type: reserved.value_type,
        },
    )?;
    construction
        .variables(|variables| variables.define(reserved.definition, attributes, declaration))
}

fn insert_complete_variable<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    context: VariableDefinitionContext<'_, 'dae>,
    variable: VariableSpec<'_, 'dae>,
) -> Result<Coordinate<'dae>, dae::DaeConstructionError> {
    let declaration = dae::DaeProvenance::source(variable.flat.source_span)?;
    let attributes = lower_variable_attributes(construction, context, variable)?;
    construction.variables(|variables| match variable.role {
        RuntimeVariableRole::Parameter => variables
            .parameter(
                variable.flat.name.clone(),
                variable.value_type,
                declaration,
                attributes,
            )
            .map(Coordinate::Parameter),
        RuntimeVariableRole::Constant => variables
            .constant(
                variable.flat.name.clone(),
                variable.value_type,
                declaration,
                attributes,
            )
            .map(Coordinate::Parameter),
        RuntimeVariableRole::Input => variables
            .input(
                variable.flat.name.clone(),
                variable.value_type,
                planned_input_variability(variable.flat),
                declaration,
                attributes,
            )
            .map(Coordinate::Input),
        RuntimeVariableRole::State => variables
            .state(
                variable.flat.name.clone(),
                variable.value_type,
                declaration,
                attributes,
            )
            .map(Coordinate::State),
        RuntimeVariableRole::Algebraic => variables
            .algebraic(
                variable.flat.name.clone(),
                variable.value_type,
                declaration,
                attributes,
            )
            .map(Coordinate::Algebraic),
        RuntimeVariableRole::Output => variables
            .output(
                variable.flat.name.clone(),
                variable.value_type,
                declaration,
                attributes,
            )
            .map(Coordinate::Algebraic),
        RuntimeVariableRole::DiscreteReal => variables
            .discrete_real(
                variable.flat.name.clone(),
                variable.value_type,
                declaration,
                attributes,
            )
            .map(Coordinate::DiscreteReal),
        RuntimeVariableRole::DiscreteValue => variables
            .discrete_value(
                variable.flat.name.clone(),
                variable.value_type,
                declaration,
                attributes,
            )
            .map(Coordinate::DiscreteValue),
    })
}

fn lower_variable_attributes<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    context: VariableDefinitionContext<'_, 'dae>,
    variable: VariableSpec<'_, 'dae>,
) -> Result<dae::VariableAttributes<'dae>, dae::DaeConstructionError> {
    let binding = lower_variable_binding(construction, context, variable)?;
    // A native table handle is folded to its opaque integer id by the binding
    // above; its declared `start` is the same ExternalObject constructor call,
    // which is not numeric, so no start attribute is materialized for it.
    let table = context.table_bindings.get(&variable.flat.name);
    let is_native_table_handle = table.is_some();
    let table_clock = table
        .and_then(|binding| binding.clock)
        .map(|clock| {
            clock.try_map(|operand| {
                lower_variable_attribute_expression(construction, context, variable, operand)
            })
        })
        .transpose()?;
    let start = if is_native_table_handle {
        None
    } else if variable.flat.start.is_none() && needs_default_start(variable) {
        Some(default_start_expression(
            construction,
            variable.scalar_type,
            variable.flat.source_span,
        )?)
    } else {
        lower_optional_variable_attribute(
            construction,
            context,
            variable,
            variable.flat.start.as_ref(),
        )?
    };
    let mut attribute =
        |value| lower_optional_variable_attribute(construction, context, variable, value);
    let min = attribute(variable.flat.min.as_ref())?;
    let max = attribute(variable.flat.max.as_ref())?;
    let nominal = attribute(variable.flat.nominal.as_ref())?;
    let derived_parameter = context.derived_parameters.contains_key(&variable.flat.name)
        || context.initial_parameters.contains_key(&variable.flat.name);
    let input = context
        .flat
        .initialization_inputs
        .get(&variable.flat.instance_id)
        .copied();
    let causality = if input.is_some() {
        dae::VariableCausality::Local
    } else if derived_parameter {
        dae::VariableCausality::CalculatedParameter
    } else {
        variable_causality(variable.flat, variable.role, context.flat)
    };
    Ok(dae::VariableAttributes {
        component_ref: variable.flat.component_ref.clone(),
        binding,
        table_clock,
        start,
        start_confidence: start_confidence::start_confidence(context.flat, variable.flat)
            .filter(|_| !is_native_table_handle)
            .map(Some)
            .into_iter()
            .collect(),
        fixed: variable.flat.fixed.clone(),
        min,
        max,
        nominal,
        unit: variable.flat.unit.clone(),
        display_unit: variable.flat.display_unit.clone(),
        state_select: variable.flat.state_select,
        description: variable.flat.description.clone(),
        enumeration: enumeration_declaration(context.flat, variable.flat),
        physical: dae::PhysicalAttributes {
            flow: variable.flat.flow,
            stream: variable.flat.stream,
            quantity: variable.flat.quantity.clone(),
            type_name: context
                .flat
                .variable_declared_type_names
                .get(&variable.flat.name)
                .cloned(),
        },
        causality,
        declared_causality: declared_causality(&variable.flat.causality),
        is_tunable: matches!(variable.role, RuntimeVariableRole::Parameter)
            && input.is_none()
            && !derived_parameter
            && !variable.flat.evaluate
            && !context.evaluable_parameters.contains(&variable.flat.name),
        is_held: matches!(
            variable.role,
            RuntimeVariableRole::DiscreteReal | RuntimeVariableRole::DiscreteValue
        ) && variable.flat.binding.is_none()
            && !context
                .assigned_discrete_targets
                .contains(&variable.flat.name),
        evaluable: matches!(variable.role, RuntimeVariableRole::Parameter)
            && binding.is_some()
            && context.evaluable_parameters.contains(&variable.flat.name),
        origin: input.map_or(
            dae::VariableOrigin::Source,
            dae::VariableOrigin::InitializationInput,
        ),
    })
}

/// Whether DAE construction must materialize the predefined type's `start`.
///
/// Runtime variables always need their checked initialization guess. A
/// `fixed = false` parameter needs the same guess because MLS §8.6 makes it an
/// initialization unknown; the initialization projection remains the owner of
/// its value. Parameters with the default `fixed = true` stay out of this arm:
/// a default `start` is not a declaration binding and must not make an unbound
/// fixed parameter look evaluable.
fn needs_default_start(variable: VariableSpec<'_, '_>) -> bool {
    matches!(
        variable.role,
        RuntimeVariableRole::State
            | RuntimeVariableRole::Algebraic
            | RuntimeVariableRole::Output
            | RuntimeVariableRole::DiscreteReal
            | RuntimeVariableRole::DiscreteValue
    ) || (matches!(variable.role, RuntimeVariableRole::Parameter)
        // Parameter `fixed` is uniform (flatten refuses non-uniform parameter
        // arrays, EF033), so this whole-declaration reduction is exact.
        && variable.flat.fixed_uniform() == Some(false))
}

fn lower_variable_binding<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    context: VariableDefinitionContext<'_, 'dae>,
    variable: VariableSpec<'_, 'dae>,
) -> Result<Option<dae::ExprId<'dae>>, dae::DaeConstructionError> {
    if let Some(table) = context.table_bindings.get(&variable.flat.name) {
        // MLS §12.9.7: a native table handle is folded to its opaque integer
        // table id here; the ExternalObject constructor call is not lowered,
        // and the loaded table descriptor travels with the DAE (see to_dae).
        let provenance = dae::DaeProvenance::source(variable.flat.source_span)?;
        let id =
            i64::try_from(table.id).map_err(|_| dae::DaeConstructionError::CapacityExceeded {
                arena: "native table id",
                attempted_index: usize::MAX,
                span: variable.flat.source_span,
            })?;
        return construction
            .expressions(|expressions| {
                expressions
                    .at(provenance)
                    .literal(dae::DaeLiteral::Integer(id))
            })
            .map(Some);
    }
    if let Some(plan) = context.derived_parameters.get(&variable.flat.name) {
        return lower_derived_parameter_binding(
            construction,
            context.coordinates,
            context.functions,
            plan,
        )
        .map(Some);
    }
    if let Some(value) = context.initial_parameters.get(&variable.flat.name) {
        return lower_variable_attribute_expression(construction, context, variable, value)
            .map(Some);
    }
    if !matches!(
        variable.role,
        RuntimeVariableRole::Parameter | RuntimeVariableRole::Constant | RuntimeVariableRole::Input
    ) {
        return Ok(None);
    }
    lower_optional_variable_attribute(
        construction,
        context,
        variable,
        variable.flat.binding.as_ref(),
    )
}

fn lower_optional_variable_attribute<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    context: VariableDefinitionContext<'_, 'dae>,
    variable: VariableSpec<'_, 'dae>,
    expression: Option<&Expression>,
) -> Result<Option<dae::ExprId<'dae>>, dae::DaeConstructionError> {
    expression
        .map(|expression| {
            lower_variable_attribute_expression(construction, context, variable, expression)
        })
        .transpose()
}

/// Lower one declared attribute of `variable`.
///
/// An empty array literal owns no element expression, so its checked value type
/// comes from the declaration it is bound to (MLS §10.4); every other attribute
/// expression derives its own type from its operands.
fn lower_variable_attribute_expression<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    context: VariableDefinitionContext<'_, 'dae>,
    variable: VariableSpec<'_, 'dae>,
    expression: &Expression,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    if let Some(span) = empty_array_bound_to_declaration(variable.flat, expression) {
        let provenance = dae::DaeProvenance::source(span)?;
        return construction.expressions(|expressions| {
            expressions.at(provenance).empty_array(variable.value_type)
        });
    }
    lower_attribute_expression(
        construction,
        context.coordinates,
        context.functions,
        expression,
    )
}

fn lower_derived_parameter_binding<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    plan: &DerivedParameterPlan,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let owner = dae::DaeProvenance::source(plan.owner)?;
    let domain = construction.domains(|domains| domains.structured(plan.domain.clone(), owner))?;
    let mut binders = HashMap::with_capacity(plan.domain.binders.len());
    for (ordinal, binder) in plan.domain.binders.iter().enumerate() {
        let id = construction.domains(|domains| domains.binder(domain, ordinal, owner))?;
        binders.insert(VarName::new(&binder.display_name), id);
    }
    let symbols = LoweringSymbols {
        coordinates,
        functions,
        shapes: functions.shapes.model_values(),
        function_body: None,
        values: None,
        owner_clock: None,
        source_comprehension_binders: None,
    };
    let body = lower_expression_scoped(construction, symbols, &binders, &plan.body, None)?;
    let generated =
        dae::DaeProvenance::generated(dae::DaeGeneration::DerivedParameterLowering, plan.owner)?;
    construction.expressions(|expressions| expressions.at(generated).comprehension(domain, body))
}

fn variable_causality(
    variable: &flat::Variable,
    role: RuntimeVariableRole,
    model: &flat::Model,
) -> dae::VariableCausality {
    let top_level_port = variable.component_ref.as_ref().is_some_and(|reference| {
        (reference.parts().len() == 1 && !variable.is_protected)
            || reference.parts().first().is_some_and(|root| {
                analysis::is_public_causality_root(model, &root.ident, &variable.causality)
            })
    });
    match (&variable.causality, role, top_level_port) {
        (Causality::Input(_), RuntimeVariableRole::Input, true) => dae::VariableCausality::Input,
        (Causality::Output(_), _, true) => dae::VariableCausality::Output,
        (_, RuntimeVariableRole::Parameter, _) => dae::VariableCausality::Parameter,
        _ => dae::VariableCausality::Local,
    }
}

/// The declaration's own prefix, kept at every nesting depth (MLS §4.4.2.2).
const fn declared_causality(causality: &Causality) -> dae::DeclaredCausality {
    match causality {
        Causality::Empty => dae::DeclaredCausality::None,
        Causality::Input(_) => dae::DeclaredCausality::Input,
        Causality::Output(_) => dae::DeclaredCausality::Output,
    }
}

fn default_start_expression<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    scalar_type: dae::ScalarType,
    owner_span: Span,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let provenance = dae::DaeProvenance::generated(dae::DaeGeneration::DefaultStart, owner_span)?;
    if scalar_type == dae::ScalarType::Enumeration {
        return construction
            .expressions(|expressions| expressions.at(provenance).enumeration_literal(1));
    }
    let literal = match scalar_type {
        dae::ScalarType::Real => dae::DaeLiteral::Real(0.0),
        dae::ScalarType::Integer => dae::DaeLiteral::Integer(0),
        dae::ScalarType::Enumeration => unreachable!("enumeration default handled above"),
        dae::ScalarType::Boolean => dae::DaeLiteral::Boolean(false),
        dae::ScalarType::String => dae::DaeLiteral::String(String::new()),
        dae::ScalarType::Record => {
            return Err(dae::DaeConstructionError::ShapeMismatch { span: owner_span });
        }
    };
    construction.expressions(|expressions| expressions.at(provenance).literal(literal))
}

/// The declaration of the enumeration type of `variable` (MLS §4.9.5): the
/// exact canonical type identity Flat carries for the variable keys the
/// declaration its flattening collected, so a derived enumeration type reaches
/// the declaration of the type it derives from.
fn enumeration_declaration(
    flat: &flat::Model,
    variable: &flat::Variable,
) -> Option<rumoca_core::EnumerationDeclaration> {
    let canonical = flat
        .effective_types
        .get(&variable.type_id)?
        .canonical_type();
    flat.enumeration_declarations.get(&canonical).cloned()
}
