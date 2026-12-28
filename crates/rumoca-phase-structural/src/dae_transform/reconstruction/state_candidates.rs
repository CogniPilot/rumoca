//! Replay a formal system and append its proposed aggregate state coordinate map.

use super::super::formal_derivatives::SelectedCoordinate;
use super::super::variables::TargetVariable;
use super::super::{PreparedStateCoordinate, PreparedStateCoordinates};
use super::*;
use rumoca_core::VarName;

type RebuiltCandidate = (dae::Dae, Vec<u32>, Option<PreparedStateCoordinates>);

pub(in crate::dae_transform) fn rebuild_state_candidate(
    model: &dae::Dae,
    direct: &[SelectedCoordinate],
    selected: &[SelectedCoordinate],
) -> Result<RebuiltCandidate, StructuralError> {
    let mut coordinates = Vec::new();
    let mut state = None;
    let rebuilt = model
        .inspect(|source| {
            let facts = DifferentiationFacts::collect(source);
            construct_replay(model, |target| {
                prepare_rebuild(
                    source,
                    target,
                    &facts,
                    RebuildRequest {
                        source_functions_only: true,
                        ..Default::default()
                    },
                    |prepared| {
                        let PreparedRebuild {
                            context,
                            target,
                            variables,
                            expressions,
                            quotients,
                            ..
                        } = prepared;
                        coordinates = variables
                            .iter()
                            .map(|v| v.identity.variable().index())
                            .collect();
                        define_variables(source, target, &expressions, variables)?;
                        rebuild_semantic_owners(
                            source,
                            target,
                            &expressions,
                            RebuiltOwnerIdentities {
                                variables,
                                domains: context.domains,
                                conditions: context.conditions,
                                clocks: context.clocks,
                            },
                            &[],
                            quotients,
                        )?;
                        project_retained_derivatives(source, target, variables, direct)?;
                        state =
                            append_projection(source, target, variables, &expressions, selected)?;
                        Ok(())
                    },
                )
            })
        })
        .map_err(construction_failure)?;
    let map = state.map(|state| PreparedStateCoordinates {
        state,
        coordinates: selected
            .iter()
            .map(|coordinate| PreparedStateCoordinate {
                variable: coordinates[coordinate.origin as usize],
                value: coordinates[coordinate.value as usize],
                order: coordinate.order,
                scalar: coordinate.scalar,
            })
            .collect(),
    });
    Ok((rebuilt, coordinates, map))
}

/// Each retained state is already its selected value. Bind its derivative
/// once for the whole declaration, including every element of a tensor.
/// The checked selection includes every scalar of this state exactly once.
fn project_retained_derivatives<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    variables: &[ReservedVariable<'target>],
    direct: &[SelectedCoordinate],
) -> Result<(), dae::DaeConstructionError> {
    for &coordinate in direct.iter().filter(|coordinate| coordinate.scalar == 0) {
        let declaration = selected_declaration(source, coordinate);
        let at = dae::DaeProvenance::generated(
            dae::DaeGeneration::IndexReduction,
            declaration.declaration().span(),
        )?;
        let (TargetVariable::State(state), TargetVariable::Algebraic(rate)) = (
            variables[coordinate.value as usize].identity,
            variables[coordinate.successor as usize].identity,
        ) else {
            return Err(invalid_projection(at));
        };
        let residual = target.expressions(|expressions| {
            let derivative = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Derivative(state))?;
            let successor = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Algebraic(rate))?;
            expressions
                .at(at)
                .binary(dae::BinaryOperator::Subtract, derivative, successor)
        })?;
        target.continuous(|equations| equations.value_equation(at, residual))?;
    }
    Ok(())
}

fn append_projection<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    variables: &[ReservedVariable<'target>],
    source_expressions: &[dae::ExprId<'target>],
    selected: &[SelectedCoordinate],
) -> Result<Option<u32>, dae::DaeConstructionError> {
    let Some(first) = selected.first() else {
        return Ok(None);
    };
    let first = selected_declaration(source, *first);
    let at = dae::DaeProvenance::generated(
        dae::DaeGeneration::IndexReduction,
        first.declaration().span(),
    )?;
    let extent = u32::try_from(selected.len()).map_err(|_| invalid_projection(at))?;
    let value_type = target
        .types(|types| types.derived(dae::ValueType::array(dae::ScalarType::Real, [extent]), at))?;
    // Each element holds the start of the declaration it was selected from, so
    // it is exactly as confident as that start (MLS §8.6.2): the two are taken
    // together, one pair per element.
    let mut start_confidence = Vec::with_capacity(selected.len());
    let start = target.expressions(|expressions| {
        let mut values = Vec::with_capacity(selected.len());
        for coordinate in selected {
            let (value, confidence) =
                project_start(source, expressions, source_expressions, *coordinate, at)?;
            values.push(value);
            start_confidence.push(confidence);
        }
        expressions.at(at).array(values)
    })?;
    let nominal = project_nominals(source, target, source_expressions, selected, at)?;
    let state = target.variables(|variables| {
        variables.state(
            state_name(source),
            value_type,
            at,
            dae::VariableAttributes {
                start: Some(start),
                fixed: Some(vec![false]),
                start_confidence,
                nominal,
                origin: dae::VariableOrigin::Generated,
                ..Default::default()
            },
        )
    })?;
    let residuals = target.expressions(|expressions| {
        let mut values = Vec::with_capacity(selected.len());
        let mut derivatives = Vec::with_capacity(selected.len());
        for coordinate in selected {
            values.push(project(
                source,
                expressions,
                variables,
                coordinate.value,
                coordinate.scalar,
                at,
            )?);
            derivatives.push(project(
                source,
                expressions,
                variables,
                coordinate.successor,
                coordinate.scalar,
                at,
            )?);
        }
        let values = expressions.at(at).array(values)?;
        let derivatives = expressions.at(at).array(derivatives)?;
        let value = expressions
            .at(at)
            .coordinate(dae::CoordinateInput::State(state))?;
        let derivative = expressions
            .at(at)
            .coordinate(dae::CoordinateInput::Derivative(state))?;
        Ok([
            expressions
                .at(at)
                .binary(dae::BinaryOperator::Subtract, value, values)?,
            expressions
                .at(at)
                .binary(dae::BinaryOperator::Subtract, derivative, derivatives)?,
        ])
    })?;
    target.continuous(|equations| {
        for residual in residuals {
            equations.value_equation(at, residual)?;
        }
        Ok(())
    })?;
    Ok(Some(state.index()))
}

fn project<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::Expressions<'_, 'target>,
    variables: &[ReservedVariable<'target>],
    variable: u32,
    scalar: u32,
    at: dae::DaeProvenance,
) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
    let TargetVariable::Algebraic(id) = variables[variable as usize].identity else {
        return Err(invalid_projection(at));
    };
    let value = target
        .at(at)
        .coordinate(dae::CoordinateInput::Algebraic(id))?;
    let declaration = source
        .variable(
            source
                .variable_id(variable as usize)
                .expect("selected coordinate exists"),
        )
        .expect("selected declaration exists");
    project_value(target, value, declaration.value_type(), scalar, at)
}

/// The start one selected coordinate carries, with how confident it is as a
/// guess (MLS §8.6.2). Both come from the declaration the coordinate was
/// selected from, and a declaration without a start gives zero and no
/// confidence.
fn project_start<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::Expressions<'_, 'target>,
    source_expressions: &[dae::ExprId<'target>],
    coordinate: SelectedCoordinate,
    at: dae::DaeProvenance,
) -> Result<(dae::ExprId<'target>, Option<rumoca_core::StartConfidence>), dae::DaeConstructionError>
{
    let declaration = selected_declaration(source, coordinate);
    let Some(start) = declaration.start() else {
        let zero = target.at(at).literal(dae::DaeLiteral::Real(0.0))?;
        return Ok((zero, None));
    };
    let value_type = source.expression(start).expect("source start").value_type();
    let value = project_value(
        target,
        source_expressions[start.index() as usize],
        value_type,
        coordinate.scalar,
        at,
    )?;
    Ok((
        value,
        declaration.start_confidence(coordinate.scalar as usize),
    ))
}

/// The nominal of each selected coordinate (MLS 3.7 §4.9.6), which scales
/// the solver's error control for the state element that integrates it.
///
/// Each element reads the nominal of the variable that is its own coordinate.
/// A declared rate has its own; a generated formal derivative declares none
/// and never takes that of the variable it differentiates, whose nominal says
/// nothing about the size of its rate. Without a nominal the scale is one. The
/// other attributes stay on the source declarations, which remain in the model
/// with their own bounds, units and `fixed` starts.
fn project_nominals<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    source_expressions: &[dae::ExprId<'target>],
    selected: &[SelectedCoordinate],
    at: dae::DaeProvenance,
) -> Result<Option<dae::ExprId<'target>>, dae::DaeConstructionError> {
    let nominals = selected
        .iter()
        .map(|coordinate| selected_declaration(source, *coordinate).nominal())
        .collect::<Vec<_>>();
    if nominals.iter().all(Option::is_none) {
        return Ok(None);
    }
    target.expressions(|expressions| {
        let mut values = Vec::with_capacity(selected.len());
        for (coordinate, nominal) in selected.iter().zip(nominals) {
            values.push(match nominal {
                Some(nominal) => project_value(
                    expressions,
                    source_expressions[nominal.index() as usize],
                    source
                        .expression(nominal)
                        .expect("source nominal")
                        .value_type(),
                    coordinate.scalar,
                    at,
                )?,
                None => expressions.at(at).literal(dae::DaeLiteral::Real(1.0))?,
            });
        }
        expressions.at(at).array(values).map(Some)
    })
}

fn selected_declaration<'source>(
    source: dae::DaeView<'source>,
    coordinate: SelectedCoordinate,
) -> dae::VariableView<'source> {
    source
        .variable(
            source
                .variable_id(coordinate.value as usize)
                .expect("selected source value"),
        )
        .expect("selected source declaration")
}

fn project_value<'target>(
    target: &mut dae::Expressions<'_, 'target>,
    value: dae::ExprId<'target>,
    value_type: &dae::ValueType,
    scalar: u32,
    at: dae::DaeProvenance,
) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
    let dimensions = value_type.dimensions();
    if dimensions.is_empty() {
        return Ok(value);
    }
    let indices = value_type
        .scalar_subscripts(scalar as usize)
        .ok_or_else(|| invalid_projection(at))?
        .into_iter()
        .map(|index| {
            Ok(dae::Subscript::Index {
                expression: target
                    .at(at)
                    .literal(dae::DaeLiteral::Integer(i64::from(index)))?,
                provenance: at,
            })
        })
        .collect::<Result<Vec<_>, dae::DaeConstructionError>>()?;
    target.at(at).index(value, indices)
}

fn state_name(source: dae::DaeView<'_>) -> VarName {
    let names = source
        .variables()
        .map(|(_, v)| v.name().clone())
        .collect::<std::collections::BTreeSet<_>>();
    let mut name = VarName::new("$state_coordinates");
    let mut suffix = 0;
    while names.contains(&name) {
        suffix += 1;
        name = VarName::new(format!("$state_coordinates.{suffix}"));
    }
    name
}

fn invalid_projection(at: dae::DaeProvenance) -> dae::DaeConstructionError {
    dae::DaeConstructionError::IncompleteDefinition {
        kind: "formal state coordinate projection",
        index: 0,
        span: at.span(),
    }
}
