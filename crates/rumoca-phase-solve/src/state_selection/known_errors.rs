//! How far each value a level reads can be from the exact one.
//!
//! A coefficient that is only the rounding of its sum looks like a small number
//! wherever that sum was computed, so an error belongs to the value and not to
//! the equation that reads it. A declared value brings the bound of its own
//! declaration, computed as [`directional_error_bounds`] does for an equation.
//! A value a level solves for brings its distance from an exact solution, which
//! [`super::solved_errors`] proves where the level can be solved one equation at
//! a time.

use super::evaluation::{TrialPoint, variable};
use super::*;
use crate::FormalResidualProgram;
use crate::lower::typed_functions::formal_stages::{FormalExpressionProgram, lower_declared_value};
use rumoca_eval_dae::declaration_initial_expression;
use rumoca_eval_solve::{TypedValue, directional_error_bounds, eval_pure_call, rounding};
use solve::SolveValueKind;

#[derive(Default)]
pub(super) struct KnownErrors {
    /// The errors of declared values, by source variable.
    declared: HashMap<u32, Vec<f64>>,
    /// The errors of the values a level solved for, by formal variable.
    pub(super) solved: HashMap<u32, Vec<f64>>,
    /// How many levels, from the deepest, have the errors of their settled
    /// values in `solved`.
    pub(super) settled_levels: usize,
}

impl KnownErrors {
    /// The errors of the inputs of `equation`, with the exact zeros and ones of
    /// a direction after each Real one, as a directional evaluation takes them.
    pub(super) fn of_equation(
        &mut self,
        point: &TrialPoint,
        formal: FormalDerivativeView<'_, '_, '_>,
        equation: &FormalResidualProgram<'_, '_>,
        arguments: &[TypedValue],
    ) -> Vec<Vec<f64>> {
        let errors = equation
            .inputs()
            .iter()
            .zip(arguments)
            .map(|(&input, value)| self.of_input(point, formal, input, value))
            .collect::<Vec<_>>();
        with_exact_directions(arguments, &errors)
    }

    /// A bound on the error of each element `value` has for `input` of an
    /// equation, infinite where none is proven.
    fn of_input(
        &mut self,
        point: &TrialPoint,
        formal: FormalDerivativeView<'_, '_, '_>,
        input: dae::CoordinateView<'_>,
        value: &TypedValue,
    ) -> Vec<f64> {
        let source = match input {
            // The trial time and the trial value of an input are chosen.
            dae::CoordinateView::Time | dae::CoordinateView::Input(_) => return written(value),
            dae::CoordinateView::Parameter(_)
            | dae::CoordinateView::DiscreteReal(_)
            | dae::CoordinateView::DiscreteValue(_) => formal.source.variables().find(|(id, _)| {
                formal.coordinate(*id, 0).map(|target| target.index()) == variable(input)
            }),
            dae::CoordinateView::Algebraic(_) | dae::CoordinateView::State(_) => {
                let id = variable(input).expect("formal continuous coordinate");
                let solved = self.solved.get(&id).cloned();
                return solved.unwrap_or_else(|| unproven(value));
            }
            _ => None,
        };
        match source {
            Some((id, _)) => self.of_declared(point, formal, id, value),
            None => unproven(value),
        }
    }

    fn of_declared<'source>(
        &mut self,
        point: &TrialPoint,
        formal: FormalDerivativeView<'_, 'source, '_>,
        id: dae::VariableId<'source>,
        value: &TypedValue,
    ) -> Vec<f64> {
        if let Some(errors) = self.declared.get(&id.index()) {
            return errors.clone();
        }
        // A declaration that reads itself has no value.
        self.declared.insert(id.index(), unproven(value));
        let errors = self
            .declaration_errors(point, formal, id, value)
            .unwrap_or_else(|| unproven(value));
        self.declared.insert(id.index(), errors.clone());
        errors
    }

    /// `None` where the declaration has no program or no bound.
    fn declaration_errors<'source>(
        &mut self,
        point: &TrialPoint,
        formal: FormalDerivativeView<'_, 'source, '_>,
        id: dae::VariableId<'source>,
        value: &TypedValue,
    ) -> Option<Vec<f64>> {
        let variable = formal.source.variable(id)?;
        if variable.role() == dae::VariableRole::Parameter
            && (0..variable.scalar_count()).any(|at| variable.fixed_scalar(at) == Some(false))
        {
            // The initial equations determine it.
            return None;
        }
        let Some(expression) = declaration_initial_expression(variable, point.input_policy())
        else {
            return Some(written(value));
        };
        let (table, program) = lower_declared_value(formal.source, variable, expression).ok()?;
        let FormalExpressionProgram { site, inputs, .. } = &program;
        let mut arguments = Vec::new();
        let mut errors = Vec::new();
        for (&input, kind) in inputs.iter().zip(site.inputs()) {
            let (argument, error) = self.source_argument(point, formal, input, kind)?;
            arguments.push(argument);
            errors.push(error);
        }
        let computed = eval_pure_call(&table, site.owner(), &arguments).ok()?;
        let directions = arguments
            .iter()
            .flat_map(|argument| [Some(argument.clone()), zero_direction(argument)])
            .flatten()
            .collect::<Vec<_>>();
        let given = with_exact_directions(&arguments, &errors);
        let bounds = directional_error_bounds(&table, site.owner(), &directions, &given)?;
        let (computed, bounds) = (computed.first()?.elements(), bounds.first()?);
        if computed.len() != value.elements().len() || bounds.len() != computed.len() {
            return None;
        }
        // The trial value was computed by another evaluator, whose roundings
        // may fall differently.
        let errors = value.elements().iter().zip(computed).zip(bounds);
        Some(
            errors
                .enumerate()
                .map(|(at, ((held, computed), bound))| {
                    if point.overrides(variable, at) {
                        return written_element(held);
                    }
                    match (held, computed) {
                        (SolveValueKind::Real64(held), SolveValueKind::Real64(computed)) => {
                            let apart = (f64::from_bits(*held) - f64::from_bits(*computed)).abs();
                            (bound + apart) * (1.0 + 4.0 * f64::EPSILON)
                        }
                        _ if held == computed => *bound,
                        _ => f64::INFINITY,
                    }
                })
                .collect(),
        )
    }

    fn source_argument<'source>(
        &mut self,
        point: &TrialPoint,
        formal: FormalDerivativeView<'_, 'source, '_>,
        input: dae::CoordinateView<'source>,
        kind: &solve::SolveValueType,
    ) -> Option<(TypedValue, Vec<f64>)> {
        if matches!(input, dae::CoordinateView::Time) {
            let value = point.held(None, kind)?;
            let errors = written(&value);
            return Some((value, errors));
        }
        let id = formal.source.variable_id(variable(input)? as usize)?;
        let value = point.held(Some(formal.coordinate(id, 0)?.index()), kind)?;
        let errors = match input {
            dae::CoordinateView::Parameter(_) => self.of_declared(point, formal, id, &value),
            _ => return None,
        };
        Some((value, errors))
    }
}

/// `errors` of `arguments`, with the exact zeros and ones of a direction after
/// each Real one, in the order a directional evaluation takes them.
fn with_exact_directions(arguments: &[TypedValue], errors: &[Vec<f64>]) -> Vec<Vec<f64>> {
    arguments
        .iter()
        .zip(errors)
        .flat_map(|(argument, errors)| {
            let direction = is_real(argument).then(|| vec![0.0; errors.len()]);
            [Some(errors.clone()), direction]
        })
        .flatten()
        .collect()
}

fn zero_direction(argument: &TypedValue) -> Option<TypedValue> {
    let zeros = vec![SolveValueKind::Real64(0.0_f64.to_bits()); argument.elements().len()];
    is_real(argument)
        .then(|| TypedValue::construct(argument.value_type().clone(), zeros).ok())
        .flatten()
}

fn is_real(value: &TypedValue) -> bool {
    matches!(
        value.value_type().element_type(),
        solve::SolveScalarType::Real { .. }
    )
}

/// The errors of numbers as written: the rounding of each.
fn written(value: &TypedValue) -> Vec<f64> {
    value.elements().iter().map(written_element).collect()
}

fn written_element(element: &SolveValueKind) -> f64 {
    match element {
        SolveValueKind::Real64(bits) => rounding(f64::from_bits(*bits)),
        SolveValueKind::Real32(_) => f64::INFINITY,
        _ => 0.0,
    }
}

fn unproven(value: &TypedValue) -> Vec<f64> {
    vec![f64::INFINITY; value.elements().len()]
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::state_selection::loop_closure_tests::pendulum;
    use solve::{
        SolveArithmeticProfile, SolveIntegerDomain, SolveRealFormat, SolveScalarType, SolveValue,
        SolveValueType,
    };

    /// The trial time and the trial value of an input are chosen, so they are
    /// what is written. What no level has solved for is not known at all.
    #[test]
    fn a_chosen_value_is_off_by_its_rounding_and_an_unsolved_one_by_anything() {
        let arithmetic =
            SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
        let typed = |scalar, value: SolveValue| {
            TypedValue::construct(SolveValueType::scalar(scalar), vec![value.kind()]).unwrap()
        };
        let tenth = typed(
            SolveScalarType::real(arithmetic),
            SolveValue::real(arithmetic, 0.1),
        );
        let on = typed(SolveScalarType::Boolean, SolveValue::boolean(true));
        let model = pendulum(true);
        let formal = construct_formal_derivatives(&model).unwrap();
        formal.inspect(|formal| {
            let policy = dae::InputInitializationPolicy::default();
            let point = TrialPoint::new(formal, &HashMap::new(), policy).unwrap();
            let mut known = KnownErrors::default();
            let time = dae::CoordinateView::Time;
            let mut errors = |input, value| known.of_input(&point, formal, input, value);
            assert_eq!(errors(time, &tenth), [rounding(0.1)]);
            assert_eq!(errors(time, &on), [0.0]);
            let programs = lower_state_selection_stages(formal).unwrap();
            let unsolved = programs
                .stages()
                .iter()
                .flat_map(|stage| stage.equations())
                .flat_map(|equation| equation.inputs())
                .find(|input| matches!(input, dae::CoordinateView::Algebraic(_)))
                .unwrap();
            assert_eq!(errors(*unsolved, &tenth), [f64::INFINITY]);
        });
    }
}
