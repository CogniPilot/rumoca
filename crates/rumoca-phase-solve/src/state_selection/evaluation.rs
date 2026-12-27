use super::known_errors::KnownErrors;
use super::*;
use crate::{FormalDerivativePrograms, FormalResidualProgram, FormalStageProgram};
use rumoca_eval_dae::{NumericEvaluationErrorKind, NumericEvaluator};
use rumoca_eval_solve::dense_basis::DenseStageMatrix;
use rumoca_eval_solve::{
    TypedValue, directional_error_bounds, eval_pure_call_checked,
    eval_pure_call_directional_checked,
};
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

/// Units in the last place a settled trial residual may keep relative to the
/// magnitude of the terms it balances (SPEC_0053). Like the runtime projection's
/// `scaled_tolerance` over each unknown's `InitializationUnknownScale`, the bound
/// follows the scale of the quantity, never a looser absolute threshold.
const RESIDUAL_ROUNDING: f64 = 16.0 * f64::EPSILON;

/// Trial values never become runtime seeds or initialization equations.
pub(super) struct TrialPoint {
    values: Vec<Option<Vec<f64>>>,
    /// Coordinates a causal guess leaves alone: a stated start, or a value a
    /// settled level has solved for.
    retained_guesses: Vec<bool>,
    stated_initial_values: Vec<Vec<bool>>,
    /// Source value scalars whose evaluated `start` is nonzero, fixed before any
    /// trial guess or pin rewrites `values`.
    nonzero_starts: Vec<Vec<bool>>,
    /// Built when a level first asks what its values are known to.
    known: Option<KnownErrors>,
    overrides: HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
}

impl TrialPoint {
    pub(super) fn has_stated_initial_value(
        &self,
        coordinate: FormalStageCoordinate<'_, '_>,
        scalar: usize,
    ) -> bool {
        self.stated_initial_values[coordinate.value().index() as usize][scalar]
    }
    pub(super) fn has_nonzero_start(
        &self,
        coordinate: FormalStageCoordinate<'_, '_>,
        scalar: usize,
    ) -> bool {
        self.nonzero_starts[coordinate.value().index() as usize][scalar]
    }
    /// Guess the coordinates `stage` reads from their causal definitions, and
    /// the ones those definitions read. Each level guesses for itself: the
    /// levels before it have settled part of what its definitions read, and a
    /// definition that no level reads yet may have no value there.
    fn guess_definitions(
        &mut self,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        stage: &FormalStageProgram<'_, '_, '_>,
    ) -> Result<(), StructuralError> {
        let mut needed = stage
            .equations()
            .iter()
            .flat_map(|equation| equation_variables(equation.inputs()))
            .collect::<std::collections::BTreeSet<_>>();
        // A definition reads only coordinates guessed before it.
        for guess in programs.guesses().iter().rev() {
            let target = guess.target.index();
            if needed.contains(&target) && !self.retained_guesses[target as usize] {
                needed.extend(equation_variables(&guess.program.inputs));
            }
        }
        for guess in programs.guesses() {
            let target = guess.target.index();
            if !needed.contains(&target) || self.retained_guesses[target as usize] {
                continue;
            }
            let program = &guess.program;
            let arguments = program
                .inputs
                .iter()
                .zip(program.site.inputs())
                .map(|(&coordinate, kind)| self.argument(coordinate, kind))
                .collect::<Result<Vec<_>, _>>()?;
            // A check inside an iteration can stop the invocation before
            // the enclosing owner returns its inactive diagnostic cells.
            let outputs =
                eval_pure_call_checked(programs.table(), program.site.owner(), &arguments)
                    .map_err(failure)?;
            check_assertions(program.site.outputs(), &outputs)?;
            // A causal equation can be undefined at the trial starts of its
            // inputs (e.g. a reciprocal before its denominator is solved).
            // Only a complete finite value can replace the target's start.
            // The actual stage still checks every residual and tangent.
            if let Some(seed) = finite_real_outputs(&outputs[..program.value_outputs])? {
                self.values[target as usize] = Some(seed);
            }
        }
        Ok(())
    }

    pub(super) fn new(
        formal: FormalDerivativeView<'_, '_, '_>,
        overrides: &HashMap<String, f64>,
        input_policy: dae::InputInitializationPolicy,
    ) -> Result<Self, StructuralError> {
        let mut evaluator = NumericEvaluator::with_input_policy(
            formal.source,
            |v, scalar| {
                if overrides.is_empty() {
                    return None;
                }
                v.scalar_name(scalar)
                    .and_then(|name| overrides.get(&name).copied())
            },
            input_policy,
        );
        let mut values = vec![None; formal.view.variables().count()];
        let mut retained_guesses = vec![false; values.len()];
        let mut stated_initial_values = vec![Vec::new(); values.len()];
        let mut nonzero_starts = vec![Vec::new(); values.len()];
        for (source, variable) in formal.source.variables() {
            if variable.value_type().scalar_type() == dae::ScalarType::String {
                continue;
            }
            // The trial point is a construction-only value. An input no
            // declaration or override values is a host obligation at run
            // time; here it takes its declared start, or else its language
            // default.
            let value = match evaluator.initial_value(source) {
                Err(error)
                    if variable.role() == dae::VariableRole::Input
                        && error.kind() == NumericEvaluationErrorKind::MissingValue =>
                {
                    evaluator.input_trial_value(source)
                }
                value => value,
            }
            .map_err(numeric_failure)?;
            let target = formal
                .coordinate(source, 0)
                .ok_or_else(|| failure("trial source coordinate has no formal value"))?;
            nonzero_starts[target.index() as usize] =
                value.iter().map(|start| *start != 0.0).collect();
            values[target.index() as usize] = Some(value);
            stated_initial_values[target.index() as usize] = (0..variable.scalar_count())
                .map(|scalar| variable.fixed_scalar(scalar) == Some(true))
                .collect();
            // A zero, unfixed storage guess need not defeat its causal definition
            // at the construction-only trial point (SPEC_0053 §2). Runtime
            // starts and every initialization obligation remain unchanged.
            retained_guesses[target.index() as usize] = variable.role() == dae::VariableRole::State
                && nonzero_starts[target.index() as usize]
                    .iter()
                    .any(|&nonzero| nonzero)
                || (0..variable.scalar_count())
                    .any(|scalar| variable.fixed_scalar(scalar) == Some(true))
                || matches!(
                    variable.state_select(),
                    StateSelect::Always | StateSelect::Prefer
                )
                || (0..variable.scalar_count()).any(|scalar| {
                    variable
                        .scalar_name(scalar)
                        .is_some_and(|name| overrides.contains_key(&name))
                });
            let mut order = 1;
            while let Some(target) = formal.coordinate(source, order) {
                values[target.index() as usize] = Some(vec![0.; variable.scalar_count()]);
                stated_initial_values[target.index() as usize] =
                    vec![false; variable.scalar_count()];
                nonzero_starts[target.index() as usize] = vec![false; variable.scalar_count()];
                order += 1;
            }
        }
        let mut point = Self {
            values,
            retained_guesses,
            stated_initial_values,
            nonzero_starts,
            known: None,
            overrides: overrides.clone(),
            input_policy,
        };
        point.seed_missing_alias_guesses(formal);
        seed_initial_pins(&mut point, formal, |expression| {
            evaluator.expression(expression).map_err(failure)
        })?;
        Ok(point)
    }

    /// A preferred coordinate with no authored start can have a usable
    /// guess on an exact copy. Preserve actual starts, overrides and pins.
    fn seed_missing_alias_guesses(&mut self, formal: FormalDerivativeView<'_, '_, '_>) {
        let guesses = crate::model_values::alias_starts::guesses(
            formal.source,
            &self.overrides,
            |variable, scalar| {
                let id = formal.coordinate(variable.id(), 0)?;
                self.values[id.index() as usize]
                    .as_ref()?
                    .get(scalar)
                    .copied()
            },
        );
        for (variable, scalar, guess) in guesses {
            if variable.start_confidence(scalar).is_some()
                || variable.fixed_scalar(scalar) == Some(true)
                || self.overrides(variable, scalar)
            {
                continue;
            }
            if let Some(id) = formal.coordinate(variable.id(), 0)
                && let Some(values) = &mut self.values[id.index() as usize]
                && values[scalar] == 0.0
            {
                values[scalar] = guess;
            }
        }
    }

    pub(super) fn settle(
        &mut self,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        stage: &FormalStageProgram<'_, '_, '_>,
        columns: &[(FormalStageCoordinate<'_, '_>, usize)],
    ) -> Result<DenseStageMatrix, StructuralError> {
        self.guess_definitions(programs, stage)?;
        for _ in 0..12 {
            let (residual, matrix, scales) = self.evaluate(programs, stage, columns)?;
            // A constraint balancing large terms cannot reach an absolute bound
            // below its own rounding: it is settled once its residual is within
            // the rounding of the linearized term magnitudes |J_ij| |x_j|.
            if residual
                .iter()
                .zip(&scales)
                .all(|(r, scale)| r.abs() <= 1e-10 || r.abs() <= RESIDUAL_ROUNDING * scale)
            {
                self.retain(columns);
                return Ok(matrix);
            }
            let step = matrix
                .correction(&residual)
                .map_err(|e| failure(format!("trial correction: {e:?}")))?;
            for ((coordinate, scalar), delta) in columns.iter().zip(step) {
                self.values[coordinate.value().index() as usize]
                    .as_mut()
                    .ok_or_else(|| failure("trial column has no numeric value"))?[*scalar] += delta;
            }
        }
        Err(failure(format!(
            "stage {} trial constraints did not converge",
            stage.stage().level()
        )))
    }

    /// The value held for a formal variable, or for the trial time.
    pub(super) fn held(&self, id: Option<u32>, kind: &solve::SolveValueType) -> Option<TypedValue> {
        match id {
            None => typed(kind, &[0.]).ok(),
            Some(id) => typed(kind, self.values[id as usize].as_ref()?).ok(),
        }
    }

    pub(super) fn input_policy(&self) -> dae::InputInitializationPolicy {
        self.input_policy
    }

    /// Whether a host states the value of this scalar.
    pub(super) fn overrides(&self, variable: dae::VariableView<'_>, scalar: usize) -> bool {
        variable
            .scalar_name(scalar)
            .is_some_and(|name| self.overrides.contains_key(&name))
    }

    /// Keep the values a settled level solved for from later guesses.
    fn retain(&mut self, columns: &[(FormalStageCoordinate<'_, '_>, usize)]) {
        for (coordinate, _) in columns {
            self.retained_guesses[coordinate.value().index() as usize] = true;
        }
    }

    fn evaluate(
        &mut self,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        stage: &FormalStageProgram<'_, '_, '_>,
        columns: &[(FormalStageCoordinate<'_, '_>, usize)],
    ) -> Result<(Vec<f64>, DenseStageMatrix, Vec<f64>), StructuralError> {
        let mut residual = Vec::new();
        let mut matrix = Vec::new();
        let magnitudes = columns
            .iter()
            .map(|(coordinate, scalar)| {
                self.values[coordinate.value().index() as usize]
                    .as_ref()
                    .map(|values| values[*scalar].abs())
                    .ok_or_else(|| failure("trial column has no numeric value"))
            })
            .collect::<Result<Vec<_>, _>>()?;
        for equation in stage.equations() {
            let arguments = self.arguments(equation)?;
            let outputs =
                eval_pure_call_checked(programs.table(), equation.site().owner(), &arguments)
                    .map_err(failure)?;
            check_assertions(equation.site().outputs(), &outputs)?;
            let values = real_outputs(&outputs[..equation.residual_outputs()])?;
            let count = values.len();
            residual.extend(values);
            matrix.extend(equation_jacobian(
                programs, equation, &arguments, columns, count,
            )?);
        }
        let scales = matrix
            .chunks(columns.len().max(1))
            .map(|row| {
                row.iter()
                    .zip(&magnitudes)
                    .map(|(entry, magnitude)| entry.abs() * magnitude)
                    .sum()
            })
            .collect();
        let mut matrix = DenseStageMatrix::new(residual.len(), columns.len(), &matrix)
            .map_err(|e| failure(format!("stage Jacobian: {e:?}")))?;
        if matrix.has_low_lines() {
            let errors = self.rounding_errors(programs, stage, columns)?;
            matrix
                .weigh(&errors)
                .map_err(|e| failure(format!("stage Jacobian errors: {e:?}")))?;
        }
        Ok((residual, matrix, scales))
    }

    /// A bound on the error of each entry of the stage Jacobian, row by row,
    /// infinite where none is proven: how far it is from the entry at an exact
    /// solution of this level and of the levels before it.
    fn rounding_errors(
        &mut self,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        stage: &FormalStageProgram<'_, '_, '_>,
        columns: &[(FormalStageCoordinate<'_, '_>, usize)],
    ) -> Result<Vec<f64>, StructuralError> {
        let mut known = self.known.take().unwrap_or_default();
        known.solve_through(self, programs, stage)?;
        let errors = self.entry_errors(&mut known, programs, stage, columns)?;
        self.known = Some(known);
        Ok(errors)
    }

    pub(super) fn entry_errors(
        &self,
        known: &mut KnownErrors,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        stage: &FormalStageProgram<'_, '_, '_>,
        columns: &[(FormalStageCoordinate<'_, '_>, usize)],
    ) -> Result<Vec<f64>, StructuralError> {
        let mut errors = Vec::new();
        for equation in stage.equations() {
            let arguments = self.arguments(equation)?;
            let given = known.of_equation(self, programs.formal(), equation, &arguments);
            errors.extend(equation_block(
                equation,
                &arguments,
                columns,
                residual_rows(equation),
                |directions| {
                    let bounds = directional_errors(programs, equation, directions, &given)?;
                    Ok(residual_tangents(equation, bounds).concat())
                },
            )?);
        }
        Ok(errors)
    }

    pub(super) fn arguments(
        &self,
        equation: &FormalResidualProgram<'_, '_>,
    ) -> Result<Vec<TypedValue>, StructuralError> {
        equation
            .inputs()
            .iter()
            .zip(equation.site().inputs())
            .map(|(&coordinate, kind)| self.argument(coordinate, kind))
            .collect()
    }

    fn argument(
        &self,
        coordinate: dae::CoordinateView<'_>,
        kind: &solve::SolveValueType,
    ) -> Result<TypedValue, StructuralError> {
        if matches!(coordinate, dae::CoordinateView::Time) {
            return typed(kind, &[0.]);
        }
        let id = variable(coordinate).ok_or_else(|| failure("unsupported trial coordinate"))?;
        let values = self.values[id as usize]
            .as_ref()
            .ok_or_else(|| failure("missing trial coordinate value"))?;
        typed(kind, values)
    }
}

fn seed_initial_pins<'source>(
    point: &mut TrialPoint,
    formal: FormalDerivativeView<'_, 'source, '_>,
    mut evaluate: impl FnMut(dae::ExprId<'source>) -> Result<Vec<f64>, StructuralError>,
) -> Result<(), StructuralError> {
    // Use only source equations whose right-hand sides are already available.
    // A trial guess never changes priority or replaces a fixed-value pin.
    for (variable, expression) in formal.initial_equation_guesses() {
        if point.overrides(variable, 0) {
            continue;
        }
        let Ok(values) = evaluate(expression) else {
            continue;
        };
        if let [value] = values.as_slice()
            && value.is_finite()
        {
            let target = formal
                .coordinate(variable.id(), 0)
                .ok_or_else(|| failure("initial equation has no zero-order formal coordinate"))?
                .index() as usize;
            point.values[target] = Some(values);
            point.retained_guesses[target] = true;
        }
    }
    for pin in formal.source_pins {
        if pin.role != rumoca_phase_structural::InitialValueRole::Definition {
            continue;
        }
        let source = formal
            .source
            .variable_id(pin.coordinate as usize)
            .ok_or_else(|| failure("initial pin names an out-of-range source coordinate"))?;
        let target = formal
            .coordinate(source, 0)
            .ok_or_else(|| failure("initial pin source has no zero-order formal coordinate"))?
            .index() as usize;
        let mut value = 0.;
        for term in &pin.value {
            let expression = formal
                .source
                .expression_id(term.expression as usize)
                .ok_or_else(|| failure("initial pin term names an out-of-range expression"))?;
            let values = evaluate(expression)?;
            let term_value = values[term.scalar as usize];
            value += if term.negated {
                -term_value
            } else {
                term_value
            };
        }
        point.values[target]
            .as_mut()
            .ok_or_else(|| failure("initial pin target has no allocated value slot"))?
            [pin.scalar as usize] = value;
        point.stated_initial_values[target][pin.scalar as usize] = true;
        point.retained_guesses[target] = true;
    }
    Ok(())
}

pub(super) fn equation_jacobian(
    programs: &FormalDerivativePrograms<'_, '_, '_>,
    equation: &FormalResidualProgram<'_, '_>,
    arguments: &[TypedValue],
    columns: &[(FormalStageCoordinate<'_, '_>, usize)],
    rows: usize,
) -> Result<Vec<f64>, StructuralError> {
    let owner = equation.site().owner();
    equation_block(equation, arguments, columns, rows, |directions| {
        let outputs = eval_pure_call_directional_checked(programs.table(), owner, directions)
            .map_err(failure)?;
        real_outputs(&residual_tangents(equation, outputs))
    })
}

/// The scalar columns of a stage matrix.
pub(super) fn stage_columns<'source, 'formal>(
    stage: &FormalStageProgram<'_, 'source, 'formal>,
) -> Vec<(FormalStageCoordinate<'source, 'formal>, usize)> {
    stage
        .stage()
        .coordinates()
        .flat_map(|coordinate| {
            let count = coordinate.value_variable().scalar_count();
            (0..count).map(move |scalar| (coordinate, scalar))
        })
        .collect()
}

/// The bounds of a directional evaluation of `equation`, whose inputs are off
/// by up to `given` and whose direction is exact.
pub(super) fn directional_errors(
    programs: &FormalDerivativePrograms<'_, '_, '_>,
    equation: &FormalResidualProgram<'_, '_>,
    directions: &[TypedValue],
    given: &[Vec<f64>],
) -> Result<Vec<Vec<f64>>, StructuralError> {
    let owner = equation.site().owner();
    directional_error_bounds(programs.table(), owner, directions, given)
        .ok_or_else(|| failure("stage equation has no directional form"))
}

/// The rows of a stage matrix that belong to `equation`: for each column it
/// reads, what `entries` makes of the directional arguments of that column.
fn equation_block(
    equation: &FormalResidualProgram<'_, '_>,
    arguments: &[TypedValue],
    columns: &[(FormalStageCoordinate<'_, '_>, usize)],
    rows: usize,
    entries: impl Fn(&[TypedValue]) -> Result<Vec<f64>, StructuralError>,
) -> Result<Vec<f64>, StructuralError> {
    let mut block = vec![0.; rows * columns.len()];
    for (column, &(coordinate, scalar)) in columns.iter().enumerate() {
        let read = Some(coordinate.value().index());
        if !equation
            .inputs()
            .iter()
            .any(|&input| variable(input) == read)
        {
            continue;
        }
        let directions = direction_arguments(equation, arguments, coordinate, scalar)?;
        for (row, value) in entries(&directions)?.into_iter().enumerate() {
            block[row * columns.len() + column] = value;
        }
    }
    Ok(block)
}

/// How many scalar rows `equation` has.
pub(super) fn residual_rows(equation: &FormalResidualProgram<'_, '_>) -> usize {
    equation
        .site()
        .outputs()
        .iter()
        .take(equation.residual_outputs())
        .map(|output| output.value_type().scalar_count() as usize)
        .sum()
}

/// The tangents of the residual among the outputs of a directional evaluation,
/// which pair each value with its tangent.
fn residual_tangents<T>(equation: &FormalResidualProgram<'_, '_>, outputs: Vec<T>) -> Vec<T> {
    outputs
        .into_iter()
        .take(2 * equation.residual_outputs())
        .skip(1)
        .step_by(2)
        .collect()
}

pub(super) fn direction_arguments(
    equation: &FormalResidualProgram<'_, '_>,
    arguments: &[TypedValue],
    coordinate: FormalStageCoordinate<'_, '_>,
    scalar: usize,
) -> Result<Vec<TypedValue>, StructuralError> {
    let mut result = Vec::new();
    for (&input, value) in equation.inputs().iter().zip(arguments) {
        result.push(value.clone());
        if matches!(
            value.value_type().element_type(),
            solve::SolveScalarType::Real { .. }
        ) {
            let mut seed = vec![0.; value.elements().len()];
            if variable(input) == Some(coordinate.value().index()) {
                seed[scalar] = 1.;
            }
            result.push(typed(value.value_type(), &seed)?);
        }
    }
    Ok(result)
}

/// The formal variable indices a stage equation reads.
pub(super) fn equation_variables(inputs: &[dae::CoordinateView<'_>]) -> Vec<u32> {
    inputs.iter().filter_map(|&input| variable(input)).collect()
}

pub(super) fn variable(coordinate: dae::CoordinateView<'_>) -> Option<u32> {
    match coordinate {
        dae::CoordinateView::Algebraic(v) => Some(v.index()),
        dae::CoordinateView::State(v) => Some(v.index()),
        dae::CoordinateView::Parameter(v) => Some(v.index()),
        dae::CoordinateView::Input(v) => Some(v.index()),
        dae::CoordinateView::DiscreteReal(v) => Some(v.index()),
        dae::CoordinateView::DiscreteValue(v) => Some(v.index()),
        _ => None,
    }
}

fn typed(kind: &solve::SolveValueType, values: &[f64]) -> Result<TypedValue, StructuralError> {
    let elements = values
        .iter()
        .map(|&value| {
            if !value.is_finite() {
                return Err(failure("non-finite trial value"));
            }
            Ok(match kind.element_type() {
                solve::SolveScalarType::Real { .. } => {
                    solve::SolveValueKind::Real64(value.to_bits())
                }
                solve::SolveScalarType::Integer(_)
                    if value == value.trunc()
                        && value >= i64::MIN as f64
                        && value < -(i64::MIN as f64) =>
                {
                    solve::SolveValueKind::Integer(value as i64)
                }
                solve::SolveScalarType::Boolean if value == 0. || value == 1. => {
                    solve::SolveValueKind::Boolean(value == 1.)
                }
                _ => return Err(failure("trial value does not preserve its scalar type")),
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    TypedValue::construct(kind.clone(), elements).map_err(failure)
}

fn real_outputs(values: &[TypedValue]) -> Result<Vec<f64>, StructuralError> {
    finite_real_outputs(values)?.ok_or_else(|| failure("non-finite stage residual"))
}

fn finite_real_outputs(values: &[TypedValue]) -> Result<Option<Vec<f64>>, StructuralError> {
    let reals = values
        .iter()
        .flat_map(|v| v.elements())
        .map(|v| match v {
            solve::SolveValueKind::Real64(bits) => Ok(f64::from_bits(*bits)),
            _ => Err(failure("non-Real stage output")),
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(reals.iter().all(|value| value.is_finite()).then_some(reals))
}

fn check_assertions(
    roles: &[solve::SolvePureCallOutput],
    values: &[TypedValue],
) -> Result<(), StructuralError> {
    for (role, value) in roles.iter().zip(values) {
        if role.assertion_level() == Some(solve::SolveAssertionLevel::Error)
            && value.elements() != [solve::SolveValueKind::Boolean(true)]
        {
            return Err(failure("trial point violates a source call assertion"));
        }
    }
    Ok(())
}

/// A refusal of the trial point's own values keeps the span of the
/// declaration or expression that could not be evaluated.
fn numeric_failure(error: rumoca_eval_dae::NumericEvaluationError) -> StructuralError {
    StructuralError::ContractViolation {
        reason: format!("independent state selection: {error}"),
        span: error.span(),
    }
}
