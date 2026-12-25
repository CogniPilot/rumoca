//! How far the values a level settled on are from an exact solution.
//!
//! A level leaves some of its unknowns free, and any value of a free one belongs
//! to an exact solution. Which are free is a choice, made here so that the
//! others follow one equation at a time: an unknown that only one equation reads
//! is taken from that equation, the equation is set aside, and the rest are
//! searched again. In the reverse order each equation then has one unknown whose
//! error is not known yet, and gives it: with `r` the residual and `a` the
//! coefficient of the unknown, which must not depend on it, the exact value is
//! within `(|r| + error of r) / (|a| - error of a)`.
//!
//! Equations that every such step leaves over have to be solved together. Their
//! unknowns have no proven bound.

use super::evaluation::{
    TrialPoint, direction_arguments, directional_errors, equation_jacobian, residual_rows,
    stage_columns,
};
use super::known_errors::KnownErrors;
use super::*;
use crate::{FormalDerivativePrograms, FormalResidualProgram, FormalStageProgram};
use rumoca_eval_solve::{TypedValue, eval_pure_call_directional};
use solve::SolveValueKind;
use std::collections::{BTreeMap, BTreeSet};

type Column<'source, 'formal> = (FormalStageCoordinate<'source, 'formal>, usize);

impl KnownErrors {
    /// Bound the values of `stage` as they are now, and those of the settled
    /// levels before it.
    pub(super) fn solve_through(
        &mut self,
        point: &TrialPoint,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        stage: &FormalStageProgram<'_, '_, '_>,
    ) -> Result<(), StructuralError> {
        let level = stage.stage().level();
        let stages = programs.stages();
        while let Some(settled) = stages.get(self.settled_levels)
            && settled.stage().level() < level
        {
            self.solve_level(point, programs, settled)?;
            self.settled_levels += 1;
        }
        self.solve_level(point, programs, stage)
    }

    fn solve_level(
        &mut self,
        point: &TrialPoint,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        stage: &FormalStageProgram<'_, '_, '_>,
    ) -> Result<(), StructuralError> {
        let columns = stage_columns(stage);
        self.assume(&columns, |_| f64::INFINITY);
        let rows = LevelRows::read(self, point, programs, stage, &columns)?;
        let order = rows.one_at_a_time();
        self.assume(&columns, |column| order.before_solving(column));
        for &(row, column) in order.steps.iter().rev() {
            let (equation, element) = rows.rows[row];
            let error = self
                .step_error(point, programs, equation, element, columns[column])?
                .unwrap_or(f64::INFINITY);
            self.set(columns[column], error);
        }
        Ok(())
    }

    /// The error of the one unknown of `row` whose error is not known, or `None`
    /// where the row does not prove one.
    fn step_error(
        &mut self,
        point: &TrialPoint,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        equation: &FormalResidualProgram<'_, '_>,
        row: usize,
        column: Column<'_, '_>,
    ) -> Result<Option<f64>, StructuralError> {
        let arguments = point.arguments(equation)?;
        let directions = direction_arguments(equation, &arguments, column.0, column.1)?;
        let owner = equation.site().owner();
        let outputs =
            eval_pure_call_directional(programs.table(), owner, &directions).map_err(failure)?;
        let real = |tangent: bool| element(&outputs, equation, tangent, row);
        let (Some(residual), Some(slope)) = (real(false), real(true)) else {
            return Ok(None);
        };
        // The slope is that of every value of the unknown, or has no bound.
        let formal = programs.formal();
        let anywhere = self.of_equation(point, formal, equation, &arguments);
        let slope_errors = directional_errors(programs, equation, &directions, &anywhere)?;
        // The residual is that of the value the unknown has now.
        self.set(column, 0.0);
        let here = self.of_equation(point, formal, equation, &arguments);
        let residual_errors = directional_errors(programs, equation, &directions, &here)?;
        let bound = |errors: &[Vec<f64>], tangent: usize| {
            let outputs = errors.iter().take(2 * equation.residual_outputs());
            outputs.skip(tangent).step_by(2).flatten().nth(row).copied()
        };
        let (Some(slope_error), Some(residual_error)) =
            (bound(&slope_errors, 1), bound(&residual_errors, 0))
        else {
            return Ok(None);
        };
        let least = (slope.abs() - slope_error) * (1.0 - f64::EPSILON);
        let error = (residual.abs() + residual_error) / least * (1.0 + 4.0 * f64::EPSILON);
        Ok((least > 0.0 && error.is_finite()).then_some(error))
    }

    fn assume(&mut self, columns: &[Column<'_, '_>], error: impl Fn(usize) -> f64) {
        for (index, &column) in columns.iter().enumerate() {
            self.set(column, error(index));
        }
    }

    fn set(&mut self, (coordinate, scalar): Column<'_, '_>, error: f64) {
        let count = coordinate.value_variable().scalar_count();
        self.solved
            .entry(coordinate.value().index())
            .or_insert_with(|| vec![f64::INFINITY; count])[scalar] = error;
    }
}

/// Element `row` of the residual of `equation`, or of its tangent.
fn element(
    outputs: &[TypedValue],
    equation: &FormalResidualProgram<'_, '_>,
    tangent: bool,
    row: usize,
) -> Option<f64> {
    let outputs = outputs.iter().take(2 * equation.residual_outputs());
    let mut elements = outputs
        .skip(usize::from(tangent))
        .step_by(2)
        .flat_map(|output| output.elements());
    match elements.nth(row)? {
        SolveValueKind::Real64(bits) => Some(f64::from_bits(*bits)),
        _ => None,
    }
}

/// The scalar rows of a level and the columns each may depend on.
struct LevelRows<'level, 'source, 'formal> {
    /// The equation of each row, and the element of its residual.
    rows: Vec<(&'level FormalResidualProgram<'source, 'formal>, usize)>,
    /// The size of each entry that is not zero for every value of the unknowns.
    entries: Vec<Vec<(usize, f64)>>,
    columns: usize,
}

impl<'level, 'source, 'formal> LevelRows<'level, 'source, 'formal> {
    /// `known` holds no bound for any unknown of the level, so an entry with a
    /// bound is the same for all their values.
    fn read(
        known: &mut KnownErrors,
        point: &TrialPoint,
        programs: &FormalDerivativePrograms<'_, '_, '_>,
        stage: &'level FormalStageProgram<'_, 'source, 'formal>,
        columns: &[Column<'_, '_>],
    ) -> Result<Self, StructuralError> {
        let errors = point.entry_errors(known, programs, stage, columns)?;
        let mut rows = Vec::new();
        let mut values = Vec::new();
        for equation in stage.equations() {
            let count = residual_rows(equation);
            rows.extend((0..count).map(|element| (equation, element)));
            let arguments = point.arguments(equation)?;
            values.extend(equation_jacobian(
                programs, equation, &arguments, columns, count,
            )?);
        }
        let entries = values
            .chunks(columns.len().max(1))
            .zip(errors.chunks(columns.len().max(1)))
            .map(|(values, errors)| {
                let entries = values.iter().zip(errors).enumerate();
                entries
                    .filter(|(_, (value, error))| **value != 0.0 || **error != 0.0)
                    .map(|(column, (value, _))| (column, value.abs()))
                    .collect()
            })
            .collect();
        Ok(Self {
            rows,
            entries,
            columns: columns.len(),
        })
    }

    fn one_at_a_time(&self) -> SolveOrder {
        let mut readers = vec![BTreeSet::new(); self.columns];
        for (row, entries) in self.entries.iter().enumerate() {
            for &(column, _) in entries {
                readers[column].insert(row);
            }
        }
        // Each column that only one row reads, with that row.
        let mut read_once = (0..self.columns)
            .filter_map(|column| Some((column, only_reader(&readers[column])?)))
            .collect::<BTreeMap<_, _>>();
        let mut steps = Vec::new();
        while let Some((&column, &row)) = read_once.first_key_value() {
            // Of the unknowns only this row reads, `column` among them, the one
            // it reads most strongly is the best determined.
            let unknown = self.entries[row]
                .iter()
                .filter(|(column, _)| read_once.contains_key(column))
                .max_by(|a, b| a.1.total_cmp(&b.1).then(b.0.cmp(&a.0)))
                .map_or(column, |entry| entry.0);
            steps.push((row, unknown));
            for &(column, _) in &self.entries[row] {
                readers[column].remove(&row);
                match only_reader(&readers[column]) {
                    Some(reader) => read_once.insert(column, reader),
                    None => read_once.remove(&column),
                };
            }
        }
        let left_over = readers.iter().map(|readers| !readers.is_empty()).collect();
        SolveOrder { steps, left_over }
    }
}

/// The one row of `readers`, or `None` where there are none or several.
fn only_reader(readers: &BTreeSet<usize>) -> Option<usize> {
    let mut readers = readers.iter().copied();
    let first = readers.next()?;
    readers.next().is_none().then_some(first)
}

struct SolveOrder {
    /// The row set aside and the unknown it gives, from the last to be solved
    /// to the first.
    steps: Vec<(usize, usize)>,
    /// Whether equations that have to be solved together read the column.
    left_over: Vec<bool>,
}

impl SolveOrder {
    /// The error of a column before the first step: a free unknown is exact.
    fn before_solving(&self, column: usize) -> f64 {
        let open = self.left_over[column] || self.steps.iter().any(|step| step.1 == column);
        if open { f64::INFINITY } else { 0.0 }
    }
}
