//! Native interpolation and table events shared by DAE and Solve evaluation.

pub mod akima;
mod rows;

pub use rows::{TableRows, validate_table_catalog};

use crate::{ExternalTableData, TableAxis};

const NO_NEXT_TIME_EVENT: f64 = f64::MAX;
const TIME_EVENT_EPS: f64 = 1.0e-12;
const U64_EXCLUSIVE_MAX_AS_F64: f64 = 18_446_744_073_709_551_616.0;
const I64_MIN_AS_F64: f64 = -9_223_372_036_854_775_808.0;
const I64_EXCLUSIVE_MAX_AS_F64: f64 = 9_223_372_036_854_775_808.0;

/// The activation instant and time origin of a parameterized time table.
/// Both operands travel together from the constructor to each table read.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TableClock<T> {
    pub start: T,
    pub shift: T,
}

/// Scalar table operands, including both timing parameters when present.
pub fn table_inputs<T>(
    inputs: impl IntoIterator<Item = T>,
    clock: Option<TableClock<T>>,
) -> impl Iterator<Item = T> {
    inputs
        .into_iter()
        .chain(clock.into_iter().flat_map(|c| [c.start, c.shift]))
}

impl<T> TableClock<T> {
    pub fn map<U>(self, mut f: impl FnMut(T) -> U) -> TableClock<U> {
        TableClock {
            start: f(self.start),
            shift: f(self.shift),
        }
    }

    pub fn try_map<U, E>(self, mut f: impl FnMut(T) -> Result<U, E>) -> Result<TableClock<U>, E> {
        Ok(TableClock {
            start: f(self.start)?,
            shift: f(self.shift)?,
        })
    }
}

fn table_clock(
    table: &ExternalTableData,
    parameters: Option<TableClock<f64>>,
) -> Result<Option<TableClock<f64>>, TableRuntimeError> {
    match (table.axis, parameters) {
        (TableAxis::Abscissa, None) => Ok(None),
        (TableAxis::Time { start, shift }, None)
        | (TableAxis::TimeParameters, Some(TableClock { start, shift }))
            if start.is_finite() && shift.is_finite() =>
        {
            Ok(Some(TableClock { start, shift }))
        }
        _ => Err(TableRuntimeError::InvalidDataShape {
            table_id: table.id,
            reason: "table clock must match the declared axis and have finite operands",
        }),
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum TableRuntimeError {
    InvalidTableId {
        value: f64,
    },
    TableNotFound {
        id: u64,
    },
    InvalidColumn {
        value: f64,
        output_count: usize,
    },
    MissingBounds {
        table_id: u64,
    },
    InvalidColumnMetadata {
        table_id: u64,
        requested_output_col: usize,
        data_col_count: usize,
    },
    InvalidDataShape {
        table_id: u64,
        reason: &'static str,
    },
    PeriodicEventCycleOutOfRange {
        table_id: u64,
        time: f64,
    },
}

impl std::fmt::Display for TableRuntimeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::InvalidTableId { value } => write!(
                f,
                "invalid external table id {value}; expected a finite positive integer id"
            ),
            Self::TableNotFound { id } => {
                write!(f, "external table id {id} was not provided")
            }
            Self::InvalidColumn {
                value,
                output_count,
            } => write!(
                f,
                "invalid external table column {value}; expected an integer in 1..={output_count}"
            ),
            Self::MissingBounds { table_id } => {
                write!(f, "external table id {table_id} has no x bounds")
            }
            Self::InvalidColumnMetadata {
                table_id,
                requested_output_col,
                data_col_count,
            } => {
                if let Some(column) = requested_output_col.checked_add(1) {
                    write!(
                        f,
                        "external table id {table_id} maps output column {column} outside {data_col_count} data columns"
                    )
                } else {
                    write!(
                        f,
                        "external table id {table_id} maps output column index {requested_output_col} outside {data_col_count} data columns"
                    )
                }
            }
            Self::InvalidDataShape { table_id, reason } => {
                write!(
                    f,
                    "external table id {table_id} has invalid data shape: {reason}"
                )
            }
            Self::PeriodicEventCycleOutOfRange { table_id, time } => write!(
                f,
                "external table id {table_id} periodic event cycle is out of range at time {time}"
            ),
        }
    }
}

impl std::error::Error for TableRuntimeError {}

#[derive(Debug, Clone, Copy)]
struct TableLookupResult {
    value: f64,
    curvature: f64,
    slope: f64,
}

pub fn eval_table_bound_value_in(
    table_id: f64,
    max: bool,
    tables: &[ExternalTableData],
) -> Result<f64, TableRuntimeError> {
    table_x_bounds(lookup_external_table(table_id, tables)?)
        .map(|(min, upper)| if max { upper } else { min })
}

impl TableLookupResult {
    fn constant(value: f64) -> Self {
        Self {
            value,
            slope: 0.0,
            curvature: 0.0,
        }
    }
}

/// Quantity read from the active interval of an external table.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, serde::Serialize, serde::Deserialize)]
pub enum TableQuantity {
    Value,
    Slope,
    Curvature,
}

impl TableQuantity {
    /// The table and column are discrete. Only the abscissa has a tangent.
    #[must_use]
    pub const fn derivative(self) -> Option<Self> {
        match self {
            Self::Value => Some(Self::Slope),
            Self::Slope => Some(Self::Curvature),
            Self::Curvature => None,
        }
    }

    pub fn evaluate(
        self,
        table_id: f64,
        column: f64,
        x: f64,
        tables: &[ExternalTableData],
    ) -> Result<f64, TableRuntimeError> {
        self.evaluate_at(table_id, column, x, None, tables)
    }

    pub fn evaluate_at(
        self,
        table_id: f64,
        column: f64,
        x: f64,
        clock: Option<TableClock<f64>>,
        tables: &[ExternalTableData],
    ) -> Result<f64, TableRuntimeError> {
        let table = lookup_external_table(table_id, tables)?;
        let column = table_col_index(table, column)?;
        let result = eval_table_1d_lookup(table, column, x, table_clock(table, clock)?)?;
        Ok(match self {
            Self::Value => result.value,
            Self::Slope => result.slope,
            Self::Curvature => result.curvature,
        })
    }
}

pub fn eval_table_lookup_value_in(
    table_id: f64,
    col_arg: f64,
    x: f64,
    tables: &[ExternalTableData],
) -> Result<f64, TableRuntimeError> {
    TableQuantity::Value.evaluate(table_id, col_arg, x, tables)
}

pub fn eval_table_lookup_slope_value_in(
    table_id: f64,
    col_arg: f64,
    x: f64,
    tables: &[ExternalTableData],
) -> Result<f64, TableRuntimeError> {
    TableQuantity::Slope.evaluate(table_id, col_arg, x, tables)
}

pub fn eval_table_curvature(
    table_id: f64,
    col_arg: f64,
    x: f64,
    tables: &[ExternalTableData],
) -> Result<f64, TableRuntimeError> {
    TableQuantity::Curvature.evaluate(table_id, col_arg, x, tables)
}

pub fn eval_time_table_next_event_value_in(
    table_id: f64,
    time_in: f64,
    tables: &[ExternalTableData],
) -> Result<f64, TableRuntimeError> {
    eval_time_table_next_event_at(table_id, time_in, None, tables)
}

pub fn eval_time_table_next_event_at(
    table_id: f64,
    time_in: f64,
    clock: Option<TableClock<f64>>,
    tables: &[ExternalTableData],
) -> Result<f64, TableRuntimeError> {
    let table = lookup_external_table(table_id, tables)?;
    eval_time_table_next_event(table, time_in, table_clock(table, clock)?)
}

fn lookup_external_table(
    table_id: f64,
    tables: &[ExternalTableData],
) -> Result<&ExternalTableData, TableRuntimeError> {
    let id = external_table_id(table_id)?;
    tables
        .iter()
        .find(|table| table.id == id)
        .ok_or(TableRuntimeError::TableNotFound { id })
}

fn external_table_id(table_id: f64) -> Result<u64, TableRuntimeError> {
    if !table_id.is_finite() {
        return Err(TableRuntimeError::InvalidTableId { value: table_id });
    }
    let rounded = table_id.round();
    if (rounded - table_id).abs() > 1.0e-6 || rounded <= 0.0 || rounded >= U64_EXCLUSIVE_MAX_AS_F64
    {
        return Err(TableRuntimeError::InvalidTableId { value: table_id });
    }
    Ok(rounded as u64)
}

fn table_col_index(table: &ExternalTableData, col_arg: f64) -> Result<usize, TableRuntimeError> {
    let rounded = col_arg.round();
    let output_count = table_output_count(table);
    if !rounded.is_finite()
        || (rounded - col_arg).abs() > 1.0e-9
        || rounded < 1.0
        || rounded > output_count as f64
    {
        return Err(TableRuntimeError::InvalidColumn {
            value: col_arg,
            output_count,
        });
    }
    Ok(rounded as usize - 1)
}

fn table_output_count(table: &ExternalTableData) -> usize {
    if table.columns.is_empty() {
        match table.data.first() {
            Some(row) => match row.len() {
                0 => 0,
                len => len - 1,
            },
            None => 0,
        }
    } else {
        table.columns.len()
    }
}

fn table_x_bounds(table: &ExternalTableData) -> Result<(f64, f64), TableRuntimeError> {
    let first = table
        .data
        .first()
        .and_then(|row| row.first())
        .copied()
        .ok_or(TableRuntimeError::MissingBounds { table_id: table.id })?;
    let last = table
        .data
        .last()
        .and_then(|row| row.first())
        .copied()
        .ok_or(TableRuntimeError::MissingBounds { table_id: table.id })?;
    Ok((first, last))
}

fn selected_table_column(
    columns: &[usize],
    table_id: u64,
    requested_output_col: usize,
    data_col_count: usize,
) -> Result<usize, TableRuntimeError> {
    if data_col_count == 0 {
        return Err(TableRuntimeError::InvalidColumnMetadata {
            table_id,
            requested_output_col,
            data_col_count,
        });
    }
    if columns.is_empty() {
        let Some(data_col) = requested_output_col.checked_add(1) else {
            return Err(TableRuntimeError::InvalidColumnMetadata {
                table_id,
                requested_output_col,
                data_col_count,
            });
        };
        if data_col < data_col_count {
            return Ok(data_col);
        }
        return Err(TableRuntimeError::InvalidColumnMetadata {
            table_id,
            requested_output_col,
            data_col_count,
        });
    }
    let data_col = columns
        .get(requested_output_col)
        .copied()
        .and_then(|column| column.checked_sub(1))
        .filter(|data_col| *data_col < data_col_count);
    data_col.ok_or(TableRuntimeError::InvalidColumnMetadata {
        table_id,
        requested_output_col,
        data_col_count,
    })
}

/// The event clock adds the period offset first, then the time shift.
fn event_time(knot: f64, offset: f64, shift: f64) -> f64 {
    knot + offset + shift
}

/// The rightmost row reached on the event clock and the local interpolation
/// coordinate. Subtracting a shift can round an event below its knot or
/// round its predecessor onto the knot. Neither can decide the active row.
struct TablePosition {
    row: usize,
    x: f64,
    outside: bool,
}

fn table_position(
    table: &ExternalTableData,
    input: f64,
    shift: f64,
    (first, last): (f64, f64),
) -> Result<TablePosition, TableRuntimeError> {
    let mut x = input - shift;
    let mut query = input;
    let mut outside = input < first + shift || input > last + shift;
    let mut offset = 0.0;
    if outside && table.extrapolation == 3 && last > first {
        let period = last - first;
        let distance = x - first;
        let mut wrapped = distance % period;
        if wrapped < 0.0 {
            wrapped += period;
        }
        x = first + wrapped;
        // Only timed tables have a scheduled instant in each period.
        match table.axis {
            TableAxis::Abscissa => query = x,
            TableAxis::Time { .. } | TableAxis::TimeParameters => {
                offset = (distance / period).floor() * period
            }
        }
        outside = false;
    }

    let at = |knot| event_time(knot, offset, shift);
    let end = table
        .data
        .partition_point(|row| row.first().is_some_and(|&knot| at(knot) <= query));
    let row = end.saturating_sub(1);
    let knot = table_row_x(table, row)?;
    if at(knot) == query {
        x = knot;
    }
    Ok(TablePosition { row, x, outside })
}

fn eval_table_1d_lookup(
    table: &ExternalTableData,
    requested_output_col: usize,
    x: f64,
    clock: Option<TableClock<f64>>,
) -> Result<TableLookupResult, TableRuntimeError> {
    let data_col_count =
        table
            .data
            .first()
            .map(Vec::len)
            .ok_or(TableRuntimeError::InvalidDataShape {
                table_id: table.id,
                reason: "table data is empty",
            })?;
    if data_col_count < 2 {
        return Err(TableRuntimeError::InvalidDataShape {
            table_id: table.id,
            reason: "first row must contain x and at least one output column",
        });
    }
    let output_col = selected_table_column(
        &table.columns,
        table.id,
        requested_output_col,
        data_col_count,
    )?;
    let bounds = table_x_bounds(table)?;
    let shift = match clock {
        Some(clock) if x < clock.start => return Ok(TableLookupResult::constant(0.0)),
        Some(clock) => clock.shift,
        None => 0.0,
    };
    let position = table_position(table, x, shift, bounds)?;
    let last = table.data.len() - 1;
    let held = || table_row_value(table, position.row, output_col).map(TableLookupResult::constant);
    // A held exterior value is the outer limit. At the jump itself the
    // rightmost repeated row is the value, even at the first or last knot.
    if last == 0
        || bounds.0 == bounds.1
        || (position.outside && table.extrapolation != 2)
        || (!position.outside && table.smoothness == 3)
    {
        return held();
    }
    let k = position.row.min(last - 1);
    let x0 = table_row_x(table, k)?;
    let x1 = table_row_x(table, k + 1)?;
    if (x1 - x0).abs() <= f64::EPSILON {
        return held();
    }

    // ContinuousDerivative smoothness (Akima cubic Hermite spline). The Akima
    // construction needs at least three knots to fabricate its boundary
    // secants; ModelicaStandardTables.c falls back to linear segments for a
    // two-row table, so a shorter table keeps the linear path below.
    if table.smoothness == 2 && table.data.len() >= 3 {
        return akima::evaluate(table, output_col, &position, k);
    }

    let y0 = table_row_value(table, k, output_col)?;
    let y1 = table_row_value(table, k + 1, output_col)?;
    let slope = (y1 - y0) / (x1 - x0);
    Ok(TableLookupResult {
        value: y0 + (position.x - x0) * slope,
        curvature: 0.0,
        slope,
    })
}

fn eval_time_table_next_event(
    table: &ExternalTableData,
    time_in: f64,
    clock: Option<TableClock<f64>>,
) -> Result<f64, TableRuntimeError> {
    let shift = match clock {
        Some(clock) if time_in < clock.start => return Ok(clock.start),
        Some(_) if table.data.len() == 1 => return Ok(NO_NEXT_TIME_EVENT),
        Some(clock) => clock.shift,
        None => 0.0,
    };
    let knots: Vec<f64> = table
        .data
        .iter()
        .filter_map(|row| row.first().copied())
        .filter(|x| x.is_finite())
        .collect();
    if knots.is_empty() {
        return Ok(NO_NEXT_TIME_EVENT);
    }

    if table.extrapolation == 3
        && let Some(next) = next_periodic_time_event(table, &knots, time_in, shift)?
    {
        return Ok(next);
    }

    Ok(knots
        .into_iter()
        .map(|x| event_time(x, 0.0, shift))
        .find(|x| *x > time_in + TIME_EVENT_EPS)
        .unwrap_or(NO_NEXT_TIME_EVENT))
}

fn next_periodic_time_event(
    table: &ExternalTableData,
    knots: &[f64],
    time_in: f64,
    shift: f64,
) -> Result<Option<f64>, TableRuntimeError> {
    let (x_min, x_max) = table_x_bounds(table)?;
    let span = x_max - x_min;
    if span <= TIME_EVENT_EPS {
        return Ok(None);
    }
    let cycle = finite_floor_to_i64((time_in - shift - x_min) / span, table.id, time_in)?;
    let start = cycle
        .checked_sub(1)
        .ok_or(TableRuntimeError::PeriodicEventCycleOutOfRange {
            table_id: table.id,
            time: time_in,
        })?;
    let end = cycle
        .checked_add(2)
        .ok_or(TableRuntimeError::PeriodicEventCycleOutOfRange {
            table_id: table.id,
            time: time_in,
        })?;
    Ok((start..=end)
        .flat_map(|n| {
            let offset = (n as f64) * span;
            knots
                .iter()
                .copied()
                .map(move |x| event_time(x, offset, shift))
        })
        .filter(|candidate| *candidate > time_in + TIME_EVENT_EPS)
        .min_by(|a, b| a.total_cmp(b)))
}

fn table_row_x(table: &ExternalTableData, row_idx: usize) -> Result<f64, TableRuntimeError> {
    table
        .data
        .get(row_idx)
        .and_then(|row| row.first())
        .copied()
        .ok_or(TableRuntimeError::InvalidDataShape {
            table_id: table.id,
            reason: "row is missing the x column",
        })
}

fn table_row_value(
    table: &ExternalTableData,
    row_idx: usize,
    col_idx: usize,
) -> Result<f64, TableRuntimeError> {
    table
        .data
        .get(row_idx)
        .and_then(|row| row.get(col_idx))
        .copied()
        .ok_or(TableRuntimeError::InvalidDataShape {
            table_id: table.id,
            reason: "row is missing the selected output column",
        })
}

fn finite_floor_to_i64(value: f64, table_id: u64, time: f64) -> Result<i64, TableRuntimeError> {
    let floored = value.floor();
    if !floored.is_finite() || !(I64_MIN_AS_F64..I64_EXCLUSIVE_MAX_AS_F64).contains(&floored) {
        return Err(TableRuntimeError::PeriodicEventCycleOutOfRange { table_id, time });
    }
    Ok(floored as i64)
}

#[cfg(test)]
mod tests {
    use super::{
        ExternalTableData, TableAxis, TableClock, TableQuantity, TableRuntimeError,
        eval_table_lookup_slope_value_in, eval_table_lookup_value_in,
        eval_time_table_next_event_at,
    };

    /// A single-column 1D table with the given knots and the given smoothness
    /// and extrapolation runtime codes.
    fn table_1d(
        knots: &[(f64, f64)],
        smoothness: i64,
        extrapolation: i64,
    ) -> Vec<ExternalTableData> {
        vec![ExternalTableData {
            id: 1,
            data: knots.iter().map(|&(x, y)| vec![x, y]).collect(),
            columns: vec![2],
            smoothness,
            extrapolation,
            axis: crate::TableAxis::Abscissa,
        }]
    }

    fn value_at(tables: &[ExternalTableData], x: f64) -> f64 {
        eval_table_lookup_value_in(1.0, 1.0, x, tables).expect("table lookup")
    }

    fn slope_at(tables: &[ExternalTableData], x: f64) -> f64 {
        eval_table_lookup_slope_value_in(1.0, 1.0, x, tables).expect("table slope")
    }

    const AKIMA: i64 = 2;
    const LAST_TWO_POINTS: i64 = 2;
    const HOLD_LAST_POINT: i64 = 1;
    const CONSTANT_SEGMENTS: i64 = 3;

    #[test]
    fn values_and_events_reject_missing_extra_or_nonfinite_clock_parameters() {
        let mut tables = table_1d(&[(0., 1.), (1., 2.)], 1, HOLD_LAST_POINT);
        let clock = |start, shift| Some(TableClock { start, shift });
        let fixed = TableAxis::Time {
            start: 0.,
            shift: 0.,
        };
        for (axis, supplied) in [
            (TableAxis::Abscissa, clock(0., 0.)),
            (fixed, clock(0., 0.)),
            (TableAxis::TimeParameters, None),
            (TableAxis::TimeParameters, clock(f64::NAN, 0.)),
            (TableAxis::TimeParameters, clock(0., f64::INFINITY)),
        ] {
            tables[0].axis = axis;
            for result in [
                TableQuantity::Value.evaluate_at(1., 1., 0.5, supplied, &tables),
                eval_time_table_next_event_at(1., 0.5, supplied, &tables),
            ] {
                assert!(matches!(
                    result,
                    Err(TableRuntimeError::InvalidDataShape { table_id: 1, .. })
                ));
            }
        }
    }

    #[test]
    fn a_table_with_one_abscissa_steps_there() {
        // `BooleanTable(table = {700})` builds `[700, 0; 700, 1]`.
        let table = table_1d(
            &[(700.0, 0.0), (700.0, 1.0)],
            CONSTANT_SEGMENTS,
            HOLD_LAST_POINT,
        );
        assert_eq!(value_at(&table, 0.0), 0.0);
        assert_eq!(value_at(&table, 699.9), 0.0);
        assert_eq!(value_at(&table, 700.0), 1.0);
        assert_eq!(value_at(&table, 800.0), 1.0);
    }

    #[test]
    fn repeated_endpoints_use_interior_segments_and_outer_limits() {
        let knots = [(0.0, 2.0), (0.0, 4.0), (1.0, 6.0), (1.0, 3.0)];
        for (smoothness, extrapolation, slope) in [
            (1, HOLD_LAST_POINT, 2.0),
            (1, LAST_TWO_POINTS, 2.0),
            (CONSTANT_SEGMENTS, HOLD_LAST_POINT, 0.0),
            (CONSTANT_SEGMENTS, LAST_TWO_POINTS, 0.0),
        ] {
            let tables = table_1d(&knots, smoothness, extrapolation);
            for (x, expected) in [(-0.25, 2.0), (0.0, 4.0), (1.0, 3.0), (1.25, 3.0)] {
                assert_eq!(value_at(&tables, x), expected, "x={x}");
            }
            assert_eq!(slope_at(&tables, -0.25), 0.0);
            assert_eq!(slope_at(&tables, 0.0), slope);
            assert_eq!(value_at(&tables, 0.5), 4.0 + slope * 0.5);
            assert_eq!(slope_at(&tables, 1.0), 0.0);
        }
    }

    #[test]
    fn shifted_jump_occurs_at_the_scheduled_float() {
        let knots = [(0.0, 0.0), (0.5, 0.0), (0.5, 1.0), (1.0, 1.0)];
        for (shift, query) in [(0.2, 0.2), (-0.375, 0.0)] {
            for extrapolation in [HOLD_LAST_POINT, LAST_TWO_POINTS, 3] {
                let mut tables = table_1d(&knots, 1, extrapolation);
                tables[0].axis = crate::TableAxis::Time { start: 0.0, shift };
                let event =
                    super::eval_time_table_next_event_value_in(1.0, query, &tables).unwrap();
                assert_eq!(value_at(&tables, event.next_down()), 0.0);
                assert_eq!(value_at(&tables, event), 1.0);
                assert_eq!(value_at(&tables, event.next_up()), 1.0);
            }
        }
    }

    #[test]
    fn activation_shift_and_period_are_independent() {
        use super::{
            eval_table_bound_value_in, eval_table_curvature, eval_time_table_next_event_value_in,
        };

        let mut tables = table_1d(&[(0.0, 2.0), (1.0, 4.0), (3.0, 8.0)], 1, 3);
        tables[0].axis = crate::TableAxis::Time {
            start: 0.5,
            shift: -1.0,
        };
        let next = |t| eval_time_table_next_event_value_in(1.0, t, &tables).unwrap();
        assert_eq!(next(-1.0), 0.5);
        assert_eq!(next(0.5), 2.0);
        assert_eq!(next(2.0), 3.0);
        assert_eq!(next(5.0), 6.0);
        assert_eq!(value_at(&tables, 0.25), 0.0);
        assert_eq!(slope_at(&tables, 0.25), 0.0);
        assert_eq!(eval_table_curvature(1.0, 1.0, 0.25, &tables).unwrap(), 0.0);
        assert_eq!(value_at(&tables, 0.5), 5.0);
        assert_eq!(slope_at(&tables, 0.5), 2.0);
        assert_eq!(value_at(&tables, 3.5), 5.0);
        assert_eq!(eval_table_bound_value_in(1.0, false, &tables).unwrap(), 0.0);
        assert_eq!(eval_table_bound_value_in(1.0, true, &tables).unwrap(), 3.0);
    }

    #[test]
    fn akima_reproduces_a_quadratic_exactly() {
        // On an evenly spaced sample of y = x^2, the fabricated boundary
        // secants make every Akima knot slope equal 2*x, so the interpolant is
        // the exact quadratic (its cubic term vanishes).
        let tables = table_1d(
            &[(0.0, 0.0), (1.0, 1.0), (2.0, 4.0), (3.0, 9.0), (4.0, 16.0)],
            AKIMA,
            LAST_TWO_POINTS,
        );
        assert!((value_at(&tables, 0.5) - 0.25).abs() < 1e-12);
        assert!((slope_at(&tables, 0.5) - 1.0).abs() < 1e-12);
        assert!((value_at(&tables, 2.5) - 6.25).abs() < 1e-12);
        assert!((slope_at(&tables, 2.5) - 5.0).abs() < 1e-12);
        // The knots are reproduced with a slope matching the exact derivative.
        assert!((value_at(&tables, 3.0) - 9.0).abs() < 1e-12);
        assert!((slope_at(&tables, 3.0) - 6.0).abs() < 1e-12);
    }

    #[test]
    fn akima_evaluates_a_genuine_cubic_interval() {
        // An oscillating table forces non-zero cubic terms. The hand-computed
        // Akima knot slopes are [2, 0, 0, 2]; interval 1 has coefficients
        // c0 = 2, c1 = -3, c2 = 0 in the local coordinate, so the midpoint
        // value is 0.5 and its slope is -1.5.
        let tables = table_1d(
            &[(0.0, 0.0), (1.0, 1.0), (2.0, 0.0), (3.0, 1.0)],
            AKIMA,
            LAST_TWO_POINTS,
        );
        assert!((value_at(&tables, 1.5) - 0.5).abs() < 1e-12);
        assert!((slope_at(&tables, 1.5) - (-1.5)).abs() < 1e-12);
        // The first interval overshoots the linear chord (0.75 > 0.5),
        // demonstrating the continuous-derivative shape.
        assert!((value_at(&tables, 0.5) - 0.75).abs() < 1e-12);
    }

    #[test]
    fn akima_last_two_points_continues_the_boundary_tangent() {
        // Below the first knot the boundary tangent (slope = Akima slope at the
        // first knot = 2) is continued; above the last knot the tangent uses
        // the right-boundary cubic derivative (also 2 here).
        let tables = table_1d(
            &[(0.0, 0.0), (1.0, 1.0), (2.0, 0.0), (3.0, 1.0)],
            AKIMA,
            LAST_TWO_POINTS,
        );
        assert!((value_at(&tables, -0.5) - (-1.0)).abs() < 1e-12);
        assert!((slope_at(&tables, -0.5) - 2.0).abs() < 1e-12);
        assert!((value_at(&tables, 3.5) - 2.0).abs() < 1e-12);
        assert!((slope_at(&tables, 3.5) - 2.0).abs() < 1e-12);
    }

    #[test]
    fn akima_hold_last_point_holds_the_boundary_knot() {
        // A holding extrapolation clamps to the boundary knot value with a zero
        // reported slope, independent of the Akima boundary tangent.
        let tables = table_1d(
            &[(0.0, 0.0), (1.0, 1.0), (2.0, 0.0), (3.0, 1.0)],
            AKIMA,
            HOLD_LAST_POINT,
        );
        assert!((value_at(&tables, -0.5) - 0.0).abs() < 1e-12);
        assert!(slope_at(&tables, -0.5).abs() < 1e-12);
        assert!((value_at(&tables, 3.5) - 1.0).abs() < 1e-12);
        assert!(slope_at(&tables, 3.5).abs() < 1e-12);
    }

    #[test]
    fn akima_falls_back_to_linear_for_two_row_tables() {
        // With only two knots the Akima construction cannot fabricate its
        // boundary secants, so a two-row table interpolates linearly, matching
        // the ModelicaStandardTables.c fallback.
        let tables = table_1d(&[(0.0, 0.0), (2.0, 4.0)], AKIMA, LAST_TWO_POINTS);
        assert!((value_at(&tables, 1.0) - 2.0).abs() < 1e-12);
        assert!((slope_at(&tables, 1.0) - 2.0).abs() < 1e-12);
    }
}
