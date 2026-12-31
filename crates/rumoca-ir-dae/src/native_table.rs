//! Recognition of native `ModelicaStandardTables` interpolation entry points.
//!
//! The standard-library table blocks read their data through external C
//! functions (MLS §12.9) whose opaque ExternalObject handle the DAE folds to an
//! integer table id. Lowering passes recognize these consuming entry points by
//! their declared C symbol so the interpolation is projected and lowered onto
//! the solver's native table operators instead of foreign C code.

use crate::{
    CoordinateView, DaeView, ExprId, ExpressionOperands, ExpressionOperation, FunctionId,
    FunctionView,
};
use rumoca_core::table_runtime::TableClock;

const COMBI_TABLE_1D_PREFIX: &str = "ModelicaStandardTables_CombiTable1D_";
const COMBI_TIME_TABLE_PREFIX: &str = "ModelicaStandardTables_CombiTimeTable_";

/// One native table interpolation operator, identified by its C entry point.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NativeTableOperator {
    /// `getValue`: interpolate the table at the abscissa argument.
    Lookup,
    /// `getDerValue`: the interpolation slope times the abscissa derivative.
    Slope,
    /// `minimumAbscissa`/`minimumTime`: the lower abscissa bound.
    BoundsMin,
    /// `maximumAbscissa`/`maximumTime`: the upper abscissa bound.
    BoundsMax,
    /// `nextTimeEvent`: the next table time event at or after the argument.
    NextEvent,
}

impl NativeTableOperator {
    /// The native table operator a C symbol denotes, if it is one of the
    /// recognized `ModelicaStandardTables` consuming entry points. Constructor
    /// (`_init*`) and destructor (`_close`) symbols are not operators and
    /// return `None`.
    pub fn from_symbol(symbol: &str) -> Option<Self> {
        Self::from_table_1d_symbol(symbol).or_else(|| {
            match symbol.strip_prefix(COMBI_TIME_TABLE_PREFIX)? {
                "getValue" => Some(Self::Lookup),
                "getDerValue" => Some(Self::Slope),
                "minimumTime" => Some(Self::BoundsMin),
                "maximumTime" => Some(Self::BoundsMax),
                "nextTimeEvent" => Some(Self::NextEvent),
                _ => None,
            }
        })
    }

    /// Only the one-dimensional ABI takes a single continuous input and
    /// no previous/next time event arguments.
    pub fn from_table_1d_symbol(symbol: &str) -> Option<Self> {
        match symbol.strip_prefix(COMBI_TABLE_1D_PREFIX)? {
            "getValue" => Some(Self::Lookup),
            "getDerValue" => Some(Self::Slope),
            "minimumAbscissa" => Some(Self::BoundsMin),
            "maximumAbscissa" => Some(Self::BoundsMax),
            _ => None,
        }
    }

    /// A one-dimensional lookup suitable for nominal evaluation and
    /// differentiation with a single independent input.
    pub fn is_direct_lookup<'dae>(view: DaeView<'dae>, function: FunctionView<'dae>) -> bool {
        function.parameters().len() == 3 && Self::direct(view, function) == Some(Self::Lookup)
    }

    /// MLS §12.9.7. The constructor replaces the external object with an
    /// Integer handle. Verify each scalar formal's identity, including the
    /// scheduling arguments that a native time-table operation does not load.
    fn direct<'dae>(view: DaeView<'dae>, function: FunctionView<'dae>) -> Option<Self> {
        use crate::ScalarType::{Integer, Real};
        let external = function.external()?;
        let symbol = external.symbol();
        let operator = Self::from_symbol(symbol.as_str())?;
        let timed = symbol.as_str().starts_with(COMBI_TIME_TABLE_PREFIX);
        let inputs: &[_] = match operator {
            Self::Lookup if timed => &[Integer, Integer, Real, Real, Real],
            Self::Lookup => &[Integer, Integer, Real],
            Self::Slope if timed => &[Integer, Integer, Real, Real, Real, Real],
            Self::Slope => &[Integer, Integer, Real, Real],
            Self::BoundsMin | Self::BoundsMax => &[Integer],
            Self::NextEvent => &[Integer, Real],
        };
        let result = function
            .result_types()
            .get(0)
            .and_then(|id| view.value_type(id));
        if external.language() != crate::ExternalLanguage::C
            || !external.purity().is_pure()
            || function.parameters().len() != inputs.len()
            || external.result().is_none()
            || function.result_types().len() != 1
            || !result.is_some_and(|ty| ty.is_scalar() && ty.scalar_type() == Real)
            || external.argument_count() != inputs.len()
        {
            return None;
        }
        for ((argument, parameter), &expected) in
            external.arguments().zip(function.parameters()).zip(inputs)
        {
            let crate::ExternalArgumentView::Input(id) = argument else {
                return None;
            };
            let node = view.expression(id)?;
            let crate::ExpressionOperation::Coordinate(crate::CoordinateView::FunctionParameter(
                id,
            )) = node.operation()
            else {
                return None;
            };
            if parameter.id() != id
                || !node.value_type().is_scalar()
                || node.value_type().scalar_type() != expected
            {
                return None;
            }
        }
        Some(operator)
    }
}

/// Operands consumed by a native scalar table operation. A time table's C
/// interface also takes two event cursors. The native lookup selects its
/// segment by the abscissa and the solver schedules knots separately. The
/// two cursors are therefore absent from both the scalar code and its reads.
#[derive(Clone, Copy)]
pub enum NativeTableCall<T> {
    Interpolate {
        table_id: T,
        column: T,
        input: T,
        clock: Option<TableClock<T>>,
        derivative: Option<T>,
    },
    Bounds {
        table_id: T,
        max: bool,
    },
    NextEvent {
        table_id: T,
        time: T,
        clock: Option<TableClock<T>>,
    },
}

impl<'dae> NativeTableCall<ExprId<'dae>> {
    pub fn bind(
        view: DaeView<'dae>,
        function: FunctionId<'dae>,
        arguments: ExpressionOperands<'dae>,
    ) -> Option<Self> {
        let definition = view.function(function)?;
        let operator = NativeTableOperator::direct(view, definition)?;
        if arguments.len() != definition.parameters().len() {
            return None;
        }
        let table_id = arguments.get(0)?;
        let clock = match view.expression(table_id)?.operation() {
            ExpressionOperation::Coordinate(CoordinateView::Parameter(handle)) => {
                view.variable(handle.into())?.table_clock()
            }
            _ => None,
        };
        Some(match operator {
            NativeTableOperator::Lookup | NativeTableOperator::Slope => Self::Interpolate {
                table_id,
                column: arguments.get(1)?,
                input: arguments.get(2)?,
                clock,
                derivative: match operator {
                    NativeTableOperator::Slope => Some(arguments.get(arguments.len() - 1)?),
                    _ => None,
                },
            },
            NativeTableOperator::BoundsMin | NativeTableOperator::BoundsMax => Self::Bounds {
                table_id,
                max: operator == NativeTableOperator::BoundsMax,
            },
            NativeTableOperator::NextEvent => Self::NextEvent {
                table_id,
                time: arguments.get(1)?,
                clock,
            },
        })
    }

    /// Traverse the exact operands in execution order for incidence or emission.
    pub fn try_map<T, E>(
        self,
        mut read: impl FnMut(ExprId<'dae>) -> Result<T, E>,
    ) -> Result<NativeTableCall<T>, E> {
        Ok(match self {
            Self::Interpolate {
                table_id,
                column,
                input,
                clock,
                derivative,
            } => NativeTableCall::Interpolate {
                table_id: read(table_id)?,
                column: read(column)?,
                input: read(input)?,
                clock: clock.map(|axis| axis.try_map(&mut read)).transpose()?,
                derivative: derivative.map(read).transpose()?,
            },
            Self::Bounds { table_id, max } => NativeTableCall::Bounds {
                table_id: read(table_id)?,
                max,
            },
            Self::NextEvent {
                table_id,
                time,
                clock,
            } => NativeTableCall::NextEvent {
                table_id: read(table_id)?,
                time: read(time)?,
                clock: clock.map(|axis| axis.try_map(read)).transpose()?,
            },
        })
    }
}

#[cfg(test)]
mod tests {
    use super::NativeTableOperator;

    #[test]
    fn recognized_consuming_entry_points_map_to_their_operator() {
        for (symbol, operator) in [
            (
                "ModelicaStandardTables_CombiTable1D_getValue",
                NativeTableOperator::Lookup,
            ),
            (
                "ModelicaStandardTables_CombiTimeTable_getValue",
                NativeTableOperator::Lookup,
            ),
            (
                "ModelicaStandardTables_CombiTable1D_getDerValue",
                NativeTableOperator::Slope,
            ),
            (
                "ModelicaStandardTables_CombiTable1D_minimumAbscissa",
                NativeTableOperator::BoundsMin,
            ),
            (
                "ModelicaStandardTables_CombiTimeTable_minimumTime",
                NativeTableOperator::BoundsMin,
            ),
            (
                "ModelicaStandardTables_CombiTable1D_maximumAbscissa",
                NativeTableOperator::BoundsMax,
            ),
            (
                "ModelicaStandardTables_CombiTimeTable_maximumTime",
                NativeTableOperator::BoundsMax,
            ),
            (
                "ModelicaStandardTables_CombiTimeTable_nextTimeEvent",
                NativeTableOperator::NextEvent,
            ),
        ] {
            assert_eq!(NativeTableOperator::from_symbol(symbol), Some(operator));
        }
    }

    #[test]
    fn constructor_destructor_and_foreign_symbols_are_not_operators() {
        // The constructor and destructor manage the handle rather than consume
        // it, a two-dimensional table has no runtime operator, and a foreign C
        // symbol is not a table at all.
        for symbol in [
            "ModelicaStandardTables_CombiTable1D_init3",
            "ModelicaStandardTables_CombiTimeTable_init3",
            "ModelicaStandardTables_CombiTable1D_close",
            "ModelicaStandardTables_CombiTable2D_getValue",
            "ModelicaStandardTables_CombiTable1D_custom_getValue",
            "ModelicaStandardTables_CombiTable1D_minimumTime",
            "my_make_handle",
        ] {
            assert_eq!(NativeTableOperator::from_symbol(symbol), None);
        }
    }
}
