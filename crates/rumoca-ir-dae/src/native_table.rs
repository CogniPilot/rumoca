//! Recognition of native `ModelicaStandardTables` interpolation entry points.
//!
//! The standard-library table blocks read their data through external C
//! functions (MLS §12.9) whose opaque ExternalObject handle the DAE folds to an
//! integer table id. Lowering passes recognize these consuming entry points by
//! their declared C symbol so the interpolation is projected and lowered onto
//! the solver's native table operators instead of foreign C code.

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

    /// MLS §12.9.7. The table constructor has already replaced the external
    /// object with an Integer handle. Check each operand's formal identity since
    /// swapping the two Integer arguments would silently select a different cell.
    pub fn is_direct_lookup<'dae>(
        view: crate::DaeView<'dae>,
        function: crate::FunctionView<'dae>,
    ) -> bool {
        use crate::ScalarType::{Integer, Real};
        let Some(external) = function.external() else {
            return false;
        };
        let result = function
            .result_types()
            .get(0)
            .and_then(|id| view.value_type(id));
        if external.language() != crate::ExternalLanguage::C
            || !external.purity().is_pure()
            || Self::from_table_1d_symbol(external.symbol().as_str()) != Some(Self::Lookup)
            || function.parameters().len() != 3
            || external.result().is_none()
            || function.result_types().len() != 1
            || !result.is_some_and(|ty| ty.is_scalar() && ty.scalar_type() == Real)
            || external.argument_count() != 3
        {
            return false;
        }
        external
        .arguments()
        .zip(function.parameters())
        .zip([Integer, Integer, Real])
        .all(|((argument, parameter), expected)| {
            let crate::ExternalArgumentView::Input(id) = argument else {
                return false;
            };
            let Some(node) = view.expression(id) else {
                return false;
            };
            node.value_type().is_scalar()
                && node.value_type().scalar_type() == expected
                && matches!(
                    node.operation(),
                    crate::ExpressionOperation::Coordinate(crate::CoordinateView::FunctionParameter(id))
                        if id == parameter.id()
                )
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
