//! Availability of state and discrete starts during initialization.
//!
//! The prepared model supplies these coordinates, including legal FMI start
//! overrides. A start that depends on an initialization unknown remains an
//! equation; a seed cannot discharge that dependency. A start that reads a
//! settable parameter (MLS §4.5: a parameter that is neither a constant nor
//! evaluated at translation) is known before the solve but not at
//! translation: it is assigned from the parameter at initialization, so a set
//! of the parameter takes effect.

use super::initial_parameters::InitializationParameterOwnership;
use rumoca_ir_dae as dae;

/// Earliest phase at which a declaration start can be evaluated.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum StartKnowledge {
    /// Its value is fixed at translation: the prepared model seeds it.
    Translation,
    /// It reads a settable parameter: an initialization update assigns it.
    Parameters,
    /// It reads only parameters, including an initialization definition or
    /// projection unknown. A state start remains a simultaneous equation.
    InitializationParameters,
    /// The start is not proved to depend only on parameters and constants.
    Unknown,
}

pub(super) fn start_knowledge<'dae>(
    view: dae::DaeView<'dae>,
    ownership: &InitializationParameterOwnership<'dae>,
    start: Option<(dae::ExprId<'dae>, usize)>,
    cache: &mut rumoca_eval_dae::ScalarCoordinateProjectionCache<'dae>,
) -> StartKnowledge {
    let Some((expression, scalar)) = start else {
        return StartKnowledge::Translation;
    };
    let (mut parameters_only, mut initialized, mut settable) = (true, false, false);
    let result = rumoca_eval_dae::for_each_scalar_coordinate_cached(
        view,
        expression,
        scalar,
        None,
        cache,
        |coordinate, _| match coordinate {
            dae::CoordinateView::Parameter(parameter) => {
                initialized |= ownership
                    .projection_unknown_slots(parameter.index())
                    .is_some()
                    || ownership.substitution(parameter.index()).is_some();
                settable |=
                    view.variable(dae::VariableId::from(parameter))
                        .is_some_and(|variable| {
                            variable.role() == dae::VariableRole::Parameter
                                && !variable.is_evaluable()
                        });
            }
            _ => parameters_only = false,
        },
    );
    if result.is_err() || !parameters_only {
        StartKnowledge::Unknown
    } else if initialized {
        StartKnowledge::InitializationParameters
    } else if settable {
        StartKnowledge::Parameters
    } else {
        StartKnowledge::Translation
    }
}
