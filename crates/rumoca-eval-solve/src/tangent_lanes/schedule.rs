//! The host's side of an issued torn tangent: the coefficient program once,
//! then the column program once per tear, which commits the coefficients itself
//! where the schedule has no program for them.

use rumoca_ir_solve::TornTangentSchedule;

use super::{TornTangentJacobian, TornTangentMut, causal_coefficient_is_finite};
use crate::EvalSolveError;

/// Which program of a [`TornTangentSchedule`] a call runs.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TornTangentProgram {
    Coefficients,
    Column,
}

/// Evaluate `schedule` over `slots` through `call`, which runs the named
/// program over them, with the per-row tangent's outcomes: `None` when a
/// coefficient committed before the program that commits them ended is not
/// finite (no later program runs then), otherwise the first call's fault,
/// otherwise the reduced Jacobian.
///
/// `slots` holds the point, and zero in every seed slot; every return leaves
/// the seed slots zero, so the next evaluation needs only its point.
pub fn eval_torn_tangent_schedule<E, F>(
    schedule: &TornTangentSchedule,
    slots: &mut [f64],
    call: &mut F,
) -> Result<Option<TornTangentJacobian>, E>
where
    E: From<EvalSolveError>,
    F: FnMut(TornTangentProgram, &mut [f64]) -> Result<(), E>,
{
    TornTangentJacobian::collect(schedule.tear_targets().len(), schedule.steps(), |output| {
        output.eval_schedule(schedule, slots, call)
    })
}

impl TornTangentMut<'_> {
    /// [`eval_torn_tangent_schedule`] with caller-owned column storage.
    /// Only `Ok(Some(()))` certifies that every requested column was written.
    pub fn eval_schedule<E, F>(
        self,
        schedule: &TornTangentSchedule,
        slots: &mut [f64],
        call: &mut F,
    ) -> Result<Option<()>, E>
    where
        E: From<EvalSolveError>,
        F: FnMut(TornTangentProgram, &mut [f64]) -> Result<(), E>,
    {
        let layout = schedule.slots();
        if slots.len() != layout.total {
            return Err(schedule_defect("slots differ from the issued layout"));
        }
        self.check_shape(schedule.tear_targets().len(), schedule.steps())?;
        let result = eval_programs(schedule, slots, self, call);
        // A completed evaluation resets its own seeds.
        if !matches!(result, Ok(Some(_))) {
            slots[layout.seed..layout.coefficient].fill(0.0);
        }
        result
    }
}

fn eval_programs<E, F>(
    schedule: &TornTangentSchedule,
    slots: &mut [f64],
    mut output: TornTangentMut<'_>,
    call: &mut F,
) -> Result<Option<()>, E>
where
    E: From<EvalSolveError>,
    F: FnMut(TornTangentProgram, &mut [f64]) -> Result<(), E>,
{
    let layout = schedule.slots();
    let steps = schedule.steps();
    slots[layout.progress] = 0.0;
    let apart = schedule.coefficients().is_some();
    if apart {
        let called = call(TornTangentProgram::Coefficients, slots);
        if !coefficients_are_finite(schedule, slots, called)? {
            return Ok(None);
        }
    }
    let tears = schedule.tear_targets().len();
    for (column, &tear) in schedule.tear_targets().iter().enumerate() {
        slots[layout.seed + tear] = 1.0;
        let called = call(TornTangentProgram::Column, slots);
        if apart {
            called?;
        } else if !coefficients_are_finite(schedule, slots, called)? {
            return Ok(None);
        }
        slots[layout.seed + tear] = 0.0;
        if let Some(recovered) = &mut output.recovered {
            recovered[column * steps..][..steps]
                .copy_from_slice(&slots[layout.recovered..layout.recovered + steps]);
        }
        output.residual[column * tears..][..tears]
            .copy_from_slice(&slots[layout.residual..layout.residual + tears]);
    }
    Ok(Some(()))
}

/// Whether the program that commits the coefficients, which returned `called`,
/// left them all finite. One that is not finite answers before the call's fault,
/// as it stops the per-row tangent before any later program.
fn coefficients_are_finite<E: From<EvalSolveError>>(
    schedule: &TornTangentSchedule,
    slots: &[f64],
    called: Result<(), E>,
) -> Result<bool, E> {
    let layout = schedule.slots();
    let committed = schedule
        .committed_steps(slots[layout.progress])
        .ok_or_else(|| schedule_defect("progress is not a committed group count"))?;
    if slots[layout.coefficient..layout.coefficient + committed]
        .iter()
        .any(|coefficient| !causal_coefficient_is_finite(*coefficient))
    {
        return Ok(false);
    }
    called?;
    if committed != schedule.steps() {
        return Err(schedule_defect(
            "returned before committing every coefficient",
        ));
    }
    Ok(true)
}

fn schedule_defect<E: From<EvalSolveError>>(what: &str) -> E {
    E::from(EvalSolveError::InvalidRow {
        message: format!("torn tangent schedule {what}"),
        span: None,
    })
}
