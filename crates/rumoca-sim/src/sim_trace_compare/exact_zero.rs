//! A channel one tool computes as exactly zero has no error.
//!
//! A quantity whose true value is zero comes out of a simulator either as an
//! exact `0.0` or as roundoff of the operands that cancel, and two tools do
//! not agree on which. In `QuasiStatic.Polyphase.Examples.UnsymmetricalLoad`
//! OpenModelica holds `resistor1_2.Q` at `0.0` where Rumoca holds `1.42e-14`,
//! and holds `inductor1_2.P` at `1.42e-14` where Rumoca holds `0.0`; each
//! value is one ulp of an operand. Scored against the absolute floor, that
//! roundoff is an error of `1.4e-8` which measures neither tool, and whose
//! last bit moves the model score the quality ratchet reads as deterministic.
//!
//! The evidence that the true value is zero is one tool's own output: a tool
//! emits `0.0` at every sample only for a quantity it computed as
//! structurally zero. That needs no unit, no magnitude and no list of
//! channels. What it does not say is how large the *other* tool's value may be
//! and still be roundoff, and a real value there must stay a disagreement
//! (OpenModelica at `0.0` against Rumoca at `0.5`). The bound is a fraction of
//! the scale the channel is normalized by, so the most this rule can remove
//! from a channel's score is that fraction.
//!
//! Measured on 98 MSL models (27,105 common channels): 180 channels are
//! exactly zero in one tool only. On 173 the other tool holds at most
//! `3.64e-12`; on the other 7 it holds pi (the angle of a zero phasor, a real
//! disagreement). Nothing lies between, twelve orders of magnitude. On the
//! absolute floor the bound is `1e-9`: 250 times the largest roundoff seen.
//!
//! A channel that is exactly zero in *neither* tool is not covered. The 459
//! such channels in the same sample run from `1e-18` to `1e-5` with no gap,
//! and "small" there needs a unit the trace does not carry (see
//! [`super::normalization`]).

use super::ChannelRule;

/// The largest value, as a fraction of the channel's normalization scale, that
/// counts as roundoff against the other tool's exact zero.
pub(super) const EXACT_ZERO_FRACTION: f64 = 1.0e-3;

/// Whether a continuous channel is an exact zero: one trace is `0.0` at every
/// compared sample, and the other never exceeds [`EXACT_ZERO_FRACTION`] of
/// `scale`. `paired` holds `(time, ours, reference)`.
///
/// A discrete channel has a level scale of one and no roundoff, and an angle
/// or power factor is compared as a function of its phasor, so neither is
/// considered. A single-instant comparison is not either: one sample at `0.0`
/// does not show a quantity that is structurally zero.
pub(super) fn holds(paired: &[(f64, f64, f64)], rule: ChannelRule<'_>, scale: f64) -> bool {
    if rule.use_step_hold || rule.phasor.is_some() {
        return false;
    }
    let bound = EXACT_ZERO_FRACTION * scale;
    let ours_is_zero = paired.iter().all(|&(_, ours, _)| ours == 0.0);
    let reference_is_zero = paired.iter().all(|&(_, _, reference)| reference == 0.0);
    (ours_is_zero || reference_is_zero)
        && paired
            .iter()
            .all(|&(_, ours, reference)| ours.abs() <= bound && reference.abs() <= bound)
}
