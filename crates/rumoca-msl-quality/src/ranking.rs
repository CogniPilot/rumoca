//! The ranking band: when a change in a model's error is a change at all.
//!
//! A model's mean channel error is a measurement against a reference
//! simulated at a finite tolerance, of a run that is deterministic but not
//! invariant: a change that alters arithmetic in the last bit moves it. Where
//! the model does not amplify that bit the error moves by parts in 1e13;
//! where it does (a switch whose instant shifts, a tank that empties, a
//! six-body orbit) it moved by up to 22% on the models #823 touched. Neither
//! is a gain or a loss of accuracy, and the ratchet must not rank them.
//!
//! So a model's error is ranked against an *anchor*, the error it was last
//! ranked at, and only when it leaves the band around it:
//!
//! * **risen**, above both the anchor's band and the floor: this must be
//!   stated, as before;
//! * **improved**, below the anchor's band, for an anchor above the floor;
//! * **unranked** otherwise, and the anchor is carried unchanged.
//!
//! The anchor moves only on a ranked change. A tolerance against the last
//! baseline would let every change add just under the band and promote it; an
//! anchor lets the band hide a drift of its own width once, and no more.
//!
//! Both constants are engineering choices, not measurements, and a rise beyond
//! them is still handled by the accuracy statement. Of the 28 rises recorded on
//! #822 and #825 the largest above the floor is 0.67% (`AST_BatchPlant.Test.
//! OneTank`); the one the band does not cover is a branch-cut artifact that
//! the angle comparison removes.

/// The error under which a model is at the reference's own resolution and is
/// not ranked: 1% of the mean channel error a high-agreement model may have
/// (`HIGH_AGREEMENT_MEAN_CHANNEL_THRESHOLD` in `rumoca-sim`; the MSL gate tests
/// pin the relation, since this crate depends on no workspace crate).
///
/// Measured once: the OpenModelica reference of `PointGravityWithPointMasses`
/// is itself 9.4e-6 from the solution at a tight tolerance.
pub const RANKING_FLOOR: f64 = 1.0e-4;

/// The fraction of its anchor a model's error must move by to be ranked.
pub const RANKING_BAND: f64 = 0.02;

/// How a run's error ranks against the anchor.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Ranked {
    /// Inside the band, or at the reference's resolution: not a change.
    Unranked,
    /// Above the band and above the floor.
    Risen,
    /// Below the band of an anchor above the floor.
    Improved,
}

/// Rank a run's error `after` against `anchor`.
pub fn ranked(anchor: f64, after: f64) -> Ranked {
    if after > (anchor * (1.0 + RANKING_BAND)).max(RANKING_FLOOR) {
        Ranked::Risen
    } else if anchor > RANKING_FLOOR && after < anchor / (1.0 + RANKING_BAND) {
        Ranked::Improved
    } else {
        Ranked::Unranked
    }
}

/// Whether `after` rose out of the ranking band around `anchor`: the one
/// test of "worse" for a continuous measure of a model.
pub fn risen(anchor: f64, after: f64) -> bool {
    ranked(anchor, after) == Ranked::Risen
}

/// The anchor a run's state records, given the anchor it was ranked against
/// (`None` for a model not scored before): the run's own error where there
/// was no anchor or the change is ranked, the anchor otherwise.
pub fn carried_anchor(anchor: Option<f64>, after: Option<f64>) -> Option<f64> {
    let after = after?;
    Some(match anchor {
        Some(anchor) if ranked(anchor, after) == Ranked::Unranked => anchor,
        _ => after,
    })
}
