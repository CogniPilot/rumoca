//! Where a channel is read: the comparison grid and each trace's samples at
//! a grid time.
//!
//! Every channel of a [`TracePair`](super::TracePair) shares the two traces'
//! time vectors and the scored window, so the comparison grid and where each
//! grid time falls in each trace (its [`Bracket`]) depend on the times alone,
//! never on a channel's values. A [`GridCell`] builds them once per grid
//! mode, on first use, and every channel of the batch evaluates its own
//! values on them.
//!
//! Interpolation is split in two to make that sharing exact: [`bracket`]
//! locates a time in a time vector, and [`eval`] reads one channel's values
//! there by an [`Interp`] rule. Reading a single time ([`interp_channel`]) is
//! the same two steps, so a value read through a shared bracket is the value
//! a lone read gives: the same search result, the same operands, the same
//! arithmetic.

use std::cell::OnceCell;
use std::cmp::Ordering;

use super::{GRID_DEDUP_EPS, scoring_window};

/// Where a time falls in a time vector.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Bracket {
    /// Before the first sample or after the last, or the vector is empty.
    Outside,
    /// On a sample with exactly this time: the index the search found, which
    /// need not be the last of a run of equal times.
    At(usize),
    /// First observation at a repeated coordinate, for the interval ending
    /// there. The interval starting there uses the settled observation.
    LeftLimit(usize),
    /// Strictly between samples: the index of the first later sample.
    Before(usize),
}

/// Locate `t` in `times`.
pub(super) fn bracket(times: &[f64], t: f64) -> Bracket {
    let (Some(&first), Some(&last)) = (times.first(), times.last()) else {
        return Bracket::Outside;
    };
    if t < first || t > last {
        return Bracket::Outside;
    }
    match times.binary_search_by(|probe| probe.partial_cmp(&t).unwrap_or(Ordering::Less)) {
        Ok(index) => Bracket::At(index),
        Err(right) => Bracket::Before(right),
    }
}

impl Bracket {
    fn incoming(self, times: &[f64], t: f64) -> Self {
        let Self::At(mut first) = self else {
            return self;
        };
        while first > 0 && times[first - 1] == t {
            first -= 1;
        }
        if times.get(first + 1) == Some(&t) {
            Self::LeftLimit(first)
        } else {
            self
        }
    }
}

/// How a channel's samples are read between and on sample times.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Interp {
    /// Along the line between the neighbouring samples.
    Linear,
    /// Along the shortest arc between the neighbouring samples: an angle.
    Arc,
    /// The sample at or before the time, held: a right-continuous discrete
    /// channel. Samples within [`GRID_DEDUP_EPS`] of a time count as at it.
    StepHold,
}

impl Interp {
    /// The rule of a channel read as discrete (`use_step_hold`) or continuous.
    pub(super) fn of(use_step_hold: bool) -> Self {
        if use_step_hold {
            Self::StepHold
        } else {
            Self::Linear
        }
    }
}

/// One channel's value at `t`, given where `t` falls in `times` (`at`, from
/// [`bracket`]`(times, t)`).
pub(super) fn eval(
    times: &[f64],
    values: &[Option<f64>],
    t: f64,
    at: Bracket,
    interp: Interp,
) -> Option<f64> {
    match interp {
        Interp::Linear => eval_linear_by(times, values, t, at, |v0, v1| v1 - v0),
        Interp::Arc => eval_linear_by(times, values, t, at, |v0, v1| {
            super::phasor::shortest_arc(v1 - v0)
        }),
        Interp::StepHold => eval_step_hold(times, values, t, at),
    }
}

/// One channel's value at `t` read alone: [`eval`] at [`bracket`]`(times, t)`.
pub(super) fn interp_channel(
    times: &[f64],
    values: &[Option<f64>],
    t: f64,
    use_step_hold: bool,
) -> Option<f64> {
    eval(
        times,
        values,
        t,
        bracket(times, t),
        Interp::of(use_step_hold),
    )
}

/// Linear interpolation whose increment from `v0` toward `v1` is
/// `increment(v0, v1)`: the plain difference for a value on the line, the
/// shortest signed arc for an angle. On a run of equal sample times the last
/// sample is the value.
fn eval_linear_by(
    times: &[f64],
    values: &[Option<f64>],
    t: f64,
    at: Bracket,
    increment: impl Fn(f64, f64) -> f64,
) -> Option<f64> {
    if times.len() < 2 || times.len() != values.len() {
        return None;
    }
    match at {
        Bracket::Outside => None,
        Bracket::LeftLimit(first) => values.get(first).copied().flatten(),
        Bracket::At(mut index) => {
            while index + 1 < times.len() && times[index + 1] == t {
                index += 1;
            }
            values.get(index).copied().flatten()
        }
        Bracket::Before(right) => {
            if right == 0 {
                return None;
            }
            let left = right - 1;
            if right >= times.len() {
                return values.last().copied().flatten();
            }
            let (t0, t1) = (times[left], times[right]);
            let (Some(v0), Some(v1)) = (values[left], values[right]) else {
                return None;
            };
            if t1 <= t0 {
                return Some(v0);
            }
            let alpha = (t - t0) / (t1 - t0);
            Some(v0 + alpha * increment(v0, v1))
        }
    }
}

/// The held sample at `t`: the last sample within [`GRID_DEDUP_EPS`] of it
/// when `t` is on a sample time, else the sample before it.
fn eval_step_hold(times: &[f64], values: &[Option<f64>], t: f64, at: Bracket) -> Option<f64> {
    if times.is_empty() || times.len() != values.len() {
        return None;
    }
    match at {
        Bracket::Outside => None,
        Bracket::LeftLimit(first) => values.get(first).copied().flatten(),
        Bracket::At(mut index) => {
            while index + 1 < times.len() && (times[index + 1] - t).abs() <= GRID_DEDUP_EPS {
                index += 1;
            }
            values.get(index).copied().flatten()
        }
        Bracket::Before(right) => right
            .checked_sub(1)
            .and_then(|left| values.get(left).copied().flatten()),
    }
}

/// A time at which both traces are read, with where it falls in each.
#[derive(Debug, Clone, Copy)]
pub(super) struct Probe {
    pub t: f64,
    pub rumoca: Bracket,
    pub omc: Bracket,
}

impl Probe {
    /// `t` located in both traces' times.
    pub(super) fn new(rumoca_times: &[f64], omc_times: &[f64], t: f64) -> Self {
        Self {
            t,
            rumoca: bracket(rumoca_times, t),
            omc: bracket(omc_times, t),
        }
    }

    /// A reference observation on the shared grid. A held channel may
    /// represent a numerically coincident group by its last coordinate.
    pub(super) fn observes_reference(self, omc_times: &[f64], use_step_hold: bool) -> bool {
        match self.omc {
            Bracket::At(_) | Bracket::LeftLimit(_) => true,
            Bracket::Before(next) => {
                use_step_hold && self.t - omc_times[next - 1] <= GRID_DEDUP_EPS
            }
            Bracket::Outside => false,
        }
    }

    /// The incoming endpoint of a continuous interval. If neither trace
    /// records both sides at this coordinate, its ordinary probe suffices.
    fn incoming(self, rumoca_times: &[f64], omc_times: &[f64]) -> Option<Self> {
        let rumoca = self.rumoca.incoming(rumoca_times, self.t);
        let omc = self.omc.incoming(omc_times, self.t);
        (rumoca != self.rumoca || omc != self.omc).then_some(Self {
            t: self.t,
            rumoca,
            omc,
        })
    }
}

/// The comparison grid of every channel of one grid mode, located in both
/// traces.
#[derive(Debug)]
pub(super) struct SharedGrid {
    probes: Vec<Probe>,
}

impl SharedGrid {
    fn new(times: Vec<f64>, rumoca_times: &[f64], omc_times: &[f64], use_step_hold: bool) -> Self {
        let mut probes = Vec::with_capacity(times.len());
        for t in times {
            let probe = Probe::new(rumoca_times, omc_times, t);
            // A trapezoid ends at the incoming value and the next
            // begins at the settled value. Their shared time gives
            // the event itself zero duration. A held channel only
            // uses the settled value at the start of its interval.
            if !use_step_hold && !probes.is_empty() {
                probes.extend(probe.incoming(rumoca_times, omc_times));
            }
            probes.push(probe);
        }
        Self { probes }
    }

    pub(super) fn probes(&self) -> &[Probe] {
        &self.probes
    }
}

/// The two traces' times and scored window, and the [`SharedGrid`] of each
/// grid mode, built on first use.
pub(super) struct GridCell<'a> {
    pub rumoca_times: &'a [f64],
    pub omc_times: &'a [f64],
    window: Option<(f64, f64)>,
    /// By grid mode: `[continuous, step-held]`.
    grids: [OnceCell<Option<SharedGrid>>; 2],
}

impl<'a> GridCell<'a> {
    pub(super) fn new(
        rumoca_times: &'a [f64],
        omc_times: &'a [f64],
        window: Option<(f64, f64)>,
    ) -> Self {
        Self {
            rumoca_times,
            omc_times,
            window,
            grids: [OnceCell::new(), OnceCell::new()],
        }
    }

    /// The grid of a step-held (`use_step_hold`) or continuous channel;
    /// `None` when the traces have no scored window.
    pub(super) fn grid(&self, use_step_hold: bool) -> Option<&SharedGrid> {
        self.grids[usize::from(use_step_hold)]
            .get_or_init(|| {
                let times = channel_comparison_grid(
                    self.window,
                    self.rumoca_times,
                    self.omc_times,
                    use_step_hold,
                )?;
                Some(SharedGrid::new(
                    times,
                    self.rumoca_times,
                    self.omc_times,
                    use_step_hold,
                ))
            })
            .as_ref()
    }
}

fn channel_comparison_grid(
    window: Option<(f64, f64)>,
    rumoca_times: &[f64],
    omc_times: &[f64],
    use_step_hold: bool,
) -> Option<Vec<f64>> {
    let (overlap_start, overlap_end) =
        window.or_else(|| scoring_window((rumoca_times, None), (omc_times, None)))?;

    let mut grid = Vec::with_capacity(rumoca_times.len() + omc_times.len() + 2);
    grid.push(overlap_start);
    grid.push(overlap_end);
    grid.extend(
        rumoca_times
            .iter()
            .copied()
            .filter(|&t| t >= overlap_start && t <= overlap_end),
    );
    grid.extend(
        omc_times
            .iter()
            .copied()
            .filter(|&t| t >= overlap_start && t <= overlap_end),
    );
    grid.sort_by(|a, b| a.partial_cmp(b).unwrap_or(Ordering::Equal));
    Some(dedup_grid_times(grid, use_step_hold))
}

fn dedup_grid_times(grid: Vec<f64>, merge_numerically_coincident: bool) -> Vec<f64> {
    let mut deduped_grid: Vec<f64> = Vec::with_capacity(grid.len());
    for time in grid {
        if deduped_grid.last().is_some_and(|last| {
            time == *last
                || (merge_numerically_coincident && (time - *last).abs() <= GRID_DEDUP_EPS)
        }) {
            // A certified step-held channel has no continuous path between
            // numerically coincident event coordinates, so its later
            // representative is the settled right limit. A continuous
            // channel is different: `event.next_down()` is material left-limit
            // evidence and coalescing it with `event` would manufacture a
            // linear ramp from the preceding output-grid sample. Continuous
            // grids therefore merge exact duplicates only.
            if let Some(last) = deduped_grid.last_mut() {
                *last = time;
            }
            continue;
        }
        deduped_grid.push(time);
    }
    deduped_grid
}
