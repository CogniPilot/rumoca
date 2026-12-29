//! How every FMI executor locates state events (SPEC_0044 ME-EVENT-004).
//!
//! The plan is constructed with the component, so the linked runtime, the
//! generated C, and every other executor read one set of location rules
//! instead of each deriving its own scan cadence, tolerance, refinement
//! method, refinement budget, or tie-break.

mod bracket;
// SPEC_0021: Exception - keep the arithmetic and operator grouping emitted from Modelica.
#[allow(clippy::double_parens,clippy::assign_op_pattern)]
#[rustfmt::skip]
mod kernels;
mod sliding;

pub use bracket::RootBracket;
pub use sliding::SlidingModes;

/// Which domain changes an accepted interval applies together when several
/// indicators change domain in it.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
pub enum RootTieBreak {
    /// The earliest crossing is located, and every domain change within one
    /// location tolerance after its located left limit applies with it, at the
    /// end of that window (never past the scan coordinate that bounds the
    /// bracket). When no changed indicator stands in its new domain at the
    /// window end (the earliest one left and returned inside the window), the
    /// located high end is the application coordinate.
    /// [`RootBracket::application_window`] is the arithmetic.
    ToleranceWindow,
}

/// How a bracket around a domain change is narrowed to the location tolerance.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
pub enum RootRefinementMethod {
    /// Illinois-weighted regula falsi (M. Dowell and P. Jarratt, "A modified
    /// regula falsi method for computing the root of an equation", BIT 11,
    /// 168-174, 1971), kept half a location tolerance inside the bracket and
    /// projected onto the minmax radius around the bracket midpoint of the ITP
    /// method (I. F. D. Oliveira and R. H. C. Takahashi, "An Enhancement of the
    /// Bisection Method Average Performance Preserving Minmax Optimality",
    /// ACM TOMS 47(1):5, 2020, doi:10.1145/3423597). [`RootBracket`] is the
    /// arithmetic.
    IllinoisMinmax,
}

/// The root-location rules of one FMI component.
#[derive(Clone, Copy, Debug, PartialEq, serde::Serialize)]
pub struct RootLocationPlan {
    /// Adjacent indicator samples are at most this fraction of the experiment
    /// width apart, independent of the output cadence (SPEC_0044 §6).
    scan_fraction: f64,
    /// The scan resolution of an experiment without a finite positive width.
    fallback_scan_resolution: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    maximum_scan_resolution: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    minimum_refinement_tolerance: Option<f64>,
    refinement_method: RootRefinementMethod,
    /// Evaluations the refinement may take beyond the bisection count of its
    /// bracket: the `n0` of the minmax projection.
    minmax_slack: u32,
    /// Refinement evaluations a bracket may take before location fails typed.
    /// It exceeds every bound the minmax projection proves for a bracket at
    /// most `2^(cap - slack)` location tolerances wide.
    refinement_iteration_cap: usize,
    /// Machine epsilons, scaled by the interval's time magnitude, that make
    /// up the roundoff of one accepted interval.
    roundoff_epsilons: f64,
    tie_break: RootTieBreak,
    /// Consecutive close state events of one indicator that make it slide
    /// ([`SlidingModes`]).
    sliding_streak: u32,
    /// The widest gap between two state events of one indicator, as a fraction
    /// of the scan resolution, that continues its streak.
    sliding_gap_fraction: f64,
}

impl RootLocationPlan {
    /// The plan every component is constructed with.
    pub const STANDARD: Self = Self {
        // A nearly linear state can admit a step spanning many changes of
        // a time-dependent indicator. Sample even on such an interval. A
        // sign excursion longer than this spacing must contain a probe.
        scan_fraction: 1.0 / 64.0,
        fallback_scan_resolution: 1.0e-3,
        maximum_scan_resolution: None,
        minimum_refinement_tolerance: None,
        refinement_method: RootRefinementMethod::IllinoisMinmax,
        minmax_slack: 4,
        refinement_iteration_cap: 128,
        roundoff_epsilons: 100.0,
        tie_break: RootTieBreak::ToleranceWindow,
        sliding_streak: 8,
        sliding_gap_fraction: 1.0e-5,
    };

    pub(super) fn with_accuracy(mut self, accuracy: super::CoSimulationAccuracy) -> Self {
        if let Some(scan) = accuracy.max_root_scan_seconds() {
            self.fallback_scan_resolution = scan;
            self.maximum_scan_resolution = Some(scan);
        }
        self.minimum_refinement_tolerance = accuracy.root_refinement_seconds();
        self
    }

    /// The adjacent-sample bound for an experiment of `experiment_width`.
    #[must_use]
    pub fn scan_resolution(&self, experiment_width: f64) -> f64 {
        kernels::array_resolution(
            experiment_width,
            self.scan_fraction,
            self.maximum_scan_resolution.unwrap_or(f64::INFINITY),
            self.fallback_scan_resolution,
        )
        .expect("scalar scan spacing")
    }

    /// The roundoff of an accepted interval starting at `current_time` and
    /// lasting `duration`.
    #[must_use]
    pub fn interval_roundoff(&self, current_time: f64, duration: f64) -> f64 {
        kernels::array_roundoff(current_time, duration, self.roundoff_epsilons)
            .expect("scalar roundoff")
    }

    /// The location tolerance: the host's roundoff at the start of a scan
    /// interval, never wider than the scan resolution itself.
    #[must_use]
    pub fn location_tolerance(&self, roundoff: f64, scan_resolution: f64) -> f64 {
        kernels::array_tolerance(roundoff, scan_resolution).expect("scalar location tolerance")
    }

    /// Whether a root located at `root_time`, in the accepted interval that
    /// starts at `interval_start` and lasts `duration`, coincides with the
    /// scheduled time event at `event_time`.
    ///
    /// A coincident root is not applied on its own: the time event's iteration
    /// handles it, so its relations see post-time-event values and the two
    /// changes form one event instant rather than two separated by roundoff.
    #[must_use]
    pub fn coincides_with_time_event(
        &self,
        root_time: f64,
        event_time: f64,
        interval_start: f64,
        duration: f64,
    ) -> bool {
        kernels::array_coincides(
            root_time,
            event_time,
            self.interval_roundoff(interval_start, duration),
        )
        .expect("scalar event coordinates")
    }

    /// Open the refinement of a domain change observed between `low` (no
    /// changed indicator has left its domain) and `high` (one has), to be
    /// narrowed to `tolerance` by the plan's method.
    #[must_use]
    pub fn open_bracket(&self, low: f64, high: f64, tolerance: f64) -> RootBracket {
        match self.refinement_method {
            RootRefinementMethod::IllinoisMinmax => {
                RootBracket::open(low, high, tolerance, self.minmax_slack)
            }
        }
    }

    #[must_use]
    pub const fn refinement_method(&self) -> RootRefinementMethod {
        self.refinement_method
    }

    #[must_use]
    pub const fn minmax_slack(&self) -> u32 {
        self.minmax_slack
    }

    #[must_use]
    pub const fn refinement_iteration_cap(&self) -> usize {
        self.refinement_iteration_cap
    }

    #[must_use]
    pub const fn tie_break(&self) -> RootTieBreak {
        self.tie_break
    }

    #[must_use]
    pub const fn sliding_streak(&self) -> u32 {
        self.sliding_streak
    }

    /// The widest gap between two state events of one indicator that
    /// continues its sliding streak, for a scan of `scan_resolution`.
    #[must_use]
    pub fn sliding_gap(&self, scan_resolution: f64) -> f64 {
        kernels::array_sliding_gap(self.sliding_gap_fraction, scan_resolution)
            .expect("scalar sliding gap")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The scan follows the experiment width, not the output cadence, and an
    /// experiment without a finite width takes the fallback resolution.
    #[test]
    fn the_standard_plan_scales_with_the_experiment() {
        let plan = RootLocationPlan::STANDARD;
        assert_eq!(plan.scan_resolution(8.0), 0.125);
        assert_eq!(plan.scan_resolution(-8.0), 0.125);
        assert_eq!(plan.scan_resolution(0.0), 1.0e-3);
        assert_eq!(plan.scan_resolution(f64::INFINITY), 1.0e-3);
        assert_eq!(plan.location_tolerance(1.0e-12, 0.5), 1.0e-12);
        assert_eq!(plan.location_tolerance(1.0, 0.5), 0.5);
        assert_eq!(plan.refinement_iteration_cap(), 128);
        assert_eq!(
            plan.refinement_method(),
            RootRefinementMethod::IllinoisMinmax
        );
        assert_eq!(plan.minmax_slack(), 4);
        assert_eq!(plan.tie_break(), RootTieBreak::ToleranceWindow);
        assert_eq!(plan.sliding_streak(), 8);
        assert_eq!(plan.sliding_gap(0.125), 1.25e-6);
    }

    #[test]
    fn an_explicit_scan_bounds_finite_and_open_ended_experiments() {
        let accuracy = serde_json::from_value(serde_json::json!({
            "max_root_scan_seconds": 0.02,
            "root_refinement_seconds": 0.00001,
        }))
        .unwrap();
        let plan = RootLocationPlan::STANDARD.with_accuracy(accuracy);
        assert_eq!(plan.scan_resolution(0.0), 0.02);
        assert_eq!(plan.scan_resolution(8.0), 0.02);
        assert_eq!(plan.scan_resolution(0.08), 0.00125);
        let view = serde_json::to_value(plan).unwrap();
        assert_eq!(view["maximum_scan_resolution"], 0.02);
        assert_eq!(view["minimum_refinement_tolerance"], 0.00001);
        assert!(!plan.coincides_with_time_event(1.0 - 1.0e-6, 1.0, 0.99, 0.01));
    }

    /// The cap covers the minmax bound of the widest bracket the standard
    /// plan issues: one scan resolution over a tolerance of the roundoff of
    /// that resolution alone, about `2^46`.
    #[test]
    fn the_cap_covers_the_minmax_bound_of_every_standard_bracket() {
        let plan = RootLocationPlan::STANDARD;
        let scan = plan.scan_resolution(1.0);
        let tolerance = plan.location_tolerance(plan.interval_roundoff(0.0, scan), scan);
        let bracket = plan.open_bracket(0.0, scan, tolerance);
        assert!(bracket.evaluation_bound() <= 50);
        assert!(bracket.evaluation_bound() < plan.refinement_iteration_cap());
    }

    /// A root within the interval's roundoff of a scheduled time event is the
    /// same instant; one clearly before it is its own event.
    #[test]
    fn a_root_within_roundoff_of_a_time_event_coincides_with_it() {
        let plan = RootLocationPlan::STANDARD;
        assert!(plan.coincides_with_time_event(1.0 - 3.0e-15, 1.0, 0.99, 0.01));
        assert!(plan.coincides_with_time_event(1.0, 1.0, 0.99, 0.01));
        assert!(!plan.coincides_with_time_event(1.0 - 1.0e-9, 1.0, 0.99, 0.01));
    }
}
