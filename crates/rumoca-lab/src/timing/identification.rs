//! A timing curve for one workload, device and implementation. Hold out
//! entire sizes so repeated measurements cannot train and validate a fit.
mod ablation;
#[cfg(any(not(target_arch = "wasm32"), feature = "scene", feature = "browser"))]
pub(super) mod map;
mod regression;

use std::sync::OnceLock;
#[cfg(all(target_arch = "wasm32", feature = "scene"))]
use wasm_bindgen::prelude::*;

include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/timing/generated/mod.rs"));

// Use the same checked recursive least-squares driver as the compute probes.
type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;
use regression::{Fit, Update};

pub use ablation::{Ablation, MapPrior, ablate, ablate_with_prior};

/// The scalar CPU calibration workload shared with the workstation benchmark.
pub(crate) fn probe(x: f64, scale: f64, offset: f64, depth: f64) -> Option<f64> {
    chain_probe::apply(x, scale, offset, depth)
        .ok()
        .map(|(y,)| y)
}

#[derive(Clone, Copy)]
struct Sample {
    count: f64,
    ns: f64,
}

fn medians(samples: &[f64]) -> Vec<Sample> {
    let mut rows: Vec<_> = samples
        .chunks_exact(2)
        .filter_map(|row| {
            let count = row[0];
            let ns = row[1] * 1e6;
            (count.is_finite() && count > 0. && ns.is_finite() && ns > 0.)
                .then_some(Sample { count, ns })
        })
        .collect();
    rows.sort_unstable_by(|a, b| {
        a.count
            .total_cmp(&b.count)
            .then_with(|| a.ns.total_cmp(&b.ns))
    });
    rows.chunk_by(|a, b| a.count == b.count)
        .map(|runs| {
            let low = runs[(runs.len() - 1) / 2];
            let high = runs[runs.len() / 2];
            Sample {
                count: low.count,
                ns: low.ns.midpoint(high.ns),
            }
        })
        .collect()
}

struct Features {
    analytic: [f64; 32],
    hidden: [f64; 32],
    base: f64,
}

fn features(samples: &[Sample], count: f64, prior: Option<MapPrior>) -> Option<Features> {
    static PROJECTION: OnceLock<Option<[f64; 403]>> = OnceLock::new();
    let projection = PROJECTION
        .get_or_init(|| initialize_fit::apply(1.).ok()?.0.try_into().ok())
        .as_ref()?;
    let (analytic, hidden, base) = if let Some(map) = prior {
        map.features(count, projection)?
    } else {
        let first = samples.first()?;
        let last = samples.last()?;
        workload_features::apply(
            count,
            first.count,
            last.count,
            first.ns,
            last.ns,
            projection,
        )
        .ok()?
    };
    (base > 0. && base.is_finite() && analytic.iter().chain(&hidden).all(|x| x.is_finite()))
        .then_some(Features {
            analytic,
            hidden,
            base,
        })
}

struct Curve {
    prior: Option<MapPrior>,
    parametric: Fit,
    correction: Option<Fit>,
}

impl Curve {
    fn train(
        rows: &[(Sample, Features)],
        penalty: f64,
        hybrid: bool,
        prior: Option<MapPrior>,
    ) -> Result<Self> {
        let mut fit = Update::new(penalty)?;
        for (sample, x) in rows {
            fit.observe(&x.analytic, sample.ns, x.base)?;
        }
        let mut curve = Self {
            prior,
            parametric: fit.estimate,
            correction: None,
        };
        if hybrid {
            curve.correct(rows, penalty)?;
        }
        Ok(curve)
    }

    fn correct(&mut self, rows: &[(Sample, Features)], penalty: f64) -> Result<()> {
        let mut residual = Update::new(penalty)?;
        for (sample, x) in rows {
            let ns = self.parametric.predict(&x.analytic, x.base)?;
            residual.observe(&x.hidden, sample.ns, ns)?;
        }
        self.correction = Some(residual.estimate);
        Ok(())
    }

    fn predict(&self, samples: &[Sample], count: f64) -> Option<f64> {
        let x = features(samples, count, self.prior)?;
        let ns = self.parametric.predict(&x.analytic, x.base).ok()?;
        match &self.correction {
            Some(fit) => fit.predict(&x.hidden, ns).ok(),
            None => Some(ns),
        }
    }
}

fn training_rows(samples: &[Sample], prior: Option<MapPrior>) -> Option<Vec<(Sample, Features)>> {
    samples
        .iter()
        .map(|&s| Some((s, features(samples, s.count, prior)?)))
        .collect()
}

// Only price bracketed sizes. A fitted curve cannot authorize a speed faster
// than both neighbors or inflate a request beyond both measured durations.
fn estimate_ns(samples: &[Sample], curve: Option<&Curve>, count: f64) -> Option<f64> {
    let i = match samples.binary_search_by(|s| s.count.total_cmp(&count)) {
        Ok(i) => return Some(samples[i].ns),
        Err(i) => i,
    };
    let lo = samples.get(i.checked_sub(1)?)?;
    let hi = samples.get(i)?;
    if let Some(ns) = curve.and_then(|c| c.predict(samples, count))
        && (lo.ns.min(hi.ns)..=lo.ns.max(hi.ns)).contains(&ns)
    {
        return Some(ns);
    }
    let t = (count - lo.count) / (hi.count - lo.count);
    Some((1. - t) * lo.ns + t * hi.ns)
}

fn error(train: &[Sample], validation: &[Sample], curve: Option<&Curve>) -> f64 {
    let mut total = 0.;
    for s in validation {
        let Some(ns) = estimate_ns(train, curve, s.count) else {
            return f64::INFINITY;
        };
        total += (ns.ln() - s.ns.ln()).abs();
    }
    total / validation.len() as f64
}

#[derive(Clone, Copy)]
struct Selection {
    penalty: f64,
    hybrid: bool,
}

fn select(
    samples: &[Sample],
    analytic_only: bool,
    prior: Option<MapPrior>,
) -> (Option<Selection>, Option<f64>) {
    if samples.len() < 5 {
        return (None, None);
    }
    // Both anchors belong to training. Choose a method on interior sizes
    // before refitting just the selected model with all measurements.
    let mut train = Vec::new();
    let mut validation = Vec::new();
    for (i, &s) in samples.iter().enumerate() {
        if i % 2 == 1 && i + 1 < samples.len() {
            validation.push(s)
        } else {
            train.push(s)
        }
    }
    let mut best = if analytic_only {
        f64::INFINITY
    } else {
        error(&train, &validation, None)
    };
    let mut choice = None;
    if let Some(rows) = training_rows(&train, prior) {
        for penalty in [0.001, 0.03, 1.] {
            let Ok(mut curve) = Curve::train(&rows, penalty, false, prior) else {
                continue;
            };
            for hybrid in [false, true] {
                if analytic_only && hybrid {
                    continue;
                }
                if hybrid && curve.correct(&rows, penalty).is_err() {
                    continue;
                }
                let score = error(&train, &validation, Some(&curve));
                if score < best {
                    best = score;
                    choice = Some(Selection { penalty, hybrid });
                }
            }
        }
    }
    let pct = 100. * best.exp_m1();
    (choice, pct.is_finite().then_some(pct))
}

/// Calibrate one route at a time. Work counts must represent the same units
/// and each duration must end at the same completion boundary.
#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen)]
pub struct HardwareFit {
    samples: Vec<Sample>,
    curve: Option<Curve>,
    error_percent: Option<f64>,
}

#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen)]
impl HardwareFit {
    /// Interleaved [count, milliseconds] pairs. Repeated sizes are independent
    /// trials. Invalid measurements and incomplete trailing pairs are ignored.
    #[cfg_attr(
        all(target_arch = "wasm32", feature = "scene"),
        wasm_bindgen(constructor)
    )]
    pub fn new(pairs: &[f64]) -> Self {
        let samples = medians(pairs);
        let (selected, mut error_percent) = select(&samples, false, None);
        let curve = selected.and_then(|s| {
            Curve::train(&training_rows(&samples, None)?, s.penalty, s.hybrid, None).ok()
        });
        if selected.is_some() && curve.is_none() {
            // The winner failed during refitting. Its score no longer applies.
            error_percent = None;
        }
        Self {
            samples,
            curve,
            error_percent,
        }
    }

    /// Returns milliseconds or no estimate outside the sampled interval.
    pub fn estimate(&self, count: f64) -> Option<f64> {
        estimate_ns(&self.samples, self.curve.as_ref(), count).map(|ns| ns / 1e6)
    }

    #[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen(getter))]
    pub fn method(&self) -> String {
        match &self.curve {
            Some(c) if c.correction.is_some() => "hybrid",
            Some(_) => "parametric",
            None if self.samples.len() > 1 => "linear",
            None => "measured",
        }
        .into()
    }

    /// Geometric mean multiplicative validation error above parity, in percent.
    #[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen(getter, js_name=errorPercent))]
    pub fn error_percent(&self) -> Option<f64> {
        self.error_percent
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ablation_keeps_the_same_fit_and_rejects_leaked_sizes() {
        let train = [1., 2., 2., 4., 4., 6., 8., 11., 16., 18., 16., 18.];
        let first = ablate(&train, &[3., 4., 3., 6., 9., 12.]).unwrap();
        let second = ablate(&train, &[3., 500., 9., 1.]).unwrap();
        assert_eq!((first.training_sizes, first.held_out_sizes), (5, 2));
        assert_eq!(first.penalty, second.penalty);
        assert!(second.hybrid_percent > first.hybrid_percent);
        for invalid in [&[16., 17.][..], &[99., 60.], &[1.5, f64::NAN], &[3.], &[]] {
            assert!(ablate(&train, invalid).is_none());
        }
    }

    #[test]
    fn calibrated_probe_uses_the_bounded_modelica_chain() {
        assert_eq!(probe(0.25, 1., 0.5, 4.), Some(2.25));
        assert_eq!(probe(0.25, 1., 0.5, 200.), Some(64.25));
    }

    #[test]
    fn unusable_rows_and_incomplete_trials_cannot_create_a_curve() {
        let fit = HardwareFit::new(&[0., 1., 1., 0., -3., 8., 1., f64::NAN, f64::INFINITY, 2., 7.]);
        assert!(fit.estimate(1.).is_none());
        assert!(fit.error_percent().is_none());
    }

    #[test]
    fn median_is_calibrated_per_size_before_splitting() {
        let fit = HardwareFit::new(&[3., 5., 1., 1., 1., 3., 3., 7., 3., 200., 1., 3.]);
        assert_eq!(fit.method(), "linear");
        assert_eq!(fit.error_percent(), None);
        assert_eq!(fit.estimate(1.), Some(3.));
        assert_eq!(fit.estimate(2.), Some(5.));
        assert_eq!(fit.estimate(3.), Some(7.));
        assert_eq!(fit.estimate(4.), None);
        assert_eq!(fit.estimate(0.), None);
        assert_eq!(fit.estimate(f64::NAN), None);
    }

    #[test]
    fn a_perfect_linear_curve_keeps_the_baseline() {
        let pairs = (1..=7)
            .flat_map(|i| [i as f64, i as f64 + 1.])
            .collect::<Vec<_>>();
        let fit = HardwareFit::new(&pairs);
        assert_eq!(fit.method(), "linear");
        assert_eq!(fit.error_percent(), Some(0.));
        assert_eq!(fit.estimate(2.5), Some(3.5));
    }

    #[test]
    fn a_neural_residual_can_improve_predictions_at_unseen_sizes() {
        let pairs = (1..=17)
            .flat_map(|i| [i as f64, 1. + (i as f64).sqrt()])
            .collect::<Vec<_>>();
        let fit = HardwareFit::new(&pairs);
        assert_eq!(fit.method(), "hybrid");
        assert!(fit.error_percent().unwrap() < 0.1);
        let actual = 1. + 7.5_f64.sqrt();
        let linear = estimate_ns(&fit.samples, None, 7.5).unwrap() / 1e6;
        assert!((fit.estimate(7.5).unwrap() - actual).abs() < (linear - actual).abs());
        assert_eq!(fit.estimate(18.), None);
    }
}
