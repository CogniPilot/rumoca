//! Out-of-sample diagnostics, separate from operational placement.
use super::{
    Curve, error, features, map_features, medians, resource_features, select, training_rows,
};

/// Facts for a single contiguous map implementation. Resident lanes must be
/// known for this kernel and thread count. None denotes a single CPU worker.
#[derive(Clone, Copy, Debug)]
pub struct MapPrior {
    pub depth: u32,
    pub l2_bytes: u64,
    pub precision: u32,
    pub resident_lanes: Option<u32>,
}

impl MapPrior {
    pub(super) fn features(
        self,
        count: f64,
        projection: &[f64; 403],
    ) -> Option<([f64; 32], [f64; 32], f64)> {
        if self.l2_bytes == 0
            || !(1..=128).contains(&self.depth)
            || !matches!(self.precision, 32 | 64)
            || self.resident_lanes == Some(0)
        {
            return None;
        }
        // encodeMapFeatures models two binary64 streams. Express L2 in
        // equivalent binary64 bytes for the same fraction of cache occupied.
        let capacity = self.l2_bytes as f64 * 64. / f64::from(self.precision);
        let (analytic, shape, base) = map_features::apply(
            count,
            f64::from(self.depth),
            capacity,
            f64::from(self.resident_lanes.unwrap_or(1)),
            f64::from(self.resident_lanes.is_some()),
        )
        .ok()?;
        // MapFeatures already supplied the analytic prior. The hidden layer
        // depends only on shape and projection, so use the default ChainGrid service.
        let (_, hidden, _) =
            resource_features::apply(&shape, 1., 1., 1., 1., projection, &[0.; 11]).ok()?;
        Some((analytic, hidden, base))
    }
}

/// Multiplicative errors above parity, in percent, on previously unseen sizes.
/// The linear interpolation guard is the same for all three methods.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Ablation {
    pub training_sizes: usize,
    pub held_out_sizes: usize,
    pub penalty: f64,
    /// Direct baseline prediction, without a bracket guard or learned weights.
    pub prior_percent: f64,
    pub linear_percent: f64,
    pub parametric_percent: f64,
    pub hybrid_percent: f64,
}

/// Isolate the effect of the neural residual. Choose regularization using
/// only the parametric fit on an inner split of the training set, refit it
/// once, then correct that same fit with the same regularization. Both
/// slices contain interleaved work counts and milliseconds.
pub fn ablate(training: &[f64], held_out: &[f64]) -> Option<Ablation> {
    ablate_with_prior(training, held_out, None)
}

/// Use either a hardware-informed map prior or the endpoint-based prior
/// shared by all workloads. Only training data inform the fitted weights.
pub fn ablate_with_prior(
    training: &[f64],
    held_out: &[f64],
    prior: Option<MapPrior>,
) -> Option<Ablation> {
    let valid = |values: &[f64]| {
        !values.is_empty()
            && values.len().is_multiple_of(2)
            && values.iter().all(|x| x.is_finite() && *x > 0.)
    };
    if !valid(training) || !valid(held_out) {
        return None;
    }
    let train = medians(training);
    let test = medians(held_out);
    if test.iter().any(|s| {
        train
            .binary_search_by(|r| r.count.total_cmp(&s.count))
            .is_ok()
    }) {
        return None;
    }
    let penalty = select(&train, true, prior).0?.penalty;
    let rows = training_rows(&train, prior)?;
    let mut curve = Curve::train(&rows, penalty, false, prior).ok()?;
    let percent = |curve: Option<&Curve>| {
        let score = 100. * error(&train, &test, curve).exp_m1();
        score.is_finite().then_some(score)
    };
    let prior_error = test.iter().try_fold(0., |sum, s| {
        let x = features(&train, s.count, prior)?;
        Some(sum + (x.base.ln() - s.ns.ln()).abs())
    })?;
    let prior_percent = 100. * (prior_error / test.len() as f64).exp_m1();
    if !prior_percent.is_finite() {
        return None;
    }
    let linear_percent = percent(None)?;
    let parametric_percent = percent(Some(&curve))?;
    curve.correct(&rows, penalty).ok()?;
    let hybrid_percent = percent(Some(&curve))?;
    Some(Ablation {
        training_sizes: train.len(),
        held_out_sizes: test.len(),
        penalty,
        prior_percent,
        linear_percent,
        parametric_percent,
        hybrid_percent,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cpu() -> MapPrior {
        MapPrior {
            depth: 4,
            l2_bytes: 524288,
            precision: 64,
            resident_lanes: None,
        }
    }

    #[test]
    fn raw_hardware_prior_does_not_consume_training_timings() {
        let train = [1., 2., 2., 4., 4., 6., 8., 11., 16., 18.];
        let test = [3., 0.000032, 9., 0.000056];
        let row = ablate_with_prior(&train, &test, Some(cpu())).unwrap();
        assert!(row.prior_percent < 1e-10);
        let other = [1., 10., 2., 100., 4., 20., 8., 1., 16., 1.];
        let second = ablate_with_prior(&other, &test, Some(cpu())).unwrap();
        assert_eq!(row.prior_percent, second.prior_percent);
        assert!(row.parametric_percent > 0.);
    }

    #[test]
    fn physical_maps_require_valid_residency_precision_and_geometry() {
        let train = [1., 2., 2., 4., 4., 6., 8., 11., 16., 18.];
        let test = [3., 0.004004, 9., 0.004009];
        let gpu = MapPrior {
            precision: 32,
            resident_lanes: Some(4),
            ..cpu()
        };
        let row = ablate_with_prior(&train, &test, Some(gpu)).unwrap();
        assert!(row.prior_percent < 1e-10);
        for bad in [
            MapPrior { l2_bytes: 0, ..gpu },
            MapPrior {
                precision: 0,
                ..gpu
            },
            MapPrior {
                resident_lanes: Some(0),
                ..gpu
            },
            MapPrior { depth: 129, ..gpu },
        ] {
            assert!(ablate_with_prior(&train, &test, Some(bad)).is_none());
        }
    }
}
