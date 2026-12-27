//! Scalar execution inputs and their exact identity for repeatable evaluations.

/// The coordinates shared by compiled rows and their reference interpreter.
#[derive(Clone, Copy)]
pub(super) struct RowEvalPoint<'a> {
    pub(super) y: &'a [f64],
    pub(super) p: &'a [f64],
    pub(super) t: f64,
}

/// A point belongs to one runtime and one evaluation context. Consumers
/// separately establish that the selected computations are repeatable.
#[derive(Default)]
pub(super) struct PointBits {
    time: Option<u64>,
    y: Vec<u64>,
    p: Vec<u64>,
}

impl PointBits {
    pub(super) fn matches(&self, point: RowEvalPoint<'_>) -> bool {
        self.time == Some(point.t.to_bits())
            && self
                .y
                .iter()
                .copied()
                .eq(point.y.iter().map(|v| v.to_bits()))
            && self
                .p
                .iter()
                .copied()
                .eq(point.p.iter().map(|v| v.to_bits()))
    }

    pub(super) fn record(&mut self, point: RowEvalPoint<'_>) {
        self.time = Some(point.t.to_bits());
        self.y.clear();
        self.y.extend(point.y.iter().map(|v| v.to_bits()));
        self.p.clear();
        self.p.extend(point.p.iter().map(|v| v.to_bits()));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_bit_and_both_extents_belong_to_the_point() {
        let point = RowEvalPoint {
            y: &[0.0],
            p: &[0.0],
            t: 0.0,
        };
        let mut key = PointBits::default();
        assert!(!key.matches(point));
        key.record(point);
        assert!(key.matches(point));
        for different in [
            RowEvalPoint {
                y: &[-0.0],
                ..point
            },
            RowEvalPoint {
                p: &[-0.0],
                ..point
            },
            RowEvalPoint { t: -0.0, ..point },
            RowEvalPoint { y: &[], ..point },
            RowEvalPoint {
                p: &[0.0, 0.0],
                ..point
            },
        ] {
            assert!(!key.matches(different));
        }
    }
}
