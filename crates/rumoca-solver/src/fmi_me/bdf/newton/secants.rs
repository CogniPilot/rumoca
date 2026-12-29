//! Caller-owned column storage for the Modelica inverse secant updates.

use super::{Iterate, Problem, controller};

#[derive(Default)]
pub(super) struct Secants {
    residuals: Vec<f64>,
    displacements: Vec<f64>,
    weights: Vec<f64>,
    direction: Vec<f64>,
    rank: usize,
    capacity: usize,
}

impl Secants {
    pub(super) fn new(width: usize) -> Self {
        let (_, _, _, _, depth) = controller::array_limits(width as i64).expect("BDF work limits");
        Self {
            capacity: depth as usize,
            ..Self::default()
        }
    }

    pub(super) fn clear(&mut self) {
        self.rank = 0;
    }

    pub(super) fn direction<'a>(&'a mut self, correction: &'a [f64]) -> &'a [f64] {
        if self.rank == 0 {
            return correction;
        }
        self.direction.resize(correction.len(), 0.0);
        controller::array_direction(
            (correction.len(), self.rank),
            &self.residuals,
            &self.displacements,
            &self.weights,
            correction,
            &mut self.direction,
        )
        .expect("one inverse secant pair per recorded column");
        &self.direction
    }

    pub(super) fn record(&mut self, problem: &Problem, from: &Iterate, to: &Iterate) -> bool {
        let n = from.correction.len();
        if self.rank >= self.capacity {
            self.clear();
            return false;
        }
        let columns = self.rank + 1;
        self.residuals.resize(n * columns, 0.0);
        self.displacements.resize(n * columns, 0.0);
        self.weights.resize(n, 0.0);
        let independent = controller::array_record_secant(
            (n, columns),
            &mut self.residuals,
            &mut self.displacements,
            &problem.table.prediction,
            &problem.settings.atol,
            problem.settings.rtol,
            &from.correction,
            &from.delta,
            &to.correction,
            &to.delta,
            &mut self.weights,
        ) == Some(true);
        self.rank = if independent { columns } else { 0 };
        independent
    }
}
