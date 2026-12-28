//! A factor can skip conditioning only for rows proved unchanged since
//! that particular factor's last update.

use super::{BlockJacobian, ImplicitProjectionModel, OriginPoint, solve};
use crate::runtime::projection::scaling::BlockMeasures;
use std::sync::atomic::{AtomicU64, Ordering};

#[derive(Clone)]
pub(crate) struct Revision {
    current: u64,
    previous: Option<u64>,
    rows: Vec<usize>,
}

fn next_revision() -> u64 {
    static REVISIONS: AtomicU64 = AtomicU64::new(0);
    REVISIONS.fetch_add(1, Ordering::Relaxed) + 1
}

impl Revision {
    pub(in crate::runtime::projection) fn new() -> Self {
        Self {
            current: next_revision(),
            previous: None,
            rows: Vec::new(),
        }
    }

    pub(in crate::runtime::projection) fn current(&self) -> u64 {
        self.current
    }

    pub(in crate::runtime::projection) fn changes_since(
        &self,
        last: Option<u64>,
    ) -> Option<&[usize]> {
        (self.previous? == last?).then_some(&self.rows)
    }

    /// Both refresh paths retain the same variable scales. When every
    /// row's scale comes from its Jacobian, all changed inputs to the
    /// conditioning are confined to the rows remeasured here. An outside
    /// fallback coordinate or a skipped revision requires the full pass.
    pub(super) fn remeasure<M: ImplicitProjectionModel>(
        &mut self,
        measures: &mut BlockMeasures,
        targets: &[Option<usize>],
        model: &M,
        point: OriginPoint<'_>,
        jacobian: &BlockJacobian,
        rows: impl Iterator<Item = usize>,
    ) {
        self.previous = None;
        self.rows.clear();
        let changed = measures.remeasure(
            model,
            point.candidate,
            targets,
            jacobian,
            point
                .structure
                .map(solve::ColoredJacobianStructure::pattern),
            rows.inspect(|&row| self.rows.push(row)),
        );
        if changed {
            self.previous = measures
                .row_derived
                .iter()
                .all(|&d| d)
                .then_some(self.current);
            self.current = next_revision();
        }
    }
}
