// SPEC_0021: Exception - generated kernels retain Modelica signatures and control flow.
#[allow(clippy::assign_op_pattern, clippy::double_parens, clippy::too_many_arguments)]
#[rustfmt::skip]
mod affine;
mod storage;
#[cfg(test)]
mod tests;

use rumoca_eval_solve::linalg::{DenseLu, DenseMatrix, normalize};
use rumoca_eval_solve::projection_policy::torn_promotion_capacity;
use rumoca_ir_solve as solve;
use storage::{Partition, Pattern, Recovery};

use super::{Revision, valid_variable_scale};

/// An unscaled factor bound to one immutable sensitivity matrix. Only
/// rebinding can change the matrix, never a right-hand side.
pub(in crate::runtime::projection) struct TornDirections {
    system: Box<TornSystem>,
    unit: Box<[f64]>,
}

impl TornDirections {
    pub(in crate::runtime::projection) fn bind(
        layout: &solve::AffineEliminationLayout,
        source: &super::super::BlockJacobian,
        previous: Option<Self>,
    ) -> Option<Self> {
        let n = layout.pattern().rows() as usize;
        if source.shape() != (n, n) {
            return None;
        }
        let mut bound = match previous {
            Some(held) if held.system.layout == *layout => held,
            _ => Self {
                system: Box::new(TornSystem::new(layout)?),
                unit: vec![1.0; n].into_boxed_slice(),
            },
        };
        // No revision shortcut between points. Recheck every raw guard
        // and coefficient, even for an identical layout.
        bound
            .system
            .update(source, (&bound.unit, &bound.unit), None);
        Some(bound)
    }

    pub(in crate::runtime::projection) fn solve_into(
        &mut self,
        rhs: &[f64],
        solution: &mut Vec<f64>,
    ) -> bool {
        rhs.len() == self.unit.len() && self.system.solve_into(Input::Scaled(rhs), solution)
    }
}

#[derive(Clone, Default)]
pub(super) struct TornNewtonCache {
    system: Option<TornSystem>,
    /// Whether `system` is the block's own torn system, issued at
    /// construction from its admitted layout (see [`Self::issued`]).
    issued: bool,
}

impl TornNewtonCache {
    /// The cache of a block whose admitted elimination layout is issued at
    /// construction: the torn system is built once here, and an issued solve
    /// neither compares nor rebuilds it.
    pub(super) fn issued(layout: &solve::AffineEliminationLayout) -> Self {
        let system = TornSystem::new(layout);
        Self {
            issued: system.is_some(),
            system,
        }
    }

    pub(super) fn is_issued(&self) -> bool {
        self.issued
    }

    /// The Newton step of the block's issued system for `residual`, under
    /// the row and variable scales of `scales`: [`Self::solve_scaled`] with
    /// scaling folded into elimination and recovery. The block's linearization
    /// is formed in the layout's pattern, so the shapes hold by construction.
    pub(super) fn solve_issued(
        &mut self,
        source: &super::super::BlockJacobian,
        residual: &[f64],
        (row_scales, variable_scales): (&[f64], &[f64]),
        revision: Option<&Revision>,
        delta: &mut Vec<f64>,
    ) -> Option<()> {
        let system = self.system.as_mut().filter(|_| self.issued)?;
        debug_assert!({
            let n = system.layout.pattern().rows() as usize;
            source.shape() == (n, n)
                && residual.len() == n
                && row_scales.len() == n
                && variable_scales.len() == n
        });
        system.update(source, (row_scales, variable_scales), revision);
        system
            .solve_into(Input::Residual(residual), delta)
            .then_some(())
    }

    pub(super) fn solve_scaled(
        &mut self,
        source: &super::super::BlockJacobian,
        rhs: &[f64],
        (row_scales, variable_scales): (&[f64], &[f64]),
        layout: &solve::AffineEliminationLayout,
        revision: Option<&Revision>,
    ) -> Option<Vec<f64>> {
        let n = layout.pattern().rows() as usize;
        if source.shape() != (n, n)
            || rhs.len() != n
            || row_scales.len() != n
            || variable_scales.len() != n
        {
            return None;
        }
        if self.system.as_ref().is_none_or(|s| s.layout != *layout) {
            self.system = TornSystem::new(layout);
            self.issued = false;
        }
        let system = self.system.as_mut()?;
        system.update(source, (row_scales, variable_scales), revision);
        system
            .solve_in_place(Input::Scaled(rhs))
            .then(|| system.work.clone())
    }

    #[cfg(test)]
    pub(super) fn reduced_size(&self) -> Option<usize> {
        let system = self.system.as_ref()?;
        matches!(system.factor, Factor::Ready(_)).then_some(system.partition.reduced_size())
    }
}

/// The torn affine elimination of one layout with in-place tear promotion.
///
/// The recovery relation expresses every block coordinate as a particular
/// solution plus a linear combination of the tears. Each row stores just its
/// structural support. Promoting a step appends a tear without extending
/// earlier rows. An earlier step never depends on a promoted coordinate except
/// through an exactly zero guard, so its recovery row holds zero in every
/// later column. Promotions are re-derived from the current coefficients on
/// every factorization; none carries over from another call.
#[derive(Clone)]
struct TornSystem {
    layout: solve::AffineEliminationLayout,
    /// Maximum number of tears, including promotions.
    capacity: usize,
    pattern: Pattern,
    /// A causal pivot is a function of its conditioned row alone. Changing
    /// a predecessor's response does not change this decision.
    pivots: Box<[Pivot]>,
    values: Box<[f64]>,
    /// The unscaled source entry each of `values` was conditioned from, and
    /// the row and variable scales it was conditioned with, so an update
    /// recomputes only the entries whose inputs changed: an entry is a pure
    /// function of its source value and its two scales.
    sources: Box<[f64]>,
    /// Effective scales shared by conditioning, the right-hand side and
    /// recovery. An invalid source scale always means a unit scale.
    row_scales: Box<[f64]>,
    variable_scales: Box<[f64]>,
    /// Per variable, whether its scale differs from the one held.
    rescaled: Box<[bool]>,
    /// Rows to revisit in causal order. Conditioning marks a row when its
    /// coefficients change. A changed recovery marks its consumers in turn.
    revisit: Box<[bool]>,
    consumers: Vec<Vec<usize>>,
    /// The compact layout of the block pattern, whose slots are this system's
    /// entries in order: both list each row's pattern columns ascending.
    compact: rumoca_ir_solve::CompactPatternLayout,
    /// The last source layout found equal to `compact`, so a source stored in
    /// it is read by slot without comparing layouts again.
    matched: Option<std::sync::Arc<rumoca_ir_solve::CompactPatternLayout>>,
    /// Whether `values` holds a conditioning of held inputs at all; until the
    /// first update every entry is recomputed.
    conditioned: bool,
    /// The revision of the inputs `values` and the factor were last formed
    /// from: an update under the same revision holds bitwise those inputs.
    revision: Option<u64>,
    recovery: Recovery,
    partition: Partition,
    /// Causal positions promoted by a nonzero raw guard.
    guarded: Box<[bool]>,
    next_guarded: Box<[bool]>,
    /// Causal positions skipped by elimination because they are tears.
    promoted: Box<[bool]>,
    /// Whether `recovery`, `promoted` and `partition` are
    /// those of a complete elimination, under the guards `eliminated_guards`.
    /// They depend only on which positions are promoted, so an elimination
    /// that promotes the same positions keeps them.
    eliminated: bool,
    eliminated_guards: Box<[bool]>,
    factor: Factor,
    work: Vec<f64>,
    reduced_rhs: Vec<f64>,
}

#[derive(Clone, Default)]
enum Factor {
    #[default]
    Unfactored,
    Ready(ReducedFactor),
    Rejected,
}

/// The input determines both the sign and units of the right-hand side
/// and whether recovery must return a correction in physical coordinates.
enum Input<'a> {
    Residual(&'a [f64]),
    Scaled(&'a [f64]),
}

/// The factorization of the reduced tear system. One tear, the common torn
/// block, keeps its pivot: the LU of a 1x1 matrix is the matrix itself, and
/// its solve divides by that entry, so the division is bit for bit the LU
/// solve.
#[derive(Clone)]
enum ReducedFactor {
    Pivot(f64),
    Lu(DenseLu),
}

impl ReducedFactor {
    /// The factor of `reduced` when it is invertible.
    fn of(reduced: DenseMatrix) -> Option<Self> {
        if reduced.shape() == (1, 1) {
            let pivot = reduced[(0, 0)];
            return (pivot != 0.0).then_some(Self::Pivot(pivot));
        }
        let factor = reduced.lu();
        factor.is_invertible().then_some(Self::Lu(factor))
    }

    fn solve_mut(&self, rhs: &mut [f64]) -> bool {
        match self {
            Self::Pivot(pivot) => {
                rhs[0] = normalize(rhs[0], *pivot);
                true
            }
            Self::Lu(factor) => factor.solve_mut(rhs),
        }
    }
}

/// The elimination check of one causal step.
#[derive(Clone, Copy)]
enum Pivot {
    Usable(f64),
    /// At or below `sqrt(eps)` of its row's largest conditioned coefficient.
    Weak,
    NonFinite,
}

impl TornSystem {
    fn new(layout: &solve::AffineEliminationLayout) -> Option<Self> {
        let n = layout.pattern().rows() as usize;
        let capacity = torn_promotion_capacity(layout.tears().len())?;
        let steps = layout.causal().len();
        let pattern = Pattern::new(layout);
        Some(Self {
            layout: layout.clone(),
            capacity,
            values: vec![0.0; pattern.index.len()].into_boxed_slice(),
            sources: vec![0.0; pattern.index.len()].into_boxed_slice(),
            row_scales: vec![0.0; n].into_boxed_slice(),
            variable_scales: vec![0.0; n].into_boxed_slice(),
            rescaled: vec![true; n].into_boxed_slice(),
            revisit: vec![false; n].into_boxed_slice(),
            consumers: layout.pattern().column_rows(),
            compact: rumoca_ir_solve::CompactPatternLayout::of(layout.pattern()),
            matched: None,
            conditioned: false,
            revision: None,
            pivots: vec![Pivot::NonFinite; n].into_boxed_slice(),
            pattern,
            recovery: Recovery::new(n, capacity),
            partition: Partition::default(),
            guarded: vec![false; steps].into_boxed_slice(),
            next_guarded: vec![false; steps].into_boxed_slice(),
            promoted: vec![false; steps].into_boxed_slice(),
            eliminated: false,
            eliminated_guards: vec![false; steps].into_boxed_slice(),
            factor: Factor::Unfactored,
            work: vec![0.0; n],
            reduced_rhs: vec![0.0; layout.tears().len()],
        })
    }

    /// Promote each step whose column a nonzero guard reads. Guards are
    /// checked on unconditioned coefficients: conditioning may underflow a
    /// nonzero future dependency to zero. Returns whether the promoted set
    /// differs from the one the current factor was built with.
    fn preflight_guards(&mut self, source: &super::super::BlockJacobian) -> bool {
        self.next_guarded.fill(false);
        for (&(row, column), &(holder, solver)) in self
            .layout
            .zero_guards()
            .iter()
            .zip(self.layout.guard_steps())
        {
            if !self.next_guarded[holder] && source[(row, column)] != 0.0 {
                self.next_guarded[solver] = true;
            }
        }
        let changed = self.next_guarded != self.guarded;
        std::mem::swap(&mut self.guarded, &mut self.next_guarded);
        changed
    }

    fn update(
        &mut self,
        source: &super::super::BlockJacobian,
        (rows, columns): (&[f64], &[f64]),
        revision: Option<&Revision>,
    ) {
        let current = revision.map(Revision::current);
        if current.is_some() && current == self.revision {
            return;
        }
        let changes = revision.and_then(|v| v.changes_since(self.revision));
        self.revision = current;
        let mut changed = matches!(self.factor, Factor::Unfactored);
        changed |= self.preflight_guards(source);
        let compact = source
            .compact_storage()
            .filter(|(layout, _)| self.matches(layout))
            .map(|(_, values)| values);
        let read = SourceRow { source, compact };
        if let Some(indices) = changes {
            changed |= self.condition_subset(read, rows, indices.iter().copied());
        } else if self.conditioned
            && let Some(values) = compact
            && rows == self.row_scales.as_ref()
            && columns == self.variable_scales.as_ref()
        {
            // Without a revision, the raw guards above and this exact
            // comparison still cover every input to the factorization.
            let indices = self.pattern.changed_rows(&self.sources, values);
            changed |= self.condition_subset(read, rows, indices);
        } else {
            self.update_scales(columns);
            changed |= self.condition_rows(read, rows, 0..rows.len());
        }
        self.conditioned = true;
        #[cfg(debug_assertions)]
        self.assert_conditioning_inputs(read, rows, columns);
        if changed {
            // Revoke the previous factor before changing its recovery relation.
            self.factor = Factor::Rejected;
            if let Some(factor) = self.refactor() {
                self.factor = Factor::Ready(factor);
            }
        }
    }

    /// A predecessor revision or exact source comparison proved the
    /// variable scales and every unlisted row unchanged.
    fn condition_subset(
        &mut self,
        read: SourceRow<'_>,
        rows: &[f64],
        indices: impl ExactSizeIterator<Item = usize>,
    ) -> bool {
        debug_assert!(self.conditioned);
        if indices.len() == 0 {
            return false;
        }
        self.revisit.fill(false);
        self.rescaled.fill(false);
        self.condition_rows(read, rows, indices)
    }

    #[cfg(debug_assertions)]
    fn assert_conditioning_inputs(&self, read: SourceRow<'_>, rows: &[f64], columns: &[f64]) {
        for (column, scale) in columns.iter().enumerate() {
            assert_eq!(self.variable_scales[column], valid_variable_scale(*scale));
        }
        for (row, scale) in rows.iter().enumerate() {
            assert_eq!(self.row_scales[row], valid_variable_scale(*scale));
            for (index, &column) in self.layout.row_columns(row).iter().enumerate() {
                let slot = self.pattern.row(row).start + index;
                assert_eq!(
                    self.sources[slot].to_bits(),
                    read.value(row, column, slot).to_bits()
                );
            }
        }
    }

    fn update_scales(&mut self, columns: &[f64]) {
        let fresh = !self.conditioned;
        for ((&scale, held), rescaled) in columns
            .iter()
            .zip(self.variable_scales.iter_mut())
            .zip(self.rescaled.iter_mut())
        {
            let scale = valid_variable_scale(scale);
            *rescaled = fresh || scale != *held;
            *held = scale;
        }
    }

    fn condition_rows(
        &mut self,
        read: SourceRow<'_>,
        rows: &[f64],
        indices: impl Iterator<Item = usize>,
    ) -> bool {
        let mut changed = false;
        for row in indices {
            let row_scale = valid_variable_scale(rows[row]);
            let row_scaled = !self.conditioned || row_scale != self.row_scales[row];
            self.row_scales[row] = row_scale;
            self.revisit[row] = self.condition_row(read, row, row_scaled);
            if (!self.conditioned || self.revisit[row])
                && let Some(diagonal) = self.pattern.diagonal[row]
            {
                self.pivots[row] = self.pivot(row, diagonal);
            }
            changed |= self.revisit[row];
        }
        changed
    }

    /// Recondition the entries of `row` whose source value or scales changed;
    /// whether any conditioned value changed.
    fn condition_row(&mut self, read: SourceRow<'_>, row: usize, row_scaled: bool) -> bool {
        let mut changed = false;
        let entries = self.pattern.row(row);
        for (((value, held), &column), slot) in self.values[entries.clone()]
            .iter_mut()
            .zip(&mut self.sources[entries.clone()])
            .zip(self.layout.row_columns(row))
            .zip(entries)
        {
            let raw = read.value(row, column, slot);
            if row_scaled || self.rescaled[column] || raw.to_bits() != held.to_bits() {
                *held = raw;
                let next = affine::array_condition(
                    raw,
                    self.variable_scales[column],
                    self.row_scales[row],
                )
                .expect("scalar scaling");
                changed |= value.to_bits() != next.to_bits();
                *value = next;
            }
        }
        changed
    }

    fn pivot(&self, row: usize, diagonal: i64) -> Pivot {
        let values = &self.values[self.pattern.row(row)];
        match affine::array_pivot(values.len(), values, diagonal) {
            Some((value, true, true)) => Pivot::Usable(value),
            Some((_, true, false)) => Pivot::Weak,
            _ => Pivot::NonFinite,
        }
    }

    /// Make causal step `position` a tear: its coordinate gets the next
    /// recovery column as a unit row and its row joins the reduced system.
    /// `None` once the capacity is exhausted.
    fn promote(&mut self, position: usize) -> Option<()> {
        let column = self.partition.reduced_size();
        if column >= self.capacity {
            return None;
        }
        let (row, target) = self.layout.causal()[position];
        self.promoted[position] = true;
        self.recovery.unit(target, column);
        self.partition.promote(row, target);
        Some(())
    }

    fn initialize_tears(&mut self) -> Option<()> {
        self.promoted.fill(false);
        self.recovery.clear();
        self.partition.reset(&self.layout);
        for column in 0..self.layout.tears().len() {
            let target = self.layout.tears()[column];
            self.recovery.unit(target, column);
        }
        for position in 0..self.guarded.len() {
            if self.guarded[position] {
                self.promote(position)?;
            }
        }
        Some(())
    }

    fn refactor(&mut self) -> Option<ReducedFactor> {
        if !self.repeat_elimination() {
            self.eliminated = false;
            self.eliminate()?;
            self.eliminated = true;
            self.eliminated_guards.copy_from_slice(&self.guarded);
        }
        let k = self.partition.reduced_size();
        let mut reduced = DenseMatrix::zeros(k, k);
        let valid = affine::array_schur(
            (
                k,
                self.pattern.ranges.len(),
                self.pattern.index.len(),
                self.recovery.columns.len(),
            ),
            self.partition.tears.as_flattened(),
            self.pattern.ranges.as_flattened(),
            &self.pattern.index,
            &self.values,
            self.recovery.bounds.as_flattened(),
            &self.recovery.columns,
            &self.recovery.weights,
            reduced.as_mut_slice(),
        )?;
        if !valid {
            return None;
        }
        if self.reduced_rhs.len() != k {
            self.reduced_rhs = vec![0.0; k];
        }
        ReducedFactor::of(reduced)
    }

    /// The elimination from the issued tears: promote the guarded steps and
    /// every step whose pivot is weak, and recover the others in causal
    /// order. `None` on a non-finite row or past the promotion capacity.
    fn eliminate(&mut self) -> Option<()> {
        self.initialize_tears()?;
        for position in 0..self.layout.causal().len() {
            if self.promoted[position] {
                continue;
            }
            let (row, target) = self.layout.causal()[position];
            let pivot = match self.pivots[row] {
                Pivot::Usable(pivot) => pivot,
                Pivot::Weak => {
                    self.promote(position)?;
                    continue;
                }
                Pivot::NonFinite => return None,
            };
            self.recovery.union(target, self.layout.row_columns(row));
            self.accumulate((row, target), pivot)?;
            self.partition.retain(row, target);
        }
        Some(())
    }

    /// [`Self::eliminate`] over the supports the last complete elimination
    /// left, when it promotes the same positions: the same guards, a weak
    /// pivot at every other promoted step and a usable one at every step
    /// recovered. `false` at the first step that decides otherwise; the
    /// recovery rows written until then are formed again from scratch.
    fn repeat_elimination(&mut self) -> bool {
        self.eliminated
            && self.guarded == self.eliminated_guards
            && (0..self.layout.causal().len()).all(|position| self.repeat_step(position))
    }

    /// Step `position` of [`Self::repeat_elimination`]: whether its pivot
    /// decides as the kept elimination did, with its recovery row written
    /// when it is recovered.
    fn repeat_step(&mut self, position: usize) -> bool {
        let (row, target) = self.layout.causal()[position];
        // Under the same raw guards, an unchanged row has the same pivot
        // decision. Every recovery it reads is also unchanged unless an
        // earlier step marked it. Later causal reads have exact zero guards.
        if !self.revisit[row] {
            return true;
        }
        let pivot = self.pivots[row];
        if self.promoted[position] {
            return self.guarded[position] || matches!(pivot, Pivot::Weak);
        }
        let Pivot::Usable(pivot) = pivot else {
            return false;
        };
        let Some(changed) = self.accumulate((row, target), pivot) else {
            return false;
        };
        if changed {
            for &consumer in &self.consumers[target] {
                self.revisit[consumer] = true;
            }
        }
        true
    }

    fn accumulate(&mut self, (row, target): (usize, usize), pivot: f64) -> Option<bool> {
        let entries = self.pattern.row(row);
        self.recovery.update(
            &self.partition,
            target,
            pivot,
            &self.pattern.index[entries.clone()],
            &self.values[entries],
        )
    }

    /// Publish only a successful solve, keeping the caller's allocation
    /// stable across coefficient changes and tear promotions.
    fn solve_into(&mut self, input: Input<'_>, out: &mut Vec<f64>) -> bool {
        if !self.solve_in_place(input) {
            return false;
        }
        out.clone_from(&self.work);
        true
    }

    fn solve_in_place(&mut self, input: Input<'_>) -> bool {
        let Factor::Ready(factor) = &self.factor else {
            return false;
        };
        let (rhs, newton) = match input {
            Input::Residual(residual) => (residual, true),
            Input::Scaled(rhs) => (rhs, false),
        };
        if affine::array_reduce(
            self.partition.shape(self.values.len()),
            self.partition.causal.as_flattened(),
            self.partition.tears.as_flattened(),
            self.pattern.ranges.as_flattened(),
            &self.pattern.index,
            &self.values,
            rhs,
            newton,
            &self.row_scales,
            &mut self.work,
            &mut self.reduced_rhs,
        )
        .is_none()
            || !factor.solve_mut(&mut self.reduced_rhs)
        {
            return false;
        }
        affine::array_recover(
            self.partition.shape(self.recovery.columns.len()),
            self.partition.causal.as_flattened(),
            self.partition.tears.as_flattened(),
            self.recovery.bounds.as_flattened(),
            &self.recovery.columns,
            &self.recovery.weights,
            &self.reduced_rhs,
            &mut self.work,
            newton,
            &self.variable_scales,
        ) == Some(true)
    }
}

/// Where a torn update reads source entries: by slot from compact storage in
/// the system's own layout, else by coordinate.
#[derive(Clone, Copy)]
struct SourceRow<'a> {
    source: &'a super::super::BlockJacobian,
    compact: Option<&'a [f64]>,
}

impl SourceRow<'_> {
    fn value(self, row: usize, column: usize, slot: usize) -> f64 {
        match self.compact {
            Some(values) => values[slot],
            None => self.source[(row, column)],
        }
    }
}

impl TornSystem {
    /// Whether `layout` is this system's compact layout.
    fn matches(&mut self, layout: &std::sync::Arc<rumoca_ir_solve::CompactPatternLayout>) -> bool {
        if self
            .matched
            .as_ref()
            .is_some_and(|matched| std::sync::Arc::ptr_eq(matched, layout))
        {
            return true;
        }
        let equal = **layout == self.compact;
        if equal {
            self.matched = Some(std::sync::Arc::clone(layout));
        }
        equal
    }
}
