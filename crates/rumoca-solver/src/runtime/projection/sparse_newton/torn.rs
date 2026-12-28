use nalgebra::{DMatrix, DVector, Dyn, LU};
use rumoca_eval_solve::projection_policy::torn_promotion_capacity;
use rumoca_ir_solve as solve;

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
        rhs: &DVector<f64>,
        solution: &mut DVector<f64>,
    ) -> bool {
        if rhs.len() != self.unit.len() || !self.system.solve_in_place(rhs) {
            return false;
        }
        if solution.len() == rhs.len() {
            solution.copy_from(&self.system.work);
        } else {
            *solution = self.system.work.clone();
        }
        true
    }
}

#[derive(Clone, Default)]
pub(super) struct TornNewtonCache {
    system: Option<TornSystem>,
    /// Whether `system` is the block's own torn system, issued at
    /// construction from its admitted layout (see [`Self::issued`]).
    issued: bool,
    /// The scaled right-hand side of an issued solve.
    rhs: DVector<f64>,
}

impl TornNewtonCache {
    /// The cache of a block whose admitted elimination layout is issued at
    /// construction: the torn system is built once here, and an issued solve
    /// neither compares nor rebuilds it.
    pub(super) fn issued(layout: &solve::AffineEliminationLayout) -> Self {
        let system = TornSystem::new(layout);
        Self {
            issued: system.is_some(),
            rhs: DVector::zeros(layout.pattern().rows() as usize),
            system,
        }
    }

    pub(super) fn is_issued(&self) -> bool {
        self.issued
    }

    /// The Newton step of the block's issued system for `residual`, under
    /// the row and variable scales of `scales`: [`Self::solve_scaled`] with
    /// the scaled right-hand side formed in place. The block's linearization
    /// is formed in the layout's pattern, so the shapes hold by construction.
    pub(super) fn solve_issued(
        &mut self,
        source: &super::super::BlockJacobian,
        residual: &[f64],
        (row_scales, variable_scales): (&[f64], &[f64]),
        revision: Option<&Revision>,
        delta: &mut DVector<f64>,
    ) -> Option<()> {
        let Self {
            system,
            issued,
            rhs,
        } = self;
        let system = system.as_mut().filter(|_| *issued)?;
        debug_assert!({
            let n = system.layout.pattern().rows() as usize;
            source.shape() == (n, n)
                && residual.len() == n
                && row_scales.len() == n
                && variable_scales.len() == n
        });
        system.update(source, (row_scales, variable_scales), revision);
        for ((rhs, &value), &scale) in rhs
            .as_mut_slice()
            .iter_mut()
            .zip(residual)
            .zip(&system.row_scales)
        {
            *rhs = -value / scale;
        }
        if !system.solve_in_place(rhs) {
            return None;
        }
        if delta.len() != system.work.len() {
            *delta = DVector::zeros(system.work.len());
        }
        for ((out, &value), &scale) in delta
            .as_mut_slice()
            .iter_mut()
            .zip(system.work.as_slice())
            .zip(&system.variable_scales)
        {
            *out = value * scale;
        }
        Some(())
    }

    pub(super) fn solve_scaled(
        &mut self,
        source: &super::super::BlockJacobian,
        rhs: &DVector<f64>,
        (row_scales, variable_scales): (&[f64], &[f64]),
        layout: &solve::AffineEliminationLayout,
        revision: Option<&Revision>,
    ) -> Option<DVector<f64>> {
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
        system.solve(rhs)
    }

    #[cfg(test)]
    pub(super) fn reduced_size(&self) -> Option<usize> {
        let system = self.system.as_ref()?;
        matches!(system.factor, Factor::Ready(_)).then_some(system.tear_columns.len())
    }
}

#[derive(Clone, Copy)]
struct RecoveryTerm {
    column: usize,
    coefficient: f64,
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
    offsets: Box<[usize]>,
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
    /// For every block coordinate, the recovery columns its row can hold
    /// nonzero, ascending: a tear's own column, and for a causal target the
    /// union of its dependencies' columns. Every other entry of the row is an
    /// exact zero that is neither stored nor read.
    recovery: Vec<Vec<RecoveryTerm>>,
    /// Per recovery column, the recovery that last added it to a support
    /// union, numbered by `unions` (zero is never).
    union_marks: Box<[u64]>,
    /// Recoveries computed over this cache's lifetime, so a union mark is
    /// never mistaken for one left by an earlier factorization.
    unions: u64,
    /// Causal positions promoted by a nonzero raw guard.
    guarded: Box<[bool]>,
    next_guarded: Box<[bool]>,
    /// Causal positions skipped by elimination because they are tears.
    promoted: Box<[bool]>,
    /// Whether `recovery`, `promoted`, `residual_rows` and `tear_columns` are
    /// those of a complete elimination, under the guards `eliminated_guards`.
    /// They depend only on which positions are promoted, so an elimination
    /// that promotes the same positions keeps them.
    eliminated: bool,
    eliminated_guards: Box<[bool]>,
    /// Residual rows of the reduced system: issued, then promoted in order.
    residual_rows: Vec<usize>,
    /// Tear coordinates in reduced-column order, matching `residual_rows`.
    tear_columns: Vec<usize>,
    factor: Factor,
    /// One recovery accumulator per tear column.
    accumulator: Box<[f64]>,
    work: DVector<f64>,
    reduced_rhs: DVector<f64>,
}

#[derive(Clone, Default)]
enum Factor {
    #[default]
    Unfactored,
    Ready(ReducedFactor),
    Rejected,
}

/// The factorization of the reduced tear system. One tear, the common torn
/// block, keeps its pivot: the LU of a 1x1 matrix is the matrix itself, and
/// its solve divides by that entry, so the division is bit for bit the LU
/// solve.
#[derive(Clone)]
enum ReducedFactor {
    Pivot(f64),
    Lu(LU<f64, Dyn, Dyn>),
}

impl ReducedFactor {
    /// The factor of `reduced` when it is invertible.
    fn of(reduced: DMatrix<f64>) -> Option<Self> {
        if reduced.shape() == (1, 1) {
            let pivot = reduced[(0, 0)];
            return (pivot != 0.0).then_some(Self::Pivot(pivot));
        }
        let factor = reduced.lu();
        factor.is_invertible().then_some(Self::Lu(factor))
    }

    fn solve_mut(&self, rhs: &mut DVector<f64>) -> bool {
        match self {
            Self::Pivot(pivot) => {
                rhs[0] /= *pivot;
                true
            }
            Self::Lu(factor) => factor.solve_mut(rhs),
        }
    }
}

/// The elimination check of one causal step.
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
        let mut offsets = Vec::with_capacity(n + 1);
        offsets.push(0);
        for row in 0..n {
            offsets.push(offsets[row] + layout.row_columns(row).len());
        }
        Some(Self {
            layout: layout.clone(),
            capacity,
            values: vec![0.0; offsets[n]].into_boxed_slice(),
            sources: vec![0.0; offsets[n]].into_boxed_slice(),
            row_scales: vec![0.0; n].into_boxed_slice(),
            variable_scales: vec![0.0; n].into_boxed_slice(),
            rescaled: vec![true; n].into_boxed_slice(),
            revisit: vec![false; n].into_boxed_slice(),
            consumers: layout.pattern().column_rows(),
            compact: rumoca_ir_solve::CompactPatternLayout::of(layout.pattern()),
            matched: None,
            conditioned: false,
            revision: None,
            offsets: offsets.into_boxed_slice(),
            recovery: vec![Vec::new(); n],
            union_marks: vec![0; capacity].into_boxed_slice(),
            unions: 0,
            guarded: vec![false; steps].into_boxed_slice(),
            next_guarded: vec![false; steps].into_boxed_slice(),
            promoted: vec![false; steps].into_boxed_slice(),
            eliminated: false,
            eliminated_guards: vec![false; steps].into_boxed_slice(),
            residual_rows: Vec::with_capacity(capacity),
            tear_columns: Vec::with_capacity(capacity),
            factor: Factor::Unfactored,
            accumulator: vec![0.0; capacity].into_boxed_slice(),
            work: DVector::zeros(n),
            reduced_rhs: DVector::zeros(layout.tears().len()),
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
            debug_assert!(self.conditioned);
            self.revisit.fill(false);
            self.rescaled.fill(false);
            changed |= self.condition_rows(read, rows, indices.iter().copied());
            #[cfg(debug_assertions)]
            self.assert_conditioning_inputs(read, rows, columns);
        } else {
            self.update_scales(columns);
            changed |= self.condition_rows(read, rows, 0..rows.len());
        }
        self.conditioned = true;
        if changed {
            // Revoke the previous factor before changing its recovery relation.
            self.factor = Factor::Rejected;
            if let Some(factor) = self.refactor() {
                self.factor = Factor::Ready(factor);
            }
        }
    }

    #[cfg(debug_assertions)]
    fn assert_conditioning_inputs(&self, read: SourceRow<'_>, rows: &[f64], columns: &[f64]) {
        for (column, scale) in columns.iter().enumerate() {
            assert_eq!(self.variable_scales[column], valid_variable_scale(*scale));
        }
        for (row, scale) in rows.iter().enumerate() {
            assert_eq!(self.row_scales[row], valid_variable_scale(*scale));
            for (index, &column) in self.layout.row_columns(row).iter().enumerate() {
                let slot = self.offsets[row] + index;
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
            changed |= self.revisit[row];
        }
        changed
    }

    /// Recondition the entries of `row` whose source value or scales changed;
    /// whether any conditioned value changed.
    fn condition_row(&mut self, read: SourceRow<'_>, row: usize, row_scaled: bool) -> bool {
        let mut changed = false;
        let entries = self.offsets[row]..self.offsets[row + 1];
        for (((value, held), &column), slot) in self.values[entries.clone()]
            .iter_mut()
            .zip(&mut self.sources[entries.clone()])
            .zip(self.layout.row_columns(row))
            .zip(entries)
        {
            let raw = read.value(row, column, slot);
            if row_scaled || self.rescaled[column] || raw.to_bits() != held.to_bits() {
                *held = raw;
                let next = raw * self.variable_scales[column] / self.row_scales[row];
                changed |= value.to_bits() != next.to_bits();
                *value = next;
            }
        }
        changed
    }

    fn row_values(&self, row: usize) -> &[f64] {
        &self.values[self.offsets[row]..self.offsets[row + 1]]
    }

    fn pivot(&self, row: usize, target: usize) -> Pivot {
        let mut magnitude = 0.0_f64;
        let mut pivot = 0.0;
        for (&column, &value) in self
            .layout
            .row_columns(row)
            .iter()
            .zip(self.row_values(row))
        {
            if !value.is_finite() {
                return Pivot::NonFinite;
            }
            magnitude = magnitude.max(value.abs());
            if column == target {
                pivot = value;
            }
        }
        if pivot.abs() > f64::EPSILON.sqrt() * magnitude {
            Pivot::Usable(pivot)
        } else {
            Pivot::Weak
        }
    }

    /// Make causal step `position` a tear: its coordinate gets the next
    /// recovery column as a unit row and its row joins the reduced system.
    /// `None` once the capacity is exhausted.
    fn promote(&mut self, position: usize) -> Option<()> {
        let column = self.tear_columns.len();
        if column >= self.capacity {
            return None;
        }
        let (row, target) = self.layout.causal()[position];
        self.promoted[position] = true;
        self.set_unit(target, column);
        self.tear_columns.push(target);
        self.residual_rows.push(row);
        Some(())
    }

    fn initialize_tears(&mut self) -> Option<()> {
        self.promoted.fill(false);
        for row in &mut self.recovery {
            row.clear();
        }
        self.residual_rows.clear();
        self.residual_rows
            .extend_from_slice(self.layout.residuals());
        self.tear_columns.clear();
        self.tear_columns.extend_from_slice(self.layout.tears());
        for column in 0..self.layout.tears().len() {
            let target = self.layout.tears()[column];
            self.set_unit(target, column);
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
        let k = self.tear_columns.len();
        let mut reduced = DMatrix::from_element(k, k, -0.0);
        for (row, &source) in self.residual_rows.iter().enumerate() {
            for (&dependency, &value) in self
                .layout
                .row_columns(source)
                .iter()
                .zip(self.row_values(source))
            {
                self.add_recovered(&mut reduced, row, (dependency, value));
            }
        }
        if !reduced.as_slice().iter().all(|value| value.is_finite()) {
            return None;
        }
        if self.reduced_rhs.len() != k {
            self.reduced_rhs = DVector::zeros(k);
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
            let pivot = match self.pivot(row, target) {
                Pivot::Usable(pivot) => pivot,
                Pivot::Weak => {
                    self.promote(position)?;
                    continue;
                }
                Pivot::NonFinite => return None,
            };
            self.recover((row, target), pivot)?;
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
        let pivot = self.pivot(row, target);
        if self.promoted[position] {
            return self.guarded[position] || matches!(pivot, Pivot::Weak);
        }
        let Pivot::Usable(pivot) = pivot else {
            return false;
        };
        for term in &self.recovery[target] {
            self.accumulator[term.column] = 0.0;
        }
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

    /// The recovery row of causal target `target` from its row `row`: for
    /// every column its dependencies can hold, minus the row's other entries
    /// against their recovery rows, over the pivot. Each column accumulates
    /// the entries in pattern order; a dependency without the column holds an
    /// exact zero there, whose product leaves the (never negative-zero) sum
    /// unchanged, so skipping it is exact.
    fn recover(&mut self, (row, target): (usize, usize), pivot: f64) -> Option<()> {
        self.unions += 1;
        let mark = self.unions;
        let mut union = std::mem::take(&mut self.recovery[target]);
        union.clear();
        for index in 0..self.layout.row_columns(row).len() {
            let dependency = self.layout.row_columns(row)[index];
            if dependency != target {
                self.open_columns(dependency, mark, &mut union);
            }
        }
        union.sort_unstable_by_key(|term| term.column);
        self.recovery[target] = union;
        self.accumulate((row, target), pivot)?;
        Some(())
    }

    /// Write `target`'s recovery row over its support, whose accumulators
    /// hold zero. Only a complete finite recovery can be retained. The
    /// result says whether its bits changed on that support.
    fn accumulate(&mut self, (row, target): (usize, usize), pivot: f64) -> Option<bool> {
        let entries = self.offsets[row]..self.offsets[row + 1];
        for (&dependency, &value) in self
            .layout
            .row_columns(row)
            .iter()
            .zip(&self.values[entries])
        {
            if dependency == target {
                continue;
            }
            for term in &self.recovery[dependency] {
                self.accumulator[term.column] -= value * term.coefficient;
            }
        }
        let mut changed = false;
        for term in &mut self.recovery[target] {
            let value = self.accumulator[term.column] / pivot;
            if !value.is_finite() {
                return None;
            }
            changed |= term.coefficient.to_bits() != value.to_bits();
            term.coefficient = value;
        }
        Some(changed)
    }

    /// Add `dependency`'s recovery columns not yet in the union marked `mark`,
    /// starting their accumulators at zero.
    fn open_columns(&mut self, dependency: usize, mark: u64, union: &mut Vec<RecoveryTerm>) {
        for &RecoveryTerm { column, .. } in &self.recovery[dependency] {
            if self.union_marks[column] != mark {
                self.union_marks[column] = mark;
                union.push(RecoveryTerm {
                    column,
                    coefficient: 0.0,
                });
                self.accumulator[column] = 0.0;
            }
        }
    }

    /// Add `value` times `dependency`'s recovery row to row `row` of `reduced`.
    fn add_recovered(
        &self,
        reduced: &mut DMatrix<f64>,
        row: usize,
        (dependency, value): (usize, f64),
    ) {
        for term in &self.recovery[dependency] {
            reduced[(row, term.column)] += value * term.coefficient;
        }
    }

    /// Make `target`'s recovery row the unit row of `column`.
    fn set_unit(&mut self, target: usize, column: usize) {
        let row = &mut self.recovery[target];
        row.clear();
        row.push(RecoveryTerm {
            column,
            coefficient: 1.0,
        });
    }

    fn causal_rhs(&self, row: usize, target: usize, mut value: f64) -> f64 {
        let mut pivot = 0.0;
        for (&dependency, &coefficient) in self
            .layout
            .row_columns(row)
            .iter()
            .zip(self.row_values(row))
        {
            if dependency == target {
                pivot = coefficient;
            } else {
                value -= coefficient * self.work[dependency];
            }
        }
        value / pivot
    }

    fn solve(&mut self, rhs: &DVector<f64>) -> Option<DVector<f64>> {
        self.solve_in_place(rhs).then(|| self.work.clone())
    }

    /// [`Self::solve`] into `work`: whether every coordinate is finite.
    fn solve_in_place(&mut self, rhs: &DVector<f64>) -> bool {
        let Factor::Ready(factor) = &self.factor else {
            return false;
        };
        self.work.fill(0.0);
        for (position, &(row, target)) in self.layout.causal().iter().enumerate() {
            if !self.promoted[position] {
                self.work[target] = self.causal_rhs(row, target, rhs[row]);
            }
        }
        for (row, &source) in self.residual_rows.iter().enumerate() {
            let mut value = rhs[source];
            for (&dependency, &coefficient) in self
                .layout
                .row_columns(source)
                .iter()
                .zip(self.row_values(source))
            {
                value -= coefficient * self.work[dependency];
            }
            self.reduced_rhs[row] = value;
        }
        if !factor.solve_mut(&mut self.reduced_rhs) {
            return false;
        }
        for (position, &(_, target)) in self.layout.causal().iter().enumerate() {
            if self.promoted[position] {
                continue;
            }
            let term = |entry: &RecoveryTerm| entry.coefficient * self.reduced_rhs[entry.column];
            let correction: f64 = match self.recovery[target].as_slice() {
                [only] => term(only),
                terms => terms.iter().map(term).sum(),
            };
            self.work[target] += correction;
        }
        for (&target, &value) in self.tear_columns.iter().zip(self.reduced_rhs.iter()) {
            self.work[target] = value;
        }
        self.work.as_slice().iter().all(|value| value.is_finite())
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

#[cfg(test)]
mod tests {
    use super::ReducedFactor;
    use nalgebra::{DMatrix, DVector};

    /// The pivot of a one-tear system solves bit for bit as the LU it
    /// replaces, and refuses exactly the matrices the LU does.
    #[test]
    fn a_one_tear_pivot_solves_as_its_lu() {
        for (entry, rhs) in [
            (3.0, 1.0),
            (-0.1, 7.25),
            (1.0e-300, 2.5e-10),
            (6.02e23, -1.0e-30),
            (-7.0, -0.0),
        ] {
            let matrix = DMatrix::from_element(1, 1, entry);
            let Some(factor @ ReducedFactor::Pivot(_)) = ReducedFactor::of(matrix.clone()) else {
                panic!("a nonzero 1x1 entry is its own pivot");
            };
            let mut pivoted = DVector::from_element(1, rhs);
            let mut factored = pivoted.clone();
            assert!(factor.solve_mut(&mut pivoted));
            assert!(matrix.lu().solve_mut(&mut factored));
            assert_eq!(pivoted[0].to_bits(), factored[0].to_bits());
        }
        let singular = DMatrix::from_element(1, 1, 0.0);
        assert!(!singular.clone().lu().is_invertible());
        assert!(ReducedFactor::of(singular).is_none());
    }
}
