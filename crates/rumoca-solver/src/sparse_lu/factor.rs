//! Left-looking sparse LU with numerical row pivoting. Rows retain their
//! source indices throughout factorization and both triangular solves.

use std::ops::Range;

use rumoca_eval_solve::linalg::{eliminate, normalize, prefer_pivot};

use super::kernels;
use super::symbolic::{self, Column};

// Four coefficients per row share one sparse traversal. The final
// panel is zero-padded and admits pivots only for its real columns.
const PANEL_WIDTH: usize = 4;
type PanelRow = [f64; PANEL_WIDTH];

const UNPIVOTED: usize = usize::MAX;

#[derive(Clone, Debug)]
pub(super) struct SparseFactors {
    order: Box<[Column]>,
    factor: Numeric,
    work: Workspace,
}

impl SparseFactors {
    pub(super) fn new(n: usize, coordinates: &[(usize, usize)]) -> Self {
        Self {
            order: symbolic::columns(n, coordinates),
            factor: Numeric::default(),
            work: Workspace::new(n),
        }
    }

    pub(super) fn refactor(&mut self, coordinates: &[(usize, usize)], values: &[f64]) {
        self.factor.clear();
        self.work.reset();
        for panel in self.order.chunks(PANEL_WIDTH) {
            self.work.scatter(panel, coordinates, values, &self.factor);
            if !self.factor.push_panel(panel, &mut self.work) {
                return;
            }
        }
        self.factor
            .plan_swaps(&self.order, &mut self.work.positions);
    }

    pub(super) fn usable(&self) -> bool {
        self.factor.columns.len() == self.order.len()
    }

    pub(super) fn solve_in_place(&self, rhs: &mut [f64]) -> bool {
        if !self.usable() || rhs.len() != self.order.len() {
            return false;
        }
        self.factor.solve(rhs);
        true
    }

    #[cfg(test)]
    pub(super) fn workspace_address(&self) -> usize {
        self.work.values.as_ptr() as usize
    }

    #[cfg(test)]
    pub(super) fn stored_entries(&self) -> usize {
        self.factor.entries.len() + self.factor.columns.len()
    }
}

#[derive(Clone, Debug)]
struct Pivot {
    row: usize,
    diagonal: f64,
    upper: Range<usize>,
    lower: Range<usize>,
    /// Only this prefix of the lower column is needed for symbolic reach.
    reach_end: usize,
}

impl Pivot {
    /// A path through the new pivot can replace direct edges to the
    /// remaining rows only if that pivot's column retained every one of
    /// them. Exact cancellation can break this inclusion. The numeric
    /// update always uses the entire lower column, in either case.
    fn prune(&mut self, entries: &mut [Entry], pivot: usize, work: &Workspace, lane: usize) {
        if self.reach_end != self.lower.end {
            return;
        }
        let lower = &mut entries[self.lower.clone()];
        if !lower.iter().any(|entry| entry.row == pivot) {
            return;
        }
        let pending = |row: usize| work.positions[row] == UNPIVOTED;
        if lower
            .iter()
            .any(|e| pending(e.row) && work.values[e.row][lane] == 0.0)
        {
            return;
        }
        let mut kept = 0;
        for i in 0..lower.len() {
            if !pending(lower[i].row) {
                lower.swap(kept, i);
                kept += 1;
            }
        }
        self.reach_end = self.lower.start + kept;
    }
}

#[derive(Clone, Copy, Debug)]
struct Entry {
    row: usize,
    value: f64,
}

#[derive(Clone, Default, Debug)]
struct Numeric {
    columns: Vec<Pivot>,
    entries: Vec<Entry>,
    swaps: Vec<(usize, usize)>,
}

impl Numeric {
    fn clear(&mut self) {
        self.columns.clear();
        self.entries.clear();
        self.swaps.clear();
    }

    /// Solve a panel against the previous columns, then factor its
    /// columns left to right. A row touched by any lane belongs to
    /// the panel. Its other entries initially contain explicit zeroes.
    fn push_panel(&mut self, panel: &[Column], work: &mut Workspace) -> bool {
        for &row in &work.reached {
            let lower = self.columns[work.positions[row]].lower.clone();
            let factors = work.values[row];
            update_panel(&mut work.values, factors, &self.entries[lower]);
        }
        for (lane, column) in panel.iter().enumerate() {
            if !self.push_column(column.original, lane, work) {
                return false;
            }
        }
        true
    }

    fn push_column(&mut self, original: usize, lane: usize, work: &mut Workspace) -> bool {
        let start = self.entries.len();
        for &row in &work.reached {
            let value = work.values[row][lane];
            if !value.is_finite() {
                return false;
            }
            if value != 0.0 {
                self.entries.push(Entry { row, value });
            }
        }
        let middle = self.entries.len();
        let Some(pivot) = work.pivot(original, lane) else {
            return false;
        };
        let diagonal = work.values[pivot][lane];
        for &row in &work.candidates {
            if work.values[row][lane] != 0.0 {
                self.entries.push(Entry {
                    row,
                    value: normalize(work.values[row][lane], diagonal),
                });
            }
        }
        work.positions[pivot] = self.columns.len();
        for slot in start..middle {
            let prior = work.positions[self.entries[slot].row];
            self.columns[prior].prune(&mut self.entries, pivot, work, lane);
        }
        let mut factors = work.values[pivot];
        factors[..=lane].fill(0.0);
        update_panel(&mut work.values, factors, &self.entries[middle..]);
        work.reached.push(pivot);
        self.columns.push(Pivot {
            row: pivot,
            diagonal,
            upper: start..middle,
            lower: middle..self.entries.len(),
            reach_end: self.entries.len(),
        });
        true
    }

    /// Turn the bijection from solution columns to pivot rows into swaps.
    /// This leaves no permutation buffer or allocation in the solve path.
    fn plan_swaps(&mut self, order: &[Column], source: &mut [usize]) {
        for (column, pivot) in order.iter().zip(&self.columns) {
            source[column.original] = pivot.row;
        }
        for start in 0..source.len() {
            self.plan_cycle(source, start);
        }
    }

    fn plan_cycle(&mut self, source: &mut [usize], start: usize) {
        let mut current = start;
        loop {
            let next = std::mem::replace(&mut source[current], UNPIVOTED);
            if next == UNPIVOTED || next == start {
                break;
            }
            self.swaps.push((current, next));
            current = next;
        }
    }

    fn solve(&self, rhs: &mut [f64]) {
        for column in &self.columns {
            update(rhs, rhs[column.row], &self.entries[column.lower.clone()]);
        }
        for column in self.columns.iter().rev() {
            rhs[column.row] = normalize(rhs[column.row], column.diagonal);
            update(rhs, rhs[column.row], &self.entries[column.upper.clone()]);
        }
        for &(first, second) in &self.swaps {
            rhs.swap(first, second);
        }
    }
}

fn update_panel(values: &mut [PanelRow], factors: PanelRow, lower: &[Entry]) {
    if factors == [0.0; PANEL_WIDTH] {
        return;
    }
    for entry in lower {
        let [a, b, c, d] = values[entry.row];
        let [p, q, r, s] = factors;
        values[entry.row] = kernels::update_panel([a, b, c, d, p, q, r, s, entry.value]);
    }
}

fn update(column: &mut [f64], factor: f64, entries: &[Entry]) {
    for entry in entries {
        column[entry.row] = eliminate(column[entry.row], factor, entry.value);
    }
}

#[derive(Clone, Debug)]
struct Workspace {
    values: Vec<PanelRow>,
    /// Completed pivot index of each source row, or UNPIVOTED.
    positions: Vec<usize>,
    /// The column step in which this row was last reached.
    visited: Vec<usize>,
    candidates: Vec<usize>,
    /// Prior pivot rows in substitution order, including earlier panel lanes.
    reached: Vec<usize>,
    stack: Vec<(usize, Range<usize>)>,
}

impl Workspace {
    fn new(n: usize) -> Self {
        Self {
            values: vec![[0.0; PANEL_WIDTH]; n],
            positions: vec![UNPIVOTED; n],
            visited: vec![UNPIVOTED; n],
            candidates: Vec::new(),
            reached: Vec::new(),
            stack: Vec::new(),
        }
    }

    fn reset(&mut self) {
        self.positions.fill(UNPIVOTED);
        self.visited.fill(UNPIVOTED);
    }

    /// Reverse DFS postorder visits each prior pivot before its descendants.
    fn scatter(
        &mut self,
        panel: &[Column],
        coordinates: &[(usize, usize)],
        values: &[f64],
        factor: &Numeric,
    ) {
        self.candidates.clear();
        self.reached.clear();
        for (lane, col) in panel.iter().enumerate() {
            for slot in col.slots.clone() {
                let row = coordinates[slot].0;
                self.visit(row, factor);
                self.values[row][lane] = values[slot];
            }
        }
        self.reached.reverse();
    }

    fn visit(&mut self, row: usize, factor: &Numeric) {
        self.discover(row, factor);
        while let Some((active, children)) = self.stack.last_mut() {
            if let Some(entry) = children.next() {
                self.discover(factor.entries[entry].row, factor);
            } else {
                self.reached.push(*active);
                self.stack.pop();
            }
        }
    }

    fn discover(&mut self, row: usize, factor: &Numeric) {
        let step = factor.columns.len();
        if self.visited[row] == step {
            return;
        }
        self.visited[row] = step;
        self.values[row] = [0.0; PANEL_WIDTH];
        let position = self.positions[row];
        if position == UNPIVOTED {
            self.candidates.push(row);
        } else {
            let pivot = &factor.columns[position];
            self.stack.push((row, pivot.lower.start..pivot.reach_end));
        }
    }

    fn pivot(&mut self, original: usize, lane: usize) -> Option<usize> {
        let mut largest = 0.0;
        let mut pivot = None;
        for (index, &row) in self.candidates.iter().enumerate() {
            let value = self.values[row][lane];
            if !value.is_finite() {
                return None;
            }
            if prefer_pivot(value, largest, row == original) {
                largest = value;
                pivot = Some(index);
            }
        }
        pivot.map(|i| self.candidates.swap_remove(i))
    }
}
