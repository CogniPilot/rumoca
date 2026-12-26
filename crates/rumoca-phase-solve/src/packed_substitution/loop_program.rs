//! Scalar operations and counted regions of a verified packed host program.

use std::collections::BTreeMap;

use rumoca_ir_solve::{SolveBinaryOperator, SolveCompareOperator, SolveRealFormat};
use serde::Serialize;

mod ancestry;
pub(super) use ancestry::{factor, factor_levels, factor_separated, factor_signed, substitute};
mod blocked;
pub(super) use blocked::solve_blocked;
mod column;
pub(super) use column::factor_and_solve;
mod diagonal_last;
pub(super) use diagonal_last::substitute_diagonal_last;
mod evaluate;
pub(super) use evaluate::evaluate;
mod expand;
pub(super) use expand::expand_within;
#[cfg(test)]
mod tests;

#[derive(Debug, Serialize)]
pub struct LoopProgram {
    pub(super) symbol_hint: &'static str,
    /// The Real format of every buffer, local and literal. A Binary32
    /// program spells its literals as exact `Literal32` bits.
    pub(super) real_format: SolveRealFormat,
    pub(super) direct_result: bool,
    pub(super) tables: Vec<IndexTable>,
    pub(super) buffers: Vec<Buffer>,
    pub(super) body: Vec<Step>,
    pub(super) status_output: Option<usize>,
    /// SOLVE-C153: the buffers placed in the target's per-instance tile
    /// storage, in declaration order.
    pub(super) tile: Vec<&'static str>,
}

#[derive(Debug, Serialize)]
pub(super) struct IndexTable {
    pub(super) name: &'static str,
    pub(super) values: Vec<usize>,
}

#[derive(Debug, Serialize)]
pub(super) struct Buffer {
    pub(super) name: &'static str,
    pub(super) length: usize,
    pub(super) input: Option<usize>,
    pub(super) output: Option<usize>,
}

#[derive(Clone, Debug, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub(super) enum Index {
    Literal(usize),
    Local(&'static str),
    Lookup(&'static str, Box<Index>),
    Add(Box<Index>, Box<Index>),
    Subtract(Box<Index>, Box<Index>),
    Multiply(Box<Index>, usize),
    Remainder(Box<Index>, usize),
}

type IndexBindings = BTreeMap<&'static str, usize>;

impl Index {
    fn resolve(&self, tables: &[IndexTable], bindings: &IndexBindings) -> Option<usize> {
        let resolve = |expr: &Self| expr.resolve(tables, bindings);
        Some(match self {
            Self::Literal(value) => *value,
            Self::Local(name) => *bindings.get(name)?,
            Self::Lookup(table, offset) => {
                let table = tables.iter().find(|entry| entry.name == *table)?;
                *table.values.get(resolve(offset)?)?
            }
            Self::Add(a, b) => resolve(a)?.checked_add(resolve(b)?)?,
            Self::Subtract(a, b) => resolve(a)?.checked_sub(resolve(b)?)?,
            Self::Multiply(a, b) => resolve(a)?.checked_mul(*b)?,
            Self::Remainder(a, b) => resolve(a)?.checked_rem(*b)?,
        })
    }

    pub(super) fn lookup(self, table: &'static str) -> Self {
        Self::Lookup(table, Box::new(self))
    }

    pub(super) fn plus(self, amount: usize) -> Self {
        self.add(Self::Literal(amount))
    }

    pub(super) fn add(self, other: Self) -> Self {
        Self::Add(Box::new(self), Box::new(other))
    }

    pub(super) fn minus(self, other: Self) -> Self {
        Self::Subtract(Box::new(self), Box::new(other))
    }

    pub(super) fn remainder(self, modulus: usize) -> Self {
        Self::Remainder(Box::new(self), modulus)
    }

    pub(super) fn read(self, buffer: &'static str) -> Real {
        Real::Read(buffer, self)
    }

    pub(super) fn store(self, buffer: &'static str, value: Real) -> Step {
        Step::Store {
            buffer,
            index: self,
            value,
        }
    }
}

#[derive(Clone, Debug, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub(super) enum Real {
    Literal(f64),
    /// The exact bits of a Binary32 literal.
    Literal32(u32),
    Local(&'static str),
    Read(&'static str, Index),
    Negate(Box<Real>),
    Fma32(Box<Real>, Box<Real>, Box<Real>),
    ReciprocalSqrt32(Box<Real>),
    Binary(SolveBinaryOperator, Box<Real>, Box<Real>),
}

impl LoopProgram {
    /// SOLVE-C153: place the program's in-place working buffers in the
    /// target's per-instance tile storage. A working buffer owns storage
    /// (it is not an input read in place), and the body both reads and stores
    /// it. Only one wider than `register_bytes` qualifies, since a narrower
    /// one can stay in registers. Qualifying buffers are taken widest first
    /// (ties in declaration order), and each is placed while the running
    /// total stays within `capacity` bytes. Placement changes only where a
    /// buffer lives: every buffer keeps its contents, operations and
    /// publication.
    #[must_use]
    pub(super) fn with_tile(mut self, capacity: usize, register_bytes: usize) -> Self {
        let cell = match self.real_format {
            SolveRealFormat::Binary32 => 4,
            _ => 8,
        };
        let mut access = BTreeMap::<&'static str, (bool, bool)>::new();
        for step in &self.body {
            step.note_access(&mut access);
        }
        let bytes = |buffer: &Buffer| buffer.length.saturating_mul(cell);
        let mut working = self
            .buffers
            .iter()
            .filter(|buffer| buffer.output.is_some() || buffer.input.is_none())
            .filter(|buffer| access.get(buffer.name) == Some(&(true, true)))
            .filter(|buffer| bytes(buffer) > register_bytes)
            .collect::<Vec<_>>();
        working.sort_by_key(|buffer| std::cmp::Reverse(buffer.length));
        let mut total = 0usize;
        let mut placed = Vec::new();
        for buffer in working {
            total = total.saturating_add(bytes(buffer));
            if total > capacity {
                break;
            }
            placed.push(buffer.name);
        }
        self.tile = self
            .buffers
            .iter()
            .map(|buffer| buffer.name)
            .filter(|name| placed.contains(name))
            .collect();
        self
    }

    /// The same program over `format`. A Binary32 program rounds each
    /// literal once to nearest; the trace then checks the rounded program
    /// against the owner's own Binary32 constants, so a literal the owner
    /// spells differently refuses the proof.
    pub(super) fn in_format(mut self, format: SolveRealFormat) -> Self {
        if format == SolveRealFormat::Binary32 {
            for step in &mut self.body {
                step.round_literals();
            }
        }
        self.real_format = format;
        self
    }
}

impl Step {
    /// Record, for each buffer, whether this step reads it and whether it
    /// stores it (SOLVE-C153).
    fn note_access(&self, access: &mut BTreeMap<&'static str, (bool, bool)>) {
        match self {
            Self::Scope { body } | Self::Range { body, .. } => {
                body.iter().for_each(|step| step.note_access(access));
            }
            Self::LetIndex { .. } => {}
            Self::LetReal { value, .. } | Self::SetReal { value, .. } => value.note_reads(access),
            Self::Store { buffer, value, .. } => {
                value.note_reads(access);
                access.entry(buffer).or_default().1 = true;
            }
            Self::If { test, body } => {
                test.note_reads(access);
                body.iter().for_each(|step| step.note_access(access));
            }
            Self::IfIndexLess {
                body, otherwise, ..
            } => {
                body.iter()
                    .chain(otherwise)
                    .for_each(|step| step.note_access(access));
            }
            Self::Require { test, rejected } => {
                test.note_reads(access);
                rejected.iter().for_each(|step| step.note_access(access));
            }
        }
    }

    fn round_literals(&mut self) {
        match self {
            Self::Scope { body } | Self::Range { body, .. } => {
                body.iter_mut().for_each(Self::round_literals);
            }
            Self::LetIndex { .. } => {}
            Self::LetReal { value, .. }
            | Self::SetReal { value, .. }
            | Self::Store { value, .. } => value.round_literals(),
            Self::If { test, body } => {
                test.round_literals();
                body.iter_mut().for_each(Self::round_literals);
            }
            Self::IfIndexLess {
                body, otherwise, ..
            } => {
                body.iter_mut().for_each(Self::round_literals);
                otherwise.iter_mut().for_each(Self::round_literals);
            }
            Self::Require { test, rejected } => {
                test.round_literals();
                rejected.iter_mut().for_each(Self::round_literals);
            }
        }
    }
}

impl Predicate {
    fn note_reads(&self, access: &mut BTreeMap<&'static str, (bool, bool)>) {
        match self {
            Self::Compare(_, lhs, rhs) => {
                lhs.note_reads(access);
                rhs.note_reads(access);
            }
            Self::And(lhs, rhs) | Self::Or(lhs, rhs) => {
                lhs.note_reads(access);
                rhs.note_reads(access);
            }
        }
    }

    fn round_literals(&mut self) {
        match self {
            Self::Compare(_, lhs, rhs) => {
                lhs.round_literals();
                rhs.round_literals();
            }
            Self::And(lhs, rhs) | Self::Or(lhs, rhs) => {
                lhs.round_literals();
                rhs.round_literals();
            }
        }
    }
}

impl Real {
    fn note_reads(&self, access: &mut BTreeMap<&'static str, (bool, bool)>) {
        match self {
            Self::Read(buffer, _) => access.entry(buffer).or_default().0 = true,
            Self::Negate(operand) | Self::ReciprocalSqrt32(operand) => operand.note_reads(access),
            Self::Fma32(x, y, z) => {
                x.note_reads(access);
                y.note_reads(access);
                z.note_reads(access);
            }
            Self::Binary(_, lhs, rhs) => {
                lhs.note_reads(access);
                rhs.note_reads(access);
            }
            Self::Literal(_) | Self::Literal32(_) | Self::Local(_) => {}
        }
    }

    fn round_literals(&mut self) {
        match self {
            // Round to nearest, as IEEE 754 conversion does.
            #[allow(clippy::cast_possible_truncation)]
            Self::Literal(value) => *self = Self::Literal32((*value as f32).to_bits()),
            Self::Negate(operand) | Self::ReciprocalSqrt32(operand) => operand.round_literals(),
            Self::Fma32(x, y, z) => {
                x.round_literals();
                y.round_literals();
                z.round_literals();
            }
            Self::Binary(_, lhs, rhs) => {
                lhs.round_literals();
                rhs.round_literals();
            }
            Self::Literal32(_) | Self::Local(_) | Self::Read(..) => {}
        }
    }

    pub(super) fn negate(self) -> Self {
        Self::Negate(Box::new(self))
    }

    fn fma32(self, y: Self, z: Self) -> Self {
        Self::Fma32(Box::new(self), Box::new(y), Box::new(z))
    }

    pub(super) fn binary(self, operator: SolveBinaryOperator, rhs: Self) -> Self {
        Self::Binary(operator, Box::new(self), Box::new(rhs))
    }

    pub(super) fn compare(self, operator: SolveCompareOperator, rhs: Self) -> Predicate {
        Predicate::Compare(operator, self, rhs)
    }
}

#[derive(Clone, Debug, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub(super) enum Predicate {
    Compare(SolveCompareOperator, Real, Real),
    And(Box<Predicate>, Box<Predicate>),
    Or(Box<Predicate>, Box<Predicate>),
}

#[derive(Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum Step {
    Scope {
        body: Vec<Step>,
    },
    LetIndex {
        name: &'static str,
        value: Index,
    },
    LetReal {
        name: &'static str,
        value: Real,
    },
    SetReal {
        name: &'static str,
        value: Real,
    },
    Store {
        buffer: &'static str,
        index: Index,
        value: Real,
    },
    Range {
        name: &'static str,
        first: Index,
        end: Index,
        reverse: bool,
        stride: usize,
        independent: bool,
        /// SOLVE-C151: an independent range whose passes are only local
        /// bindings and one final store. A renderer may compute a block of
        /// passes' values before it stores any of them.
        #[serde(skip_serializing_if = "std::ops::Not::not")]
        staged: bool,
        body: Vec<Step>,
    },
    If {
        test: Predicate,
        body: Vec<Step>,
    },
    IfIndexLess {
        left: Index,
        right: Index,
        body: Vec<Step>,
        otherwise: Vec<Step>,
    },
    Require {
        test: Predicate,
        rejected: Vec<Step>,
    },
}

pub(super) fn range(
    name: &'static str,
    first: Index,
    end: Index,
    reverse: bool,
    stride: usize,
    body: Vec<Step>,
) -> Step {
    Step::Range {
        name,
        first,
        end,
        reverse,
        stride,
        independent: false,
        staged: false,
        body,
    }
}

pub(super) fn independent_range(name: &'static str, end: Index, body: Vec<Step>) -> Step {
    Step::Range {
        name,
        first: Index::Literal(0),
        end,
        reverse: false,
        stride: 1,
        independent: true,
        staged: stages_one_store(&body),
        body,
    }
}

/// Local bindings followed by exactly one store.
fn stages_one_store(body: &[Step]) -> bool {
    matches!(body.split_last(), Some((Step::Store { .. }, bindings))
        if bindings.iter().all(|step| matches!(step, Step::LetIndex { .. } | Step::LetReal { .. })))
}
