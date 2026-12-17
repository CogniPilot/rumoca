//! Scalar operations and counted regions of a verified packed host program.

use rumoca_ir_solve::{SolveBinaryOperator, SolveCompareOperator};
use serde::Serialize;

mod ancestry;
pub(super) use ancestry::{factor, substitute};
mod evaluate;
pub(super) use evaluate::evaluate;

#[derive(Debug, Serialize)]
pub(in crate::packed_substitution) struct LoopProgram {
    pub(super) tables: Vec<IndexTable>,
    pub(super) buffers: Vec<Buffer>,
    pub(super) body: Vec<Step>,
    pub(super) status_output: Option<usize>,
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
    Remainder(Box<Index>, usize),
}

impl Index {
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
    Local(&'static str),
    Read(&'static str, Index),
    Binary(SolveBinaryOperator, Box<Real>, Box<Real>),
}

impl Real {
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
}

#[derive(Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum Step {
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
        body,
    }
}
