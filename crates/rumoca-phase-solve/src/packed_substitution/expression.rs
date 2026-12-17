//! Exact scalar terms used only while checking the packed schedule.

use std::collections::HashMap;

use rumoca_ir_solve::{
    SolveBinaryOperator as Binary, SolveCompareOperator as Compare, SolveScalarType,
    fold_integer_compare, fold_scalar_binary, fold_scalar_unary,
};

pub(super) type Cell = usize;
pub(super) type Value = Vec<Cell>;

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
enum Term {
    Integer(i64),
    Boolean(bool),
    Real(u64),
    Input(usize, usize),
    Binary(Binary, Cell, Cell),
    Compare(Compare, Cell, Cell),
    Not(Cell),
    Select(Cell, Cell, Cell),
}

pub(super) struct Expressions {
    terms: Vec<Term>,
    indices: HashMap<Term, Cell>,
    remaining: usize,
}

impl Expressions {
    pub(super) fn new(work: usize) -> Self {
        Self {
            terms: Vec::new(),
            indices: HashMap::new(),
            remaining: work,
        }
    }

    pub(super) fn debit(&mut self, work: usize) -> Option<()> {
        self.remaining = self.remaining.checked_sub(work)?;
        Some(())
    }

    fn intern(&mut self, term: Term) -> Cell {
        *self.indices.entry(term).or_insert_with(|| {
            self.terms.push(term);
            self.terms.len() - 1
        })
    }

    pub(super) fn real(&mut self, bits: u64) -> Cell {
        self.intern(Term::Real(bits))
    }

    pub(super) fn boolean(&mut self, value: bool) -> Cell {
        self.intern(Term::Boolean(value))
    }

    pub(super) fn integer(&mut self, value: i64) -> Cell {
        self.intern(Term::Integer(value))
    }

    pub(super) fn real_inputs(&mut self, input: usize, count: usize) -> Value {
        (0..count)
            .map(|cell| self.intern(Term::Input(input, cell)))
            .collect()
    }

    pub(super) fn known_bool(&self, value: Cell) -> Option<bool> {
        match self.terms[value] {
            Term::Boolean(value) => Some(value),
            _ => None,
        }
    }

    pub(super) fn known_integer(&self, value: Cell) -> Option<i64> {
        match self.terms[value] {
            Term::Integer(value) => Some(value),
            _ => None,
        }
    }

    fn known_ordinal(&self, value: Cell) -> Option<i64> {
        self.known_integer(value)
            .or_else(|| self.known_bool(value).map(i64::from))
    }

    fn ordinal_cell(&mut self, ty: SolveScalarType, value: i64) -> Cell {
        if ty == SolveScalarType::Boolean {
            self.boolean(value != 0)
        } else {
            self.integer(value)
        }
    }

    fn negate_condition(&mut self, condition: Cell) -> Cell {
        match self.terms[condition] {
            Term::Boolean(value) => self.boolean(!value),
            Term::Not(value) => value,
            _ => self.intern(Term::Not(condition)),
        }
    }

    pub(super) fn unary(
        &mut self,
        ty: SolveScalarType,
        operator: rumoca_ir_solve::SolveUnaryOperator,
        value: Cell,
    ) -> Option<Cell> {
        if ty == SolveScalarType::Boolean && operator == rumoca_ir_solve::SolveUnaryOperator::Not {
            return Some(self.negate_condition(value));
        }
        let literal = self.known_ordinal(value)?;
        Some(self.ordinal_cell(ty, fold_scalar_unary(ty, operator, literal)?))
    }

    pub(super) fn real_binary(&mut self, operator: Binary, lhs: Cell, rhs: Cell) -> Option<Cell> {
        if !matches!(
            operator,
            Binary::Add | Binary::Subtract | Binary::Multiply | Binary::Divide
        ) {
            return None;
        }
        if let (Term::Real(lhs), Term::Real(rhs)) = (self.terms[lhs], self.terms[rhs]) {
            let (lhs, rhs) = (f64::from_bits(lhs), f64::from_bits(rhs));
            let result = match operator {
                Binary::Add => lhs + rhs,
                Binary::Subtract => lhs - rhs,
                Binary::Multiply => lhs * rhs,
                Binary::Divide => lhs / rhs,
                _ => return None,
            };
            // Keep a single spelling for constant expressions only when
            // there is no NaN payload choice by the host arithmetic.
            if result.is_finite() {
                return Some(self.real(result.to_bits()));
            }
        }
        Some(self.intern(Term::Binary(operator, lhs, rhs)))
    }

    pub(super) fn binary(
        &mut self,
        ty: SolveScalarType,
        operator: Binary,
        lhs: Cell,
        rhs: Cell,
    ) -> Option<Cell> {
        if matches!(ty, SolveScalarType::Real { .. }) {
            return self.real_binary(operator, lhs, rhs);
        }
        self.lift_ordinals(lhs, rhs, |arena, lhs, rhs| {
            let value = fold_scalar_binary(ty, operator, (lhs, rhs))?;
            Some(arena.ordinal_cell(ty, value))
        })
    }

    pub(super) fn compare(
        &mut self,
        ty: SolveScalarType,
        operator: Compare,
        lhs: Cell,
        rhs: Cell,
    ) -> Option<Cell> {
        if matches!(ty, SolveScalarType::Real { .. }) {
            return Some(self.intern(Term::Compare(operator, lhs, rhs)));
        }
        self.lift_ordinals(lhs, rhs, |arena, lhs, rhs| {
            Some(arena.boolean(fold_integer_compare(operator, lhs, rhs)))
        })
    }

    fn lift_ordinals(
        &mut self,
        lhs: Cell,
        rhs: Cell,
        evaluate: impl Fn(&mut Self, i64, i64) -> Option<Cell> + Copy,
    ) -> Option<Cell> {
        self.debit(1)?;
        for value in [lhs, rhs] {
            if let Term::Select(test, _, _) = self.terms[value] {
                let yes = (self.assume(lhs, test, true)?, self.assume(rhs, test, true)?);
                let no = (
                    self.assume(lhs, test, false)?,
                    self.assume(rhs, test, false)?,
                );
                let a = self.lift_ordinals(yes.0, yes.1, evaluate)?;
                let b = self.lift_ordinals(no.0, no.1, evaluate)?;
                return self.select(test, a, b);
            }
        }
        evaluate(self, self.known_ordinal(lhs)?, self.known_ordinal(rhs)?)
    }

    pub(super) fn assume(&mut self, value: Cell, condition: Cell, taken: bool) -> Option<Cell> {
        self.assume_at(value, condition, taken, 0)
    }

    fn assume_at(
        &mut self,
        value: Cell,
        condition: Cell,
        taken: bool,
        depth: usize,
    ) -> Option<Cell> {
        if depth >= 64 {
            return None;
        }
        if value == condition {
            return Some(self.boolean(taken));
        }
        match self.terms[value] {
            Term::Not(operand) if operand == condition => Some(self.boolean(!taken)),
            Term::Select(test, yes, no) if test == condition => {
                self.debit(1)?;
                self.assume_at(if taken { yes } else { no }, condition, taken, depth + 1)
            }
            Term::Select(test, yes, no) => {
                self.debit(1)?;
                let a = self.assume_at(yes, condition, taken, depth + 1)?;
                let b = self.assume_at(no, condition, taken, depth + 1)?;
                Some(self.join(test, a, b))
            }
            _ => Some(value),
        }
    }

    fn join(&mut self, condition: Cell, yes: Cell, no: Cell) -> Cell {
        if let Some(value) = self.known_bool(condition) {
            return if value { yes } else { no };
        }
        match (self.known_bool(yes), self.known_bool(no)) {
            _ if yes == no => yes,
            (Some(true), Some(false)) => condition,
            (Some(false), Some(true)) => self.negate_condition(condition),
            _ => self.intern(Term::Select(condition, yes, no)),
        }
    }

    pub(super) fn select(&mut self, condition: Cell, yes: Cell, no: Cell) -> Option<Cell> {
        if let Some(taken) = self.known_bool(condition) {
            return Some(if taken { yes } else { no });
        }
        let yes = self.assume(yes, condition, true)?;
        let no = self.assume(no, condition, false)?;
        Some(self.join(condition, yes, no))
    }

    pub(super) fn select_value(&mut self, condition: Cell, yes: Value, no: Value) -> Option<Value> {
        if yes.len() != no.len() {
            return None;
        }
        yes.into_iter()
            .zip(no)
            .map(|(a, b)| self.select(condition, a, b))
            .collect()
    }

    pub(super) fn resolve(&mut self, value: Value, assumptions: &[(Cell, bool)]) -> Option<Value> {
        if assumptions.is_empty() {
            return Some(value);
        }
        value
            .into_iter()
            .map(|cell| {
                assumptions
                    .iter()
                    .try_fold(cell, |cell, &(predicate, taken)| {
                        self.assume(cell, predicate, taken)
                    })
            })
            .collect()
    }
}
