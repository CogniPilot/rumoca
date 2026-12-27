//! Exact scalar terms used only while checking the packed schedule.

use rumoca_ir_solve::{
    SolveBinaryOperator as Binary, SolveCompareOperator as Compare, SolveScalarType,
    fold_integer_compare, fold_scalar_binary, fold_scalar_unary,
};
use rustc_hash::FxHashMap;

mod host_arithmetic;
pub(super) use host_arithmetic::HostArithmetic;

pub(super) type Cell = usize;
pub(super) type Value = Vec<Cell>;

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
enum Term {
    Integer(i64),
    IntegerSubtract(Cell, Cell, i64, i64),
    Boolean(bool),
    Real(u64),
    Real32(u32),
    FusedMultiplyAdd32(Cell, Cell, Cell),
    ReciprocalSqrt32(Cell),
    Input(usize, usize),
    Binary(Binary, Cell, Cell),
    Compare(Compare, Cell, Cell),
    Not(Cell),
    Negate(Cell),
    Sqrt(Cell),
    /// The Real magnitude, clearing only the sign bit (C `fabs`).
    Abs(Cell),
    /// A Real library function (`sin`, `exp`, `floor`, ...), never folded.
    Math(rumoca_ir_solve::SolveUnaryOperator, Cell),
    Select(Cell, Cell, Cell),
}

impl Term {
    fn operands(self) -> Vec<Cell> {
        match self {
            Self::Integer(_)
            | Self::Boolean(_)
            | Self::Real(_)
            | Self::Real32(_)
            | Self::Input(..) => Vec::new(),
            Self::Binary(_, lhs, rhs)
            | Self::Compare(_, lhs, rhs)
            | Self::IntegerSubtract(lhs, rhs, ..) => vec![lhs, rhs],
            Self::Not(operand)
            | Self::Negate(operand)
            | Self::ReciprocalSqrt32(operand)
            | Self::Sqrt(operand)
            | Self::Abs(operand)
            | Self::Math(_, operand) => vec![operand],
            Self::Select(test, yes, no) => vec![test, yes, no],
            Self::FusedMultiplyAdd32(lhs, rhs, addend) => vec![lhs, rhs, addend],
        }
    }
}

pub(super) struct Expressions {
    terms: Vec<Term>,
    indices: FxHashMap<Term, Cell>,
    select_integer_bounds: FxHashMap<Cell, (i64, i64)>,
    remaining: usize,
    arithmetic_guards: bool,
    resolved: FxHashMap<(Cell, Cell, bool), Cell>,
}

impl Expressions {
    pub(super) fn new(work: usize) -> Self {
        Self {
            terms: Vec::new(),
            indices: FxHashMap::default(),
            select_integer_bounds: FxHashMap::default(),
            remaining: work,
            arithmetic_guards: false,
            resolved: FxHashMap::default(),
        }
    }

    /// Keep ordered terms beneath real guards. A bounded Integer subtraction
    /// stays as one node, so distinct rank histories do not multiply the trace.
    pub(super) fn keep_arithmetic_guards(&mut self) {
        self.arithmetic_guards = true;
    }

    pub(super) fn debit(&mut self, work: usize) -> Option<()> {
        self.remaining = self.remaining.checked_sub(work)?;
        Some(())
    }

    fn intern(&mut self, term: Term) -> Cell {
        let next = self.terms.len();
        let cell = *self.indices.entry(term).or_insert(next);
        if cell == next {
            // A select's immutable arms are already issued. Record the range
            // here so later subtractions do not walk the same shared history.
            if let Term::Select(_, yes, no) = term
                && let Some((yes_min, yes_max)) = self.integer_bounds(yes)
                && let Some((no_min, no_max)) = self.integer_bounds(no)
            {
                self.select_integer_bounds
                    .insert(cell, (yes_min.min(no_min), yes_max.max(no_max)));
            }
            self.terms.push(term);
        }
        cell
    }

    pub(super) fn real(&mut self, bits: u64) -> Cell {
        self.intern(Term::Real(bits))
    }

    pub(super) fn real32(&mut self, bits: u32) -> Cell {
        self.intern(Term::Real32(bits))
    }

    pub(super) fn reciprocal_sqrt32(&mut self, input: Cell) -> Cell {
        self.intern(Term::ReciprocalSqrt32(input))
    }

    pub(super) fn fused_multiply_add32(&mut self, lhs: Cell, rhs: Cell, addend: Cell) -> Cell {
        self.intern(Term::FusedMultiplyAdd32(lhs, rhs, addend))
    }

    pub(super) fn boolean(&mut self, value: bool) -> Cell {
        self.intern(Term::Boolean(value))
    }

    pub(super) fn integer(&mut self, value: i64) -> Cell {
        self.intern(Term::Integer(value))
    }

    pub(super) fn real_inputs(&mut self, input: usize, count: usize) -> Value {
        (0..count).map(|cell| self.input(input, cell)).collect()
    }

    pub(super) fn input(&mut self, input: usize, cell: usize) -> Cell {
        self.intern(Term::Input(input, cell))
    }

    /// The input element a cell names, if it is an input term.
    pub(super) fn input_of(&self, value: Cell) -> Option<(usize, usize)> {
        match self.terms[value] {
            Term::Input(input, element) => Some((input, element)),
            _ => None,
        }
    }

    /// Whether a cell is an Integer or Boolean literal.
    pub(super) fn is_literal(&self, value: Cell) -> bool {
        matches!(self.terms[value], Term::Integer(_) | Term::Boolean(_))
    }

    /// Every input element a term reaches through its operands.
    pub(super) fn reached_inputs(
        &self,
        roots: &[Cell],
    ) -> std::collections::BTreeSet<(usize, usize)> {
        let mut seen = vec![false; self.terms.len()];
        let mut pending: Vec<Cell> = roots.to_vec();
        let mut inputs = std::collections::BTreeSet::new();
        while let Some(cell) = pending.pop() {
            if std::mem::replace(&mut seen[cell], true) {
                continue;
            }
            if let Term::Input(input, element) = self.terms[cell] {
                inputs.insert((input, element));
            }
            pending.extend(self.terms[cell].operands());
        }
        inputs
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
        if matches!(ty, SolveScalarType::Real { .. }) {
            return match operator {
                rumoca_ir_solve::SolveUnaryOperator::Sqrt => Some(self.sqrt(value)),
                rumoca_ir_solve::SolveUnaryOperator::Negate => Some(self.negate_real(value)),
                rumoca_ir_solve::SolveUnaryOperator::Abs => Some(self.intern(Term::Abs(value))),
                rumoca_ir_solve::SolveUnaryOperator::Not
                | rumoca_ir_solve::SolveUnaryOperator::Sign => None,
                library => Some(self.intern(Term::Math(library, value))),
            };
        }
        let literal = self.known_ordinal(value)?;
        Some(self.ordinal_cell(ty, fold_scalar_unary(ty, operator, literal)?))
    }

    fn negate_real(&mut self, value: Cell) -> Cell {
        match self.terms[value] {
            Term::Real(bits) => self.real(bits ^ (1_u64 << 63)),
            Term::Negate(operand) => operand,
            _ => self.intern(Term::Negate(value)),
        }
    }

    /// MLS `min`/`max` of two Reals, as the target's NaN-propagating
    /// `rumoca_real_min`/`rumoca_real_max`. Never folded.
    pub(super) fn real_extremum(&mut self, operator: Binary, lhs: Cell, rhs: Cell) -> Option<Cell> {
        matches!(
            operator,
            Binary::Min | Binary::Max | Binary::Atan2 | Binary::Power
        )
        .then(|| self.intern(Term::Binary(operator, lhs, rhs)))
    }

    /// An Integer or Boolean comparison whose operands are not literal
    /// ordinals, kept as one exact term for an expression program.
    pub(super) fn symbolic_compare(&mut self, operator: Compare, lhs: Cell, rhs: Cell) -> Cell {
        self.intern(Term::Compare(operator, lhs, rhs))
    }

    pub(super) fn sqrt(&mut self, value: Cell) -> Cell {
        self.intern(Term::Sqrt(value))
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
        if ty == SolveScalarType::Boolean {
            match operator {
                Binary::And => {
                    let no = self.boolean(false);
                    return self.select(lhs, rhs, no);
                }
                Binary::Or => {
                    let yes = self.boolean(true);
                    return self.select(lhs, yes, rhs);
                }
                _ => {}
            }
        }
        if self.arithmetic_guards
            && operator == Binary::Subtract
            && let SolveScalarType::Integer(domain) = ty
            && (self.known_integer(lhs).is_none() || self.known_integer(rhs).is_none())
            && let Some((lhs_minimum, lhs_maximum)) = self.integer_bounds(lhs)
            && let Some((rhs_minimum, rhs_maximum)) = self.integer_bounds(rhs)
            && let Some(minimum) = lhs_minimum.checked_sub(rhs_maximum)
            && let Some(maximum) = lhs_maximum.checked_sub(rhs_minimum)
            && domain.contains(minimum)
            && domain.contains(maximum)
        {
            return Some(self.intern(Term::IntegerSubtract(lhs, rhs, minimum, maximum)));
        }
        self.lift_ordinals(lhs, rhs, |arena, lhs, rhs| {
            let value = fold_scalar_binary(ty, operator, (lhs, rhs))?;
            Some(arena.ordinal_cell(ty, value))
        })
    }

    fn integer_bounds(&self, value: Cell) -> Option<(i64, i64)> {
        match self.terms[value] {
            Term::Integer(value) => Some((value, value)),
            Term::IntegerSubtract(_, _, minimum, maximum) => Some((minimum, maximum)),
            Term::Select(..) => self.select_integer_bounds.get(&value).copied(),
            _ => None,
        }
    }

    /// A Real library binary (`min`, `max`, `atan2`, `^`) as an opaque
    /// term when `library`, otherwise exact arithmetic.
    pub(super) fn library_or_binary(
        &mut self,
        library: bool,
        ty: SolveScalarType,
        operator: Binary,
        lhs: Cell,
        rhs: Cell,
    ) -> Option<Cell> {
        if library {
            return self.real_extremum(operator, lhs, rhs);
        }
        self.binary(ty, operator, lhs, rhs)
    }

    /// A decided comparison, or, when `symbolic`, an undecided one kept as
    /// a term.
    pub(super) fn compare_or_symbolic(
        &mut self,
        symbolic: bool,
        ty: SolveScalarType,
        operator: Compare,
        lhs: Cell,
        rhs: Cell,
    ) -> Option<Cell> {
        if let Some(decided) = self.compare(ty, operator, lhs, rhs) {
            return Some(decided);
        }
        symbolic.then(|| self.symbolic_compare(operator, lhs, rhs))
    }

    pub(super) fn compare(
        &mut self,
        ty: SolveScalarType,
        operator: Compare,
        lhs: Cell,
        rhs: Cell,
    ) -> Option<Cell> {
        if matches!(ty, SolveScalarType::Real { .. }) {
            if self.arithmetic_guards
                && let Term::Select(test, yes, no) = self.terms[lhs]
                && self.terms[test] == Term::Compare(operator, no, rhs)
            {
                // On the false arm the comparison repeats the failed test.
                let on_true = self.intern(Term::Compare(operator, yes, rhs));
                let no = self.boolean(false);
                return self.select(test, on_true, no);
            }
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
        if let Term::Not(operand) = self.terms[condition] {
            return self.assume(value, operand, !taken);
        }
        if self.arithmetic_guards
            && taken
            && let Term::Select(test, yes, no) = self.terms[condition]
            && self.known_bool(no) == Some(false)
        {
            let value = self.assume_at(value, condition, true, 0)?;
            let value = self.assume(value, test, true)?;
            return self.assume(value, yes, true);
        }
        self.assume_at(value, condition, taken, 0)
    }

    fn assume_at(
        &mut self,
        value: Cell,
        condition: Cell,
        taken: bool,
        depth: usize,
    ) -> Option<Cell> {
        // Interning assigns each term an index after all its operands. An
        // older term cannot contain this condition, and its unchanged
        // operands already have their canonical form. Compound guard
        // implications still run separately in `assume`.
        if value < condition {
            return Some(value);
        }
        if self.arithmetic_guards {
            if let Some(&result) = self.resolved.get(&(value, condition, taken)) {
                return Some(result);
            }
            self.debit(1)?;
            let result = self.assume_term(value, condition, taken, depth)?;
            if self.resolved.len() < 500_000 {
                self.resolved.insert((value, condition, taken), result);
            }
            return Some(result);
        }
        self.assume_term(value, condition, taken, depth)
    }

    fn assume_term(
        &mut self,
        value: Cell,
        condition: Cell,
        taken: bool,
        depth: usize,
    ) -> Option<Cell> {
        if depth >= if self.arithmetic_guards { 512 } else { 64 } {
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
            Term::Binary(operator, lhs, rhs) if self.arithmetic_guards => {
                let lhs = self.assume_at(lhs, condition, taken, depth + 1)?;
                let rhs = self.assume_at(rhs, condition, taken, depth + 1)?;
                self.real_binary(operator, lhs, rhs)
            }
            Term::Negate(operand) if self.arithmetic_guards => {
                let operand = self.assume_at(operand, condition, taken, depth + 1)?;
                Some(self.negate_real(operand))
            }
            Term::Sqrt(operand) if self.arithmetic_guards => {
                let operand = self.assume_at(operand, condition, taken, depth + 1)?;
                Some(self.sqrt(operand))
            }
            Term::Compare(operator, lhs, rhs) if self.arithmetic_guards => {
                let lhs = self.assume_at(lhs, condition, taken, depth + 1)?;
                let rhs = self.assume_at(rhs, condition, taken, depth + 1)?;
                let comparison = self.intern(Term::Compare(operator, lhs, rhs));
                if comparison == condition {
                    Some(self.boolean(taken))
                } else {
                    Some(comparison)
                }
            }
            Term::IntegerSubtract(lhs, rhs, minimum, maximum) if self.arithmetic_guards => {
                let lhs = self.assume_at(lhs, condition, taken, depth + 1)?;
                let rhs = self.assume_at(rhs, condition, taken, depth + 1)?;
                if let (Some(lhs), Some(rhs)) = (self.known_integer(lhs), self.known_integer(rhs)) {
                    return Some(self.integer(lhs.checked_sub(rhs)?));
                }
                Some(self.intern(Term::IntegerSubtract(lhs, rhs, minimum, maximum)))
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
        if yes == no {
            return Some(yes);
        }
        if let Term::Not(operand) = self.terms[condition] {
            return self.select(operand, no, yes);
        }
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
                if !self.arithmetic_guards
                    && !matches!(
                        self.terms[cell],
                        Term::Compare(..) | Term::Not(_) | Term::Select(..)
                    )
                {
                    return Some(cell);
                }
                assumptions
                    .iter()
                    .try_fold(cell, |cell, &(predicate, taken)| {
                        self.assume(cell, predicate, taken)
                    })
            })
            .collect()
    }
}
