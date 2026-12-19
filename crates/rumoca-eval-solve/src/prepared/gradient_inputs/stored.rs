//! Block rows whose gradient by the block's unknowns is a stored value.
//!
//! An affine projection block forms its Jacobian one column at a time by
//! directional evaluation of its row programs. For the rows of
//! `aic * gamma = rhs`, solved for `gamma`, every entry is already stored:
//! `d row[i] / d gamma[j]` is the coordinate `aic[i, j]`. This module proves
//! that from a row program and names each entry's source, so a block can read
//! its Jacobian instead of evaluating it.
//!
//! The proof is an abstract interpretation of the program's primal scalar and
//! tensor arithmetic, element by element. Each register is one of:
//! - independent of the unknowns, and possibly exactly one source (a
//!   coordinate outside the block, a parameter or a constant);
//! - affine in the unknowns with one source per unknown; or
//! - opaque: it depends on the unknowns in any other way.
//!
//! A coefficient survives negation, addition and subtraction, and the product
//! of a unit coefficient with a single-source value. Anything else is opaque,
//! including a product of two unknowns, a second term in an unknown already
//! present, a division by or of an unknown, a function of an unknown, or a
//! branch on one. An output is proved when it is affine or independent; an
//! opaque output keeps the directional Jacobian. An operation outside the
//! modelled vocabulary declines the whole program, since what it reads is not
//! modelled.
//!
//! The entry read this way equals the directional derivative's value. The
//! only difference allowed is the sign of a zero: a directional evaluation
//! adds the zero products of the other columns.
mod block;
pub use block::StoredValue;

use std::collections::BTreeMap;

use rumoca_ir_solve::{BinaryOp, LinearOp, Reg, TensorInputKind, UnaryOp};

/// Where a stored Jacobian entry is read from.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum StoredSource {
    /// A solver coordinate the block does not solve.
    Y(usize),
    /// A parameter slot.
    P(usize),
    /// A constant, as its IEEE 754 bits.
    Constant(u64),
}

/// One nonzero entry of a row's gradient by the block's unknowns: the
/// source, negated when `negated`, at `column`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct StoredEntry {
    /// The unknown the row is differentiated by.
    pub column: usize,
    pub source: StoredSource,
    pub negated: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Coefficient {
    source: StoredSource,
    negated: bool,
}

const UNIT: StoredSource = StoredSource::Constant(0x3FF0_0000_0000_0000);

impl Coefficient {
    fn source(source: StoredSource) -> Self {
        Self {
            source,
            negated: false,
        }
    }

    fn negated(self) -> Self {
        Self {
            negated: !self.negated,
            ..self
        }
    }

    /// `factor * self` as one source: only a unit coefficient takes one.
    fn scaled_by(self, factor: Self) -> Option<Self> {
        (self.source == UNIT).then_some(Self {
            source: factor.source,
            negated: factor.negated != self.negated,
        })
    }
}

#[derive(Debug, Clone)]
enum Value {
    /// Independent of the unknowns; `Some` when it is exactly one source.
    Known(Option<Coefficient>),
    /// Affine in the unknowns: one coefficient per unknown it depends on.
    Affine(BTreeMap<usize, Coefficient>),
    /// Depends on the unknowns, not as stored coefficients.
    Opaque,
}

impl Value {
    fn negated(&self) -> Self {
        match self {
            Self::Known(source) => Self::Known(source.map(Coefficient::negated)),
            Self::Affine(columns) => Self::Affine(
                columns
                    .iter()
                    .map(|(&column, coefficient)| (column, coefficient.negated()))
                    .collect(),
            ),
            Self::Opaque => Self::Opaque,
        }
    }

    fn is_known(&self) -> bool {
        matches!(self, Self::Known(_))
    }

    /// A value computed from `inputs` by a function other than an affine
    /// combination: known when every input is, opaque otherwise.
    fn function_of<'a>(inputs: impl IntoIterator<Item = &'a Self>) -> Self {
        if inputs.into_iter().all(Self::is_known) {
            Self::Known(None)
        } else {
            Self::Opaque
        }
    }
}

/// `lhs + rhs`, or `lhs - rhs` when `subtract`.
fn sum(lhs: &Value, rhs: &Value, subtract: bool) -> Value {
    let rhs = if subtract { rhs.negated() } else { rhs.clone() };
    match (lhs, rhs) {
        (Value::Opaque, _) | (_, Value::Opaque) => Value::Opaque,
        (Value::Known(_), Value::Known(_)) => Value::Known(None),
        (Value::Affine(columns), Value::Known(_)) => Value::Affine(columns.clone()),
        (Value::Known(_), affine @ Value::Affine(_)) => affine,
        (Value::Affine(left), Value::Affine(right)) => {
            let mut columns = left.clone();
            for (column, coefficient) in right {
                // Two terms in one unknown would sum two sources.
                if columns.insert(column, coefficient).is_some() {
                    return Value::Opaque;
                }
            }
            Value::Affine(columns)
        }
    }
}

fn product(lhs: &Value, rhs: &Value) -> Value {
    match (lhs, rhs) {
        (Value::Known(_), Value::Known(_)) => Value::Known(None),
        (Value::Known(Some(factor)), Value::Affine(columns))
        | (Value::Affine(columns), Value::Known(Some(factor))) => columns
            .iter()
            .map(|(&column, coefficient)| Some((column, coefficient.scaled_by(*factor)?)))
            .collect::<Option<_>>()
            .map_or(Value::Opaque, Value::Affine),
        _ => Value::Opaque,
    }
}

fn binary(op: BinaryOp, lhs: &Value, rhs: &Value) -> Value {
    match op {
        BinaryOp::Add => sum(lhs, rhs, false),
        BinaryOp::Sub => sum(lhs, rhs, true),
        BinaryOp::Mul => product(lhs, rhs),
        _ => Value::function_of([lhs, rhs]),
    }
}

fn unary(op: UnaryOp, arg: &Value) -> Value {
    match op {
        UnaryOp::Neg => arg.negated(),
        _ => Value::function_of([arg]),
    }
}

/// Register-indexed abstract values; reading an unwritten register declines.
#[derive(Default)]
struct Registers(BTreeMap<Reg, Value>);

impl Registers {
    fn get(&self, register: Reg) -> Option<&Value> {
        self.0.get(&register)
    }

    /// `start + offset`, declining an overflow.
    fn at(&self, start: Reg, offset: usize) -> Option<&Value> {
        self.get(start.checked_add(Reg::try_from(offset).ok()?)?)
    }

    fn set(&mut self, register: Reg, value: Value) {
        self.0.insert(register, value);
    }

    fn set_at(&mut self, start: Reg, offset: usize, value: Value) -> Option<()> {
        self.set(start.checked_add(Reg::try_from(offset).ok()?)?, value);
        Some(())
    }
}

/// The value of loading coordinate `index` of `input`.
fn load(input: TensorInputKind, index: usize, unknowns: &[usize]) -> Value {
    match input {
        TensorInputKind::Y if unknowns.contains(&index) => {
            Value::Affine(BTreeMap::from([(index, Coefficient::source(UNIT))]))
        }
        TensorInputKind::Y => Value::Known(Some(Coefficient::source(StoredSource::Y(index)))),
        TensorInputKind::P => Value::Known(Some(Coefficient::source(StoredSource::P(index)))),
    }
}

/// Sum of `lhs[k] * rhs[k]` over `k`, summed from the first term as the
/// evaluator sums it.
fn dot(terms: impl Iterator<Item = Option<(Value, Value)>>) -> Option<Value> {
    let mut total: Option<Value> = None;
    for term in terms {
        let (lhs, rhs) = term?;
        let term = product(&lhs, &rhs);
        total = Some(match total {
            None => term,
            Some(total) => sum(&total, &term, false),
        });
    }
    // An empty dot is the constant zero.
    Some(total.unwrap_or(Value::Known(None)))
}

/// One operand of a strided dot: its first register, the offset of its first
/// term and the distance between terms.
type Strided = (Reg, usize, usize);

/// `sum over k < count of lhs[k] * rhs[k]` over two strided operands.
fn strided_dot(registers: &Registers, lhs: Strided, rhs: Strided, count: usize) -> Option<Value> {
    let operand = |(start, first, stride): Strided, term: usize| {
        registers
            .at(start, first.checked_add(term.checked_mul(stride)?)?)
            .cloned()
    };
    dot((0..count).map(|term| Some((operand(lhs, term)?, operand(rhs, term)?))))
}

/// One scalar operation; a tensor operation goes to `tensor_step`. `None`
/// declines the program.
fn step(
    op: &LinearOp,
    registers: &mut Registers,
    outputs: &mut Vec<Value>,
    unknowns: &[usize],
) -> Option<()> {
    let (dst, value) = match *op {
        LinearOp::Const { dst, value } => (
            dst,
            Value::Known(Some(Coefficient::source(StoredSource::Constant(
                value.to_bits(),
            )))),
        ),
        LinearOp::LoadP { dst, index } => (dst, load(TensorInputKind::P, index, unknowns)),
        LinearOp::LoadY { dst, index } => (dst, load(TensorInputKind::Y, index, unknowns)),
        LinearOp::LoadTime { dst } => (dst, Value::Known(None)),
        LinearOp::Move { dst, src } => (dst, registers.get(src)?.clone()),
        LinearOp::Unary { dst, op, arg } => (dst, unary(op, registers.get(arg)?)),
        LinearOp::Binary { dst, op, lhs, rhs } => {
            (dst, binary(op, registers.get(lhs)?, registers.get(rhs)?))
        }
        LinearOp::Compare { dst, lhs, rhs, .. } => (
            dst,
            Value::function_of([registers.get(lhs)?, registers.get(rhs)?]),
        ),
        LinearOp::Select {
            dst,
            cond,
            if_true,
            if_false,
        } => (
            dst,
            Value::function_of([
                registers.get(cond)?,
                registers.get(if_true)?,
                registers.get(if_false)?,
            ]),
        ),
        LinearOp::StoreOutput { src } => {
            outputs.push(registers.get(src)?.clone());
            return Some(());
        }
        _ => return tensor_step(op, registers, outputs, unknowns),
    };
    registers.set(dst, value);
    Some(())
}

/// One primal tensor operation (one lane, no seed); `None` declines the
/// program. Every element of a result is read before any is written, as the
/// evaluator forms the whole result before storing it.
fn tensor_step(
    op: &LinearOp,
    registers: &mut Registers,
    outputs: &mut Vec<Value>,
    unknowns: &[usize],
) -> Option<()> {
    let (dst_start, values) = match *op {
        LinearOp::TensorLoad {
            dst_start,
            input,
            input_start,
            count,
            seed_start: None,
            lanes: 1,
        } => (
            dst_start,
            (0..count)
                .map(|offset| Some(load(input, input_start.checked_add(offset)?, unknowns)))
                .collect::<Option<Vec<_>>>()?,
        ),
        LinearOp::TensorBinary {
            dst_start,
            op,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes: 1,
        } => (
            dst_start,
            (0..count)
                .map(|element| {
                    let lhs = registers.at(lhs_start, element.checked_mul(lhs_stride)?)?;
                    let rhs = registers.at(rhs_start, element.checked_mul(rhs_stride)?)?;
                    Some(binary(op, lhs, rhs))
                })
                .collect::<Option<Vec<_>>>()?,
        ),
        // Row-major: element (row, column) is row `row` of the left operand
        // dotted with column `column` of the right.
        LinearOp::MatrixMultiply {
            dst_start,
            lhs_start,
            rhs_start,
            rows,
            inner,
            columns,
            lanes: 1,
        } => (
            dst_start,
            (0..rows.checked_mul(columns)?)
                .map(|element| {
                    let (row, column) = (element / columns, element % columns);
                    let lhs = (lhs_start, row.checked_mul(inner)?, 1);
                    strided_dot(registers, lhs, (rhs_start, column, columns), inner)
                })
                .collect::<Option<Vec<_>>>()?,
        ),
        LinearOp::DotProduct {
            dst,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
        } => (
            dst,
            vec![strided_dot(
                registers,
                (lhs_start, 0, lhs_stride),
                (rhs_start, 0, rhs_stride),
                count,
            )?],
        ),
        LinearOp::StoreOutputRange {
            start,
            count,
            stride,
        } => {
            for element in 0..count {
                outputs.push(registers.at(start, element.checked_mul(stride)?)?.clone());
            }
            return Some(());
        }
        _ => return None,
    };
    for (offset, value) in values.into_iter().enumerate() {
        registers.set_at(dst_start, offset, value)?;
    }
    Some(())
}

/// Per output of `program`, in output order: each nonzero entry of its
/// gradient by `unknowns`, ascending by column, when every entry is one
/// stored source (empty when the output does not depend on them), or `None`
/// for an output that depends on them otherwise. `None` overall when the
/// program has an operation outside the modelled vocabulary.
#[must_use]
pub fn stored_y_gradients(
    program: &[LinearOp],
    unknowns: &[usize],
) -> Option<Vec<Option<Vec<StoredEntry>>>> {
    let mut registers = Registers::default();
    let mut outputs = Vec::new();
    for op in program {
        step(op, &mut registers, &mut outputs, unknowns)?;
    }
    Some(
        outputs
            .into_iter()
            .map(|output| match output {
                Value::Known(_) => Some(Vec::new()),
                Value::Affine(columns) => Some(
                    columns
                        .into_iter()
                        .map(|(column, coefficient)| StoredEntry {
                            column,
                            source: coefficient.source,
                            negated: coefficient.negated,
                        })
                        .collect(),
                ),
                Value::Opaque => None,
            })
            .collect(),
    )
}

#[cfg(test)]
mod tests;
