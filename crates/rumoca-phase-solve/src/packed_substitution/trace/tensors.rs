//! Compact tensor constructions and permutations, element by element in
//! the order and rounding the typed program prints them.

use rumoca_core::{flatten_coordinates, row_major_coordinates};
use rumoca_ir_solve::{
    SolveBinaryOperator, SolveOperation, SolveRealFormat, SolveRegisterId, SolveScalarType,
};

use super::{Cell, Frame, Trace, Value};

impl Trace<'_> {
    pub(super) fn structural(
        &mut self,
        frame: &Frame<'_>,
        op: &SolveOperation,
    ) -> Option<(SolveRegisterId, Value)> {
        use SolveOperation as O;
        let types = frame.body.register_types();
        match op {
            O::Transpose {
                destination,
                operand,
            } => {
                let shape = types[operand.index()].dimensions();
                let (&rows, &columns) = (shape.first()?, shape.get(1)?);
                let (rows, columns) = (rows as usize, columns as usize);
                let trailing = shape[2..].iter().map(|&extent| extent as usize).product();
                let cells = transpose(frame.value(*operand)?, rows, columns, trailing)?;
                Some((*destination, cells))
            }
            O::ProjectSlice {
                destination,
                aggregate,
                origin,
            } => {
                let outer = types[aggregate.index()].dimensions();
                let slice = &types[destination.index()];
                if origin.len() != outer.len() || slice.dimensions().len() != outer.len() {
                    return None;
                }
                let source = frame.value(*aggregate)?;
                let cells = (0..slice.scalar_count() as usize)
                    .map(|ordinal| {
                        let relative = row_major_coordinates(slice.dimensions(), ordinal)?;
                        let coordinates = origin
                            .iter()
                            .zip(relative)
                            .map(|(&start, offset)| start.checked_add(offset))
                            .collect::<Option<Vec<_>>>()?;
                        source
                            .get(flatten_coordinates(outer, &coordinates)?)
                            .copied()
                    })
                    .collect::<Option<_>>()?;
                Some((*destination, cells))
            }
            O::Cross {
                destination,
                lhs,
                rhs,
            } => {
                let ty = self.real_element(types[destination.index()].element_type())?;
                let (a, b) = (frame.value(*lhs)?.to_vec(), frame.value(*rhs)?.to_vec());
                if a.len() != 3 || b.len() != 3 {
                    return None;
                }
                let mut cells = Vec::with_capacity(3);
                for i in 0..3 {
                    let (j, k) = ((i + 1) % 3, (i + 2) % 3);
                    let first = self.real(ty, SolveBinaryOperator::Multiply, a[j], b[k])?;
                    let second = self.real(ty, SolveBinaryOperator::Multiply, a[k], b[j])?;
                    cells.push(self.real(ty, SolveBinaryOperator::Subtract, first, second)?);
                }
                Some((*destination, cells))
            }
            O::Diagonal {
                destination,
                operand,
            } => {
                let ty = self.real_element(types[destination.index()].element_type())?;
                let values = frame.value(*operand)?.to_vec();
                let zero = self.real_literal(ty, 0.0);
                Some((*destination, square(values.len(), zero, |i| values[i])))
            }
            O::Identity { destination } => {
                let size = *types[destination.index()].dimensions().first()? as usize;
                let (zero, one) = match types[destination.index()].element_type() {
                    SolveScalarType::Integer(_) => {
                        (self.expressions.integer(0), self.expressions.integer(1))
                    }
                    element => {
                        let ty = self.real_element(element)?;
                        (self.real_literal(ty, 0.0), self.real_literal(ty, 1.0))
                    }
                };
                Some((*destination, square(size, zero, |_| one)))
            }
            O::Concatenate {
                destination,
                axis,
                operands,
            } => Some((
                *destination,
                concatenate(frame, *destination, *axis as usize, operands)?,
            )),
            _ => None,
        }
    }

    /// A Real element type the trace may build terms for.
    fn real_element(&self, ty: SolveScalarType) -> Option<SolveScalarType> {
        let SolveScalarType::Real { format } = ty else {
            return None;
        };
        (self.real32_arithmetic || format == SolveRealFormat::Binary64).then_some(ty)
    }

    fn real(
        &mut self,
        ty: SolveScalarType,
        operator: SolveBinaryOperator,
        lhs: Cell,
        rhs: Cell,
    ) -> Option<Cell> {
        self.expressions.binary(ty, operator, lhs, rhs)
    }

    /// An exactly representable literal in the element's own format.
    fn real_literal(&mut self, ty: SolveScalarType, value: f64) -> Cell {
        match ty {
            SolveScalarType::Real {
                format: SolveRealFormat::Binary32,
            } => self.expressions.real32((value as f32).to_bits()),
            _ => self.expressions.real(value.to_bits()),
        }
    }
}

/// `[i, j, ...] -> [j, i, ...]`, moving each trailing block whole.
fn transpose(source: &[Cell], rows: usize, columns: usize, trailing: usize) -> Option<Value> {
    let mut cells = source.to_vec();
    for i in 0..rows {
        for j in 0..columns {
            let (from, to) = ((i * columns + j) * trailing, (j * rows + i) * trailing);
            cells
                .get_mut(to..to + trailing)?
                .copy_from_slice(source.get(from..from + trailing)?);
        }
    }
    Some(cells)
}

/// Operands joined along `axis`: for each block of the leading axes, each
/// operand's slab in operand order.
fn concatenate(
    frame: &Frame<'_>,
    destination: SolveRegisterId,
    axis: usize,
    operands: &[SolveRegisterId],
) -> Option<Value> {
    let types = frame.body.register_types();
    let shape = types[destination.index()].dimensions();
    let inner: usize = shape.get(axis + 1..)?.iter().map(|&e| e as usize).product();
    let outer: usize = shape.get(..axis)?.iter().map(|&e| e as usize).product();
    let count = types[destination.index()].scalar_count() as usize;
    let mut cells = Vec::with_capacity(count);
    for block in 0..outer {
        for operand in operands {
            let dimensions = types[operand.index()].dimensions();
            let width = dimensions.get(axis).map_or(1, |&e| e as usize) * inner;
            let values = frame.value(*operand)?;
            cells.extend_from_slice(values.get(block * width..(block + 1) * width)?);
        }
    }
    (cells.len() == count).then_some(cells)
}

/// A `size` x `size` row-major matrix holding `diagonal(i)` at `[i, i]` and
/// `zero` elsewhere.
fn square(size: usize, zero: Cell, diagonal: impl Fn(usize) -> Cell) -> Value {
    let mut cells = vec![zero; size * size];
    for i in 0..size {
        cells[i * size + i] = diagonal(i);
    }
    cells
}
