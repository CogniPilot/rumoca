//! Check the ordered two-column dense Cholesky factorization.

use rumoca_ir_solve::{
    SolveBinaryOperator as Binary, SolveCompareOperator as Compare, SolveOperation,
    SolvePureCallOutputKind, SolvePureCallOwnerId, SolvePureCallTable, SolveRealFormat,
    SolveScalarType,
};
use serde::Serialize;

use super::expression::{Cell, Expressions, Value};
use super::trace::MAX_TRACE_CELLS;
use super::{PackedSubstitutionRefusal as Refusal, Trace};

const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary64,
};

/// The extent of a checked Binary64 two-column Cholesky factorization.
#[derive(Debug, Serialize)]
pub struct PanelCholeskyFactor {
    rows: usize,
}

impl PanelCholeskyFactor {
    pub fn prove(table: &SolvePureCallTable, owner: SolvePureCallOwnerId) -> Result<Self, Refusal> {
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let [matrix, floor] = definition.inputs() else {
            return Err(Refusal::Interface);
        };
        let [rows, columns] = matrix.dimensions() else {
            return Err(Refusal::Interface);
        };
        let cells = matrix.scalar_count() as usize;
        let [factor, rank, assertions @ ..] = definition.outputs() else {
            return Err(Refusal::Interface);
        };
        if rows != columns
            || *rows < 12
            || cells > MAX_TRACE_CELLS
            || matrix.element_type() != REAL
            || !floor.dimensions().is_empty()
            || floor.element_type() != REAL
            || factor.kind() != SolvePureCallOutputKind::Result
            || factor.value_type() != matrix
            || rank.kind() != SolvePureCallOutputKind::Result
            || !rank.value_type().dimensions().is_empty()
            || !matches!(
                rank.value_type().element_type(),
                SolveScalarType::Integer(_)
            )
            || assertions
                .iter()
                .any(|output| output.kind() != SolvePureCallOutputKind::AssertionPredicate)
            || !definition
                .body()
                .operations()
                .iter()
                .any(|operation| matches!(operation.operation(), SolveOperation::Fold { .. }))
            || !definition.body().assigned_state_types().is_empty()
            || definition.body().runtime_tensor_count() != 0
        {
            return Err(Refusal::Interface);
        }
        let rows = *rows as usize;
        let mut trace = Trace::new(table, 12_000_000);
        trace.expressions.keep_arithmetic_guards();
        let matrix = trace.expressions.real_inputs(0, cells);
        let floor = trace.expressions.real_inputs(1, 1)[0];
        let integer = rank.value_type().element_type();
        let expected = Factor::new(&mut trace.expressions, rows, floor, integer)
            .run(matrix.clone())
            .ok_or(Refusal::Result)?;
        let actual = trace
            .owner(owner, vec![matrix, vec![floor]], Vec::new())
            .ok_or(Refusal::Trace {
                operation: trace.first_refusal,
            })?;
        let [factor, rank, checks @ ..] = actual.values.as_slice() else {
            return Err(Refusal::Result);
        };
        if factor != &expected.0
            || rank.as_slice() != [expected.1]
            || assertions.len() != checks.len()
            || checks.iter().any(|check| {
                check.len() != 1 || trace.expressions.known_bool(check[0]) != Some(true)
            })
        {
            return Err(Refusal::Result);
        }
        Ok(Self { rows })
    }
}

struct Factor<'a> {
    arena: &'a mut Expressions,
    rows: usize,
    floor: Cell,
    integer: SolveScalarType,
    zero: Cell,
    one: Cell,
}

impl<'a> Factor<'a> {
    fn new(arena: &'a mut Expressions, rows: usize, floor: Cell, integer: SolveScalarType) -> Self {
        let zero = arena.real(0);
        let one = arena.real(1.0_f64.to_bits());
        Self {
            arena,
            rows,
            floor,
            integer,
            zero,
            one,
        }
    }

    fn run(&mut self, mut matrix: Value) -> Option<(Value, Cell)> {
        let mut rank = self.arena.integer(self.rows.try_into().ok()?);
        for column in (0..self.rows - 1).step_by(2) {
            (matrix, rank) = self.panel(&matrix, column, rank)?;
        }
        if self.rows % 2 == 1 {
            let deficient = self.single_column(&mut matrix, self.rows - 1)?;
            rank = self.subtract_rank(rank, deficient)?;
        }
        Some((matrix, rank))
    }

    fn panel(&mut self, values: &[Cell], column: usize, rank: Cell) -> Option<(Value, Cell)> {
        let next = column + 1;
        let length = self.rows;
        let row0 = &values[column * length..][..length];
        let row1 = &values[next * length..][..length];
        let dot0 = self.panel_dot(row0, row0, column, None)?;
        let pivot0 = self.real(Binary::Subtract, row0[column], dot0)?;
        let good0 = self.accepted(pivot0)?;
        let diagonal0 = self.arena.sqrt(pivot0);
        let inverse0 = self.real(Binary::Divide, self.one, diagonal0)?;
        let cross = self.panel_dot(row1, row0, column, None)?;
        let reduced = self.real(Binary::Subtract, row1[column], cross)?;
        let coupling = self.real(Binary::Multiply, reduced, inverse0)?;
        let square = self.real(Binary::Multiply, coupling, coupling)?;
        let dot1 = self.panel_dot(row1, row1, column, Some(square))?;
        let pivot1 = self.real(Binary::Subtract, row1[next], dot1)?;
        let selected_pivot = self.arena.select(good0, pivot1, pivot0)?;
        let good = self.accepted(selected_pivot)?;

        let diagonal1 = self.arena.sqrt(selected_pivot);
        let mut full = values.to_vec();
        full[column * length + column] = diagonal0;
        full[next * length + column] = coupling;
        full[next * length + next] = diagonal1;
        self.update_panel(&mut full, column, [inverse0, coupling, diagonal1])?;

        let mut fallback = values.to_vec();
        let loss0 = self.single_column(&mut fallback, column)?;
        let loss1 = self.single_column(&mut fallback, next)?;
        let first_rank = self.subtract_rank(rank, loss0)?;
        let fallback_rank = self.subtract_rank(first_rank, loss1)?;
        let selected_rank = self.arena.select(good, rank, fallback_rank)?;
        let selected_matrix = self.arena.select_value(good, full, fallback)?;
        Some((selected_matrix, selected_rank))
    }

    fn update_panel(
        &mut self,
        matrix: &mut [Cell],
        column: usize,
        diagonal: [Cell; 3],
    ) -> Option<()> {
        let [inverse0, coupling, diagonal1] = diagonal;
        let inverse1 = self.real(Binary::Divide, self.one, diagonal1)?;
        let next = column + 1;
        let length = self.rows;
        for row in next + 1..length {
            let values = &matrix[row * length..][..length];
            let row0 = &matrix[column * length..][..length];
            let row1 = &matrix[next * length..][..length];
            let left = if column == 0 {
                values[column]
            } else {
                let dot = self.panel_dot(values, row0, column, None)?;
                self.real(Binary::Subtract, values[column], dot)?
            };
            let update0 = self.real(Binary::Multiply, left, inverse0)?;
            let entry = self.real(Binary::Multiply, update0, coupling)?;
            let dot1 = self.panel_dot(values, row1, column, Some(entry))?;
            let right = self.real(Binary::Subtract, values[next], dot1)?;
            let update1 = self.real(Binary::Multiply, right, inverse1)?;
            matrix[row * length + column] = update0;
            matrix[row * length + next] = update1;
        }
        Some(())
    }

    fn single_column(&mut self, matrix: &mut [Cell], column: usize) -> Option<Cell> {
        let length = self.rows;
        let basis = &matrix[column * length..][..length];
        let pivot = if column == 0 {
            basis[column]
        } else {
            let dot = self.dot(basis, basis, column)?;
            self.real(Binary::Subtract, basis[column], dot)?
        };
        let good = self.accepted(pivot)?;
        let zero = self.arena.integer(0);
        let one = self.arena.integer(1);
        let deficient = self.arena.select(good, zero, one)?;
        let selected = self.arena.select(good, pivot, self.floor)?;
        let diagonal = self.arena.sqrt(selected);
        let quotient = self.real(Binary::Divide, self.one, diagonal)?;
        let inverse = self.arena.select(good, quotient, self.zero)?;
        matrix[column * length + column] = diagonal;
        for row in column + 1..length {
            let basis = &matrix[column * length..][..length];
            let entries = &matrix[row * length..][..length];
            let mut value = entries[column];
            if column != 0 {
                let dot = self.dot(entries, basis, column)?;
                value = self.real(Binary::Subtract, value, dot)?;
            }
            let update = self.real(Binary::Multiply, value, inverse)?;
            matrix[row * length + column] = self.arena.select(good, update, self.zero)?;
        }
        Some(deficient)
    }

    fn panel_dot(
        &mut self,
        a: &[Cell],
        b: &[Cell],
        column: usize,
        entry: Option<Cell>,
    ) -> Option<Cell> {
        let prefix = column & !3;
        let dot = self.dot(a, b, prefix)?;
        if column == prefix {
            return match entry {
                Some(entry) => self.real(Binary::Add, dot, entry),
                None => Some(dot),
            };
        }
        let a0 = self.real(Binary::Multiply, a[prefix], b[prefix])?;
        let a1 = self.real(Binary::Multiply, a[prefix + 1], b[prefix + 1])?;
        let pair = self.real(Binary::Add, a0, a1)?;
        let tail = match entry {
            Some(entry) => self.real(Binary::Add, pair, entry)?,
            None => pair,
        };
        self.real(Binary::Add, dot, tail)
    }

    fn dot(&mut self, a: &[Cell], b: &[Cell], count: usize) -> Option<Cell> {
        let prefix = count & !3;
        let mut lanes = [self.zero; 4];
        for column in 0..prefix {
            let product = self.real(Binary::Multiply, a[column], b[column])?;
            let lane = &mut lanes[column % 4];
            *lane = if column < 4 {
                product
            } else {
                self.real(Binary::Add, *lane, product)?
            };
        }
        let left = self.real(Binary::Add, lanes[0], lanes[2])?;
        let right = self.real(Binary::Add, lanes[1], lanes[3])?;
        let grouped = self.real(Binary::Add, left, right)?;
        if prefix == count {
            return Some(grouped);
        }
        let mut tail = self.real(Binary::Multiply, a[prefix], b[prefix])?;
        for column in prefix + 1..count {
            let product = self.real(Binary::Multiply, a[column], b[column])?;
            tail = self.real(Binary::Add, tail, product)?;
        }
        self.real(Binary::Add, grouped, tail)
    }

    fn accepted(&mut self, pivot: Cell) -> Option<Cell> {
        self.arena
            .compare(REAL, Compare::GreaterEqual, pivot, self.floor)
    }

    fn real(&mut self, operator: Binary, lhs: Cell, rhs: Cell) -> Option<Cell> {
        self.arena.real_binary(operator, lhs, rhs)
    }

    fn subtract_rank(&mut self, rank: Cell, deficient: Cell) -> Option<Cell> {
        self.arena
            .binary(self.integer, Binary::Subtract, rank, deficient)
    }
}
