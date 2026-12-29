//! Shared dense elimination for source initialization and executable evaluation.

// SPEC_0021: Exception - generated loops preserve the Modelica control flow.
#[allow(clippy::excessive_nesting)]
#[rustfmt::skip]
mod augmented;

#[derive(Debug)]
pub enum LinearSolveAllocationError {
    Shape { size: usize },
    Capacity { size: usize },
}

impl std::fmt::Display for LinearSolveAllocationError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Shape { size } => write!(
                f,
                "linear solve augmented matrix shape for size {size} overflows"
            ),
            Self::Capacity { size } => {
                write!(f, "linear solve augmented matrix capacity {size} overflows")
            }
        }
    }
}

impl std::error::Error for LinearSolveAllocationError {}

/// Dense augmented `[A | b]` matrix used by the scalar Gaussian-elimination
/// linear solve.
pub struct AugmentedMatrix {
    values: Vec<f64>,
    n: usize,
}

impl AugmentedMatrix {
    pub fn zeroed(n: usize) -> Result<Self, LinearSolveAllocationError> {
        let len = checked_augmented_matrix_len(n)?;
        let mut values = Vec::new();
        values
            .try_reserve_exact(len)
            .map_err(|_| LinearSolveAllocationError::Capacity { size: len })?;
        values.resize(len, 0.0);
        Ok(Self { values, n })
    }

    fn index(&self, row: usize, col: usize) -> usize {
        row * self.stride() + col
    }

    fn stride(&self) -> usize {
        self.n + 1
    }

    pub fn get(&self, row: usize, col: usize) -> f64 {
        self.values[self.index(row, col)]
    }

    pub fn set(&mut self, row: usize, col: usize, value: f64) {
        let index = self.index(row, col);
        self.values[index] = value;
    }

    pub fn solution_component(&self, component: usize) -> f64 {
        self.get(component, self.n)
    }
}

/// Each stored row is a column of the Modelica transposed augmented system.
/// Only a successful reduction leaves a usable solution.
pub fn gaussian_eliminate(matrix: &mut AugmentedMatrix) -> Option<()> {
    let shape = (matrix.stride(), matrix.n);
    augmented::array_reduce_augmented(shape, &mut matrix.values)?.then_some(())
}

fn checked_augmented_matrix_len(n: usize) -> Result<usize, LinearSolveAllocationError> {
    n.checked_add(1)
        .and_then(|stride| n.checked_mul(stride))
        .ok_or(LinearSolveAllocationError::Shape { size: n })
}
