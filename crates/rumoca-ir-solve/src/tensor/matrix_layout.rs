//! Compact storage and output placement for a single primal matrix node.
use super::*;
use std::ops::Range;

#[derive(Debug, thiserror::Error)]
#[error("{detail} at {span:?}")]
pub struct MatrixLayoutError {
    detail: &'static str,
    pub span: Option<Span>,
}

#[derive(Debug, Serialize)]
pub struct InputMatrix {
    input: TensorInputKind,
    offset: usize,
    transposed: bool,
    rows: usize,
    columns: usize,
    outer: usize,
    inner: usize,
    count: usize,
}

impl InputMatrix {
    fn checked(view: MatrixInputView, rows: usize, columns: usize) -> Option<Self> {
        let count = rows.checked_mul(columns)?;
        view.offset.checked_add(count)?;
        let (outer, inner) = if view.transposed {
            (columns, rows)
        } else {
            (rows, columns)
        };
        Some(Self {
            input: view.input,
            offset: view.offset,
            transposed: view.transposed,
            rows,
            columns,
            outer,
            inner,
            count,
        })
    }
}

#[derive(Debug)]
pub struct RegisterMatrix {
    run: Range<usize>,
    columns: usize,
}

impl RegisterMatrix {
    fn checked(start: Reg, rows: usize, columns: usize) -> Option<Self> {
        Some(Self {
            run: matrix_pullback::register_run(start, rows, columns)?,
            columns,
        })
    }
    pub fn registers(&self) -> Range<usize> {
        self.run.clone()
    }
    pub fn cell(&self, slot: usize) -> Option<(usize, usize, usize)> {
        (slot < self.run.len()).then(|| {
            (
                slot / self.columns,
                slot % self.columns,
                self.run.start + slot,
            )
        })
    }
}

#[derive(Debug)]
pub struct SparseProduct {
    offsets: Box<[u32]>,
    indices: Box<[u32]>,
    lhs: RegisterMatrix,
    rhs: RegisterMatrix,
    output: Range<usize>,
}

#[derive(Serialize)]
pub struct ProductCell {
    row: usize,
    col: usize,
    output: usize,
    products: Vec<(usize, usize)>,
}

impl SparseProduct {
    pub fn nonzeros(&self) -> usize {
        self.indices.len()
    }
    pub fn cell(&self, slot: usize) -> Option<ProductCell> {
        if slot >= self.output.len() {
            return None;
        }
        let row = slot / self.rhs.columns;
        let col = slot % self.rhs.columns;
        let range = self.offsets[row] as usize..self.offsets[row + 1] as usize;
        let products = self.indices[range]
            .iter()
            .map(|&k| {
                (
                    self.lhs.run.start + row * self.lhs.columns + k as usize,
                    self.rhs.run.start + k as usize * self.rhs.columns + col,
                )
            })
            .collect();
        Some(ProductCell {
            row,
            col,
            output: self.output.start + slot,
            products,
        })
    }
}

#[derive(Debug)]
pub enum MatrixStorage {
    Borrowed([InputMatrix; 2]),
    Registers([RegisterMatrix; 2]),
    Diagonal(DiagonalProduct),
    Sparse(SparseProduct),
    LinearSystem([RegisterMatrix; 2]),
}

#[derive(Debug)]
pub struct DiagonalProduct {
    lhs: RegisterMatrix,
    rhs: RegisterMatrix,
    output: Range<usize>,
}

impl DiagonalProduct {
    pub fn cell(&self, slot: usize) -> Option<(usize, usize, usize)> {
        (slot < self.output.len()).then(|| {
            (
                self.lhs.run.start + slot * (self.lhs.columns + 1),
                self.rhs.run.start + slot,
                self.output.start + slot,
            )
        })
    }
}

#[derive(Debug)]
pub struct MatrixLayout {
    shape: MatrixProductShape,
    output: Range<usize>,
    storage: MatrixStorage,
    maximum: usize,
}

impl MatrixLayout {
    pub fn shape(&self) -> MatrixProductShape {
        self.shape
    }
    pub fn output(&self) -> Range<usize> {
        self.output.clone()
    }
    pub fn into_storage(self) -> MatrixStorage {
        self.storage
    }
    pub fn maximum_index(&self) -> usize {
        self.maximum
    }
}

impl ComputeNode {
    /// Derive operand addressing from this node's own setup and structural pattern.
    pub fn matrix_layout(&self, offset: usize) -> Result<MatrixLayout, MatrixLayoutError> {
        let (shape, left, right, span, pattern) = match *self {
            Self::MatMul {
                m,
                k,
                n,
                lhs_start,
                rhs_start,
                span,
                ref lhs_pattern,
                ..
            } => (
                MatrixProductShape {
                    rows: m,
                    inner: k,
                    columns: n,
                    lanes: 1,
                },
                lhs_start,
                rhs_start,
                span,
                Some(lhs_pattern),
            ),
            Self::LinSolve {
                n,
                matrix_start,
                rhs_start,
                span,
                ..
            } => (
                MatrixProductShape {
                    rows: n,
                    inner: n,
                    columns: 1,
                    lanes: 1,
                },
                matrix_start,
                rhs_start,
                span,
                None,
            ),
            _ => {
                return Err(MatrixLayoutError {
                    detail: "expected a matrix node",
                    span: None,
                });
            }
        };
        let end =
            advance_compute_output_cursor("matrix layout", 0, self, offset).map_err(|_| {
                MatrixLayoutError {
                    detail: "matrix output placement overflows host index range",
                    span: Some(span),
                }
            })?;
        let output = offset..end;
        let fail = |detail| MatrixLayoutError {
            detail,
            span: Some(span),
        };
        let MatrixProductShape {
            rows: m,
            inner: k,
            columns: n,
            ..
        } = shape;
        let mut maximum = output.end.max(k);
        let lhs = RegisterMatrix::checked(left, m, k).ok_or_else(|| {
            fail(if pattern.is_some() {
                "MatMul lhs register range overflow"
            } else {
                "LinSolve matrix element count overflows host index range"
            })
        })?;
        let rhs = RegisterMatrix::checked(right, k, n)
            .ok_or_else(|| fail("matrix rhs register range overflow"))?;
        let storage = self.matrix_storage(pattern, [lhs, rhs], &output, shape, span)?;
        if let MatrixStorage::Borrowed([a, b]) = &storage {
            maximum = maximum.max(a.offset + a.count).max(b.offset + b.count);
        }
        Ok(MatrixLayout {
            shape,
            output,
            storage,
            maximum,
        })
    }

    fn matrix_storage(
        &self,
        pattern: Option<&StructuralPattern>,
        [lhs, rhs]: [RegisterMatrix; 2],
        output: &Range<usize>,
        shape: MatrixProductShape,
        span: Span,
    ) -> Result<MatrixStorage, MatrixLayoutError> {
        let fail = |detail| MatrixLayoutError {
            detail,
            span: Some(span),
        };
        let MatrixProductShape {
            rows: m,
            inner: k,
            columns: n,
            ..
        } = shape;
        Ok(match pattern.map(StructuralPattern::view) {
            None => MatrixStorage::LinearSystem([lhs, rhs]),
            Some(StructuralPatternView::Diagonal) if n == 1 && m == k => {
                MatrixStorage::Diagonal(DiagonalProduct {
                    lhs,
                    rhs,
                    output: output.clone(),
                })
            }
            Some(StructuralPatternView::Csr {
                row_offsets,
                column_indices,
            }) => {
                if row_offsets.len().checked_sub(1) != Some(m)
                    || column_indices.iter().any(|&i| i as usize >= k)
                {
                    return Err(fail("MatMul nonzero outside operand shape"));
                }
                MatrixStorage::Sparse(SparseProduct {
                    offsets: row_offsets.into(),
                    indices: column_indices.into(),
                    lhs,
                    rhs,
                    output: output.clone(),
                })
            }
            _ => {
                if let Some([a, b]) = self.matrix_input_views() {
                    let a = InputMatrix::checked(a, m, k)
                        .ok_or_else(|| fail("MatMul borrowed lhs overflow"))?;
                    let b = InputMatrix::checked(b, k, n)
                        .ok_or_else(|| fail("MatMul borrowed rhs overflow"))?;

                    MatrixStorage::Borrowed([a, b])
                } else {
                    MatrixStorage::Registers([lhs, rhs])
                }
            }
        })
    }
}
