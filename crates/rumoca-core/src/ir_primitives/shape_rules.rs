//! Shape rules shared by the phases that compute expression dimensions.

/// A declared tensor axis, independent of the value that supplies its length.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ExtentConstraint {
    Fixed(u32),
    Flexible,
}

impl ExtentConstraint {
    /// Both declarations can describe the same concrete axis length.
    pub fn is_compatible_with(self, other: Self) -> bool {
        match (self, other) {
            (Self::Fixed(left), Self::Fixed(right)) => left == right,
            _ => true,
        }
    }

    fn check(self, actual: u32, axis: usize) -> Result<(), ExtentError> {
        match self {
            Self::Fixed(expected) if !self.accepts(actual) => {
                Err(ExtentError::FixedExtentMismatch {
                    axis,
                    expected,
                    actual,
                })
            }
            _ => Ok(()),
        }
    }

    pub const fn accepts(self, length: u32) -> bool {
        match self {
            Self::Fixed(fixed) => fixed == length,
            Self::Flexible => true,
        }
    }
}

/// Whether two ranked declarations have any common concrete shape.
pub fn compatible_extent_constraints(
    left: &[ExtentConstraint],
    right: &[ExtentConstraint],
) -> bool {
    left.len() == right.len()
        && left
            .iter()
            .zip(right)
            .all(|(&left, &right)| left.is_compatible_with(right))
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExtentError {
    RankMismatch {
        expected: usize,
        actual: usize,
    },
    InvalidExtent {
        axis: usize,
        value: i64,
    },
    FixedExtentMismatch {
        axis: usize,
        expected: u32,
        actual: u32,
    },
    ElementCountOverflow,
}

impl std::fmt::Display for ExtentError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::RankMismatch { expected, actual } => {
                write!(
                    f,
                    "declared rank {expected} does not match value rank {actual}"
                )
            }
            Self::InvalidExtent { axis, value } => {
                write!(
                    f,
                    "axis {axis} extent {value} is outside the tensor shape domain"
                )
            }
            Self::FixedExtentMismatch {
                axis,
                expected,
                actual,
            } => {
                write!(
                    f,
                    "axis {axis} requires extent {expected} but the value has {actual}"
                )
            }
            Self::ElementCountOverflow => {
                f.write_str("tensor element count exceeds the shape domain")
            }
        }
    }
}

impl std::error::Error for ExtentError {}

/// Concrete lengths and element count for one value. A zero-length axis
/// produces an empty payload, even if the other extents are large.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CheckedExtents {
    dimensions: Box<[u32]>,
    element_count: usize,
}

impl CheckedExtents {
    pub fn new(dimensions: Box<[u32]>) -> Result<Self, ExtentError> {
        let element_count = checked_extent_count(&dimensions)?;
        Ok(Self {
            dimensions,
            element_count,
        })
    }

    /// Recover the dimensions of materialized array elements in row-major
    /// order. Each tuple contains the one-based indices of one occurrence.
    /// Empty inputs supply no shape. Distinct, positive tuples inside the
    /// bounding box cover it exactly when their count equals its volume.
    pub fn from_dense_indices<'a>(mut indices: impl Iterator<Item = &'a [i64]>) -> Option<Self> {
        let mut previous = indices.next()?;
        if previous.is_empty() || previous.iter().any(|&index| index != 1) {
            return None;
        }
        let mut count = 1usize;
        let mut dimensions = vec![1u32; previous.len()];
        for point in indices {
            if point.len() != dimensions.len() || point <= previous {
                return None;
            }
            count = count.checked_add(1)?;
            for (extent, &index) in dimensions.iter_mut().zip(point) {
                let index = u32::try_from(index).ok().filter(|index| *index != 0)?;
                *extent = (*extent).max(index);
            }
            previous = point;
        }
        let shape = Self::new(dimensions.into_boxed_slice()).ok()?;
        (shape.element_count == count).then_some(shape)
    }

    pub fn bind(constraints: &[ExtentConstraint], lengths: &[i64]) -> Result<Self, ExtentError> {
        if constraints.len() != lengths.len() {
            return Err(ExtentError::RankMismatch {
                expected: constraints.len(),
                actual: lengths.len(),
            });
        }
        let dimensions = constraints
            .iter()
            .copied()
            .zip(lengths.iter().copied())
            .enumerate()
            .map(|(axis, (constraint, value))| {
                let axis = axis + 1;
                let actual =
                    u32::try_from(value).map_err(|_| ExtentError::InvalidExtent { axis, value })?;
                constraint.check(actual, axis)?;
                Ok(actual)
            })
            .collect::<Result<Box<[_]>, _>>()?;
        Self::new(dimensions)
    }

    /// Check a concrete shape against the declaration receiving its payload.
    pub fn check_constraints(&self, constraints: &[ExtentConstraint]) -> Result<(), ExtentError> {
        if constraints.len() != self.dimensions.len() {
            return Err(ExtentError::RankMismatch {
                expected: constraints.len(),
                actual: self.dimensions.len(),
            });
        }
        for (axis, (&constraint, &actual)) in constraints.iter().zip(&self.dimensions).enumerate() {
            constraint.check(actual, axis + 1)?;
        }
        Ok(())
    }

    pub fn dimensions(&self) -> &[u32] {
        &self.dimensions
    }

    pub const fn element_count(&self) -> usize {
        self.element_count
    }

    pub fn into_dimensions(self) -> Box<[u32]> {
        self.dimensions
    }
}

/// Count scalar elements without allocating geometry or payload storage.
pub fn checked_extent_count(dimensions: &[u32]) -> Result<usize, ExtentError> {
    if dimensions.contains(&0) {
        return Ok(0);
    }
    dimensions.iter().try_fold(1usize, |count, extent| {
        count
            .checked_mul(*extent as usize)
            .ok_or(ExtentError::ElementCountOverflow)
    })
}

/// Dimensions of `lhs * rhs` (MLS §10.6.4): a scalar scales the other operand,
/// the product of two vectors is a scalar, and in a product with a matrix the
/// inner extents agree. `None` for any other pair of shapes.
pub fn multiplication_dimensions<T: Copy + PartialEq>(lhs: &[T], rhs: &[T]) -> Option<Vec<T>> {
    match (lhs, rhs) {
        ([], other) | (other, []) => Some(other.to_vec()),
        ([left], [right]) if left == right => Some(Vec::new()),
        ([rows, inner], [right]) if inner == right => Some(vec![*rows]),
        ([left], [inner, columns]) if left == inner => Some(vec![*columns]),
        ([rows, inner], [right, columns]) if inner == right => Some(vec![*rows, *columns]),
        _ => None,
    }
}

/// The rank an operator that pairs entries produces.
///
/// A rank-zero operand is spread over the other, and two operands of equal
/// rank pair entry by entry; anything else is a shape this rule does not
/// state.
pub fn paired_rank(left: usize, right: usize) -> Option<usize> {
    match (left, right) {
        (0, other) | (other, 0) => Some(other),
        (left, right) if left == right => Some(left),
        _ => None,
    }
}

/// The rank an arithmetic operator produces at two operand ranks, or [`None`]
/// where Modelica does not define the operator at that pair of shapes.
///
/// `+` and `-` pair equal dimensions and only those (MLS 10.6.3); their
/// elementwise forms, and `.*` and `./`, also spread a rank-0 operand over the
/// other (MLS 10.6.5); `*` is the matrix, matrix-vector and scalar product;
/// `/` divides by a rank-0 value (MLS 10.6.7). Every other spelling, the
/// relational and logical operators among them, carries no rule here.
pub fn arithmetic_rank(op: &crate::OpBinary, left: usize, right: usize) -> Option<usize> {
    use crate::OpBinary as Op;
    match op {
        Op::Add | Op::Sub => (left == right).then_some(left),
        Op::AddElem | Op::SubElem | Op::MulElem | Op::DivElem => paired_rank(left, right),
        // Unit markers represent axes. Their extents are checked separately.
        Op::Mul => {
            multiplication_dimensions(&vec![(); left], &vec![(); right]).map(|axes| axes.len())
        }
        Op::Div => (right == 0).then_some(left),
        _ => None,
    }
}
impl crate::ArrayConstructor {
    /// Rank before extents are known. Brackets promote every operand to
    /// at least two dimensions, while braces introduce one outer dimension.
    pub fn checked_rank(self, ranks: impl IntoIterator<Item = usize>) -> Option<usize> {
        let mut ranks = ranks.into_iter();
        if self.concatenation_axis().is_some() {
            return Some(ranks.max()?.max(2));
        }
        let Some(first) = ranks.next() else {
            return Some(1);
        };
        ranks.all(|rank| rank == first).then_some(first + 1)
    }
}

/// Rank of the numeric builtins shared by expression shape inference and
/// tangent propagation. The caller owns name resolution and argument types.
pub fn numeric_builtin_rank<T>(
    name: &str,
    args: &[T],
    rank: &dyn Fn(&T) -> Option<usize>,
) -> Option<usize> {
    match name {
        "sin" | "cos" | "tan" | "exp" | "log" | "log10" | "sqrt" | "asin" | "acos" | "atan"
        | "sinh" | "cosh" | "tanh" | "abs" => rank(args.first()?),
        "atan2" => paired_rank(rank(args.first()?)?, rank(args.get(1)?)?),
        "sum" => (rank(args.first()?)? >= 1).then_some(0),
        "transpose" => {
            let held = rank(args.first()?)?;
            (held >= 2).then_some(held)
        }
        "diagonal" => (rank(args.first()?)? == 1).then_some(2),
        "outerProduct" => vector_pair(args, rank).then_some(2),
        "cross" => vector_pair(args, rank).then_some(1),
        "identity" => Some(2),
        "zeros" | "ones" => Some(args.len()),
        "fill" => Some(rank(args.first()?)? + args.len().checked_sub(1)?),
        "cat" => {
            let held = rank(args.get(1)?)?;
            (held >= 1 && args[1..].iter().all(|value| rank(value) == Some(held))).then_some(held)
        }
        _ => None,
    }
}

/// Whether a two-argument call was given two rank-1 operands.
fn vector_pair<T>(args: &[T], rank: &dyn Fn(&T) -> Option<usize>) -> bool {
    let [left, right] = args else {
        return false;
    };
    rank(left) == Some(1) && rank(right) == Some(1)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dense_indices_require_exact_coverage_in_element_order() {
        let shape = |points: &[&[i64]]| CheckedExtents::from_dense_indices(points.iter().copied());
        assert_eq!(
            shape(&[&[1, 1], &[1, 2], &[2, 1], &[2, 2]])
                .unwrap()
                .dimensions(),
            &[2, 2]
        );
        assert_eq!(shape(&[&[1, 1, 1]]).unwrap().dimensions(), &[1, 1, 1]);
        assert!(shape(&[]).is_none());
        assert!(shape(&[&[]]).is_none());
        assert!(shape(&[&[0], &[2]]).is_none());
        assert!(shape(&[&[-1], &[2]]).is_none());
        assert!(shape(&[&[2], &[1]]).is_none());
        assert!(shape(&[&[1], &[1]]).is_none());
        assert!(shape(&[&[1], &[2, 1]]).is_none());
        assert!(shape(&[&[1, 1], &[1, 2], &[2, 2]]).is_none());
        assert!(shape(&[&[1], &[i64::MAX]]).is_none());
        assert!(shape(&[&[1; 3], &[i64::from(u32::MAX); 3]]).is_none());
    }

    #[test]
    fn flexible_axis_binds_each_values_extents() {
        let axes = [ExtentConstraint::Flexible, ExtentConstraint::Fixed(3)];
        for length in [0, 2, 3] {
            let shape = CheckedExtents::bind(&axes, &[length, 3]).unwrap();
            assert_eq!(shape.dimensions(), &[length as u32, 3]);
            assert_eq!(shape.element_count(), 3 * length as usize);
        }
    }

    #[test]
    fn extent_binding_refuses_rank_fixed_axis_and_domain_mismatches() {
        let axes = [ExtentConstraint::Flexible, ExtentConstraint::Fixed(3)];
        assert_eq!(
            CheckedExtents::bind(&axes, &[2]),
            Err(ExtentError::RankMismatch {
                expected: 2,
                actual: 1
            })
        );
        assert_eq!(
            CheckedExtents::bind(&axes, &[2, 4]),
            Err(ExtentError::FixedExtentMismatch {
                axis: 2,
                expected: 3,
                actual: 4
            })
        );
        for value in [-1, i64::from(u32::MAX) + 1] {
            assert_eq!(
                CheckedExtents::bind(&axes, &[value, 3]),
                Err(ExtentError::InvalidExtent { axis: 1, value })
            );
        }
    }

    #[test]
    fn extent_count_cannot_overflow_and_zero_is_order_independent() {
        assert_eq!(
            checked_extent_count(&[u32::MAX; 3]),
            Err(ExtentError::ElementCountOverflow)
        );
        assert_eq!(
            checked_extent_count(&[u32::MAX, u32::MAX, u32::MAX, 0]),
            Ok(0)
        );
    }
}
