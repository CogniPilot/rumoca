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

#[cfg(test)]
mod tests {
    use super::*;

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
