//! Shape rules shared by the phases that compute expression dimensions.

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
