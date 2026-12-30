//! Encode one real numeric matrix as a complete MAT v4 file.

/// A matrix cannot be represented by the MAT writer.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MatEncodeError {
    InvalidName,
    ShapeMismatch,
    TooLarge,
    InvalidAppend,
}

impl std::fmt::Display for MatEncodeError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(match self {
            Self::InvalidName => "MAT variable names must be nonempty and contain no NUL",
            Self::ShapeMismatch => "MAT values do not match the requested matrix dimensions",
            Self::TooLarge => "matrix exceeds the MAT size or dimension limits",
            Self::InvalidAppend => "only a MAT v4 buffer can accept a v4 record",
        })
    }
}

impl std::error::Error for MatEncodeError {}

/// Encode row-major Real values in a named, little-endian MAT v4 matrix.
/// The caller owns destination selection and file creation.
pub fn encode_level4_matrix(
    name: &str,
    rows: usize,
    cols: usize,
    row_major: &[f64],
) -> Result<Vec<u8>, MatEncodeError> {
    super::buffer::element(name, rows, cols, row_major, true)
}
