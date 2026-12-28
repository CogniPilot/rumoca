//! Encode one real numeric matrix as a complete MAT v4 file.

use super::level4::LEVEL4_HEADER_LEN;

/// A matrix cannot be represented by the MAT v4 writer.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MatEncodeError {
    InvalidName,
    ShapeMismatch,
    TooLarge,
}

impl std::fmt::Display for MatEncodeError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(match self {
            Self::InvalidName => "MAT variable names must be nonempty and contain no NUL",
            Self::ShapeMismatch => "MAT values do not match the requested matrix dimensions",
            Self::TooLarge => "matrix exceeds the MAT v4 file size or dimension limits",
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
    if name.is_empty() || name.as_bytes().contains(&0) {
        return Err(MatEncodeError::InvalidName);
    }
    if rows.checked_mul(cols) != Some(row_major.len()) {
        return Err(MatEncodeError::ShapeMismatch);
    }
    let too_large = |_| MatEncodeError::TooLarge;
    let rows_word = i32::try_from(rows).map_err(too_large)?;
    let cols_word = i32::try_from(cols).map_err(too_large)?;
    let name_len = name.len().checked_add(1).ok_or(MatEncodeError::TooLarge)?;
    let name_word = i32::try_from(name_len).map_err(too_large)?;
    let size = row_major
        .len()
        .checked_mul(size_of::<f64>())
        .and_then(|values| values.checked_add(name_len))
        .and_then(|payload| payload.checked_add(LEVEL4_HEADER_LEN))
        .ok_or(MatEncodeError::TooLarge)?;
    let mut bytes = Vec::new();
    bytes
        .try_reserve_exact(size)
        .map_err(|_| MatEncodeError::TooLarge)?;
    // MOPT = 0 encodes a little-endian, full real matrix of doubles.
    for word in [0, rows_word, cols_word, 0, name_word] {
        bytes.extend_from_slice(&word.to_le_bytes());
    }
    bytes.extend_from_slice(name.as_bytes());
    bytes.push(0);
    if !row_major.is_empty() {
        for col in 0..cols {
            for value in row_major.iter().skip(col).step_by(cols) {
                bytes.extend_from_slice(&value.to_le_bytes());
            }
        }
    }
    Ok(bytes)
}
