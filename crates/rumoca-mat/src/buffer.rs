//! In-memory transport for Rumoca.IO.BinaryFrames. Modelica supplies the
//! format fields and checksum. The host copies native binary64 payloads.

use super::{frames, level4::LEVEL4_HEADER_LEN, level4_write::MatEncodeError};
use MatEncodeError::TooLarge;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MatVersion {
    V4,
    V6,
    V7,
}

/// A complete MAT file built from dense Real matrices. Only a v4 file has
/// a record index. Each entry holds a name and the size of its whole record.
#[derive(Clone, Debug, PartialEq)]
pub struct MatBuffer {
    bytes: Vec<u8>,
    records: Vec<(String, usize)>,
}

impl MatBuffer {
    pub fn encode(
        version: MatVersion,
        name: &str,
        rows: usize,
        cols: usize,
        row_major: &[f64],
    ) -> Result<Self, MatEncodeError> {
        let data = element(name, rows, cols, row_major, version == MatVersion::V4)?;
        if version == MatVersion::V4 {
            return Ok(Self {
                records: vec![(name.to_owned(), data.len())],
                bytes: data,
            });
        }
        let mut bytes = Vec::new();
        extend(&mut bytes, frames::array_level5_header())?;
        if version == MatVersion::V7 {
            compressed(&mut bytes, &data)?;
        } else {
            reserve(&mut bytes, data.len())?;
            bytes.extend_from_slice(&data);
        }
        Ok(Self {
            bytes,
            records: Vec::new(),
        })
    }

    /// Replace a same-named v4 record and preserve all other records in order.
    pub fn append_v4(
        &mut self,
        name: &str,
        rows: usize,
        cols: usize,
        row_major: &[f64],
    ) -> Result<(), MatEncodeError> {
        if self.records.is_empty() {
            return Err(MatEncodeError::InvalidAppend);
        }
        let record = element(name, rows, cols, row_major, true)?;
        let old = self.records.iter().position(|(key, _)| key == name);
        let removed = old.map_or(0, |i| self.records[i].1);
        reserve(&mut self.bytes, record.len().saturating_sub(removed))?;
        if let Some(i) = old {
            let start: usize = self.records[..i].iter().map(|(_, n)| n).sum();
            self.bytes.drain(start..start + removed);
            self.records.remove(i);
        }
        self.records.push((name.to_owned(), record.len()));
        self.bytes.extend_from_slice(&record);
        Ok(())
    }

    pub fn into_bytes(self) -> Vec<u8> {
        self.bytes
    }

    pub fn as_bytes(&self) -> &[u8] {
        &self.bytes
    }
}

fn reserve(bytes: &mut Vec<u8>, extra: usize) -> Result<(), MatEncodeError> {
    if bytes.len().saturating_add(extra) > i32::MAX as usize {
        return Err(TooLarge);
    }
    bytes.try_reserve_exact(extra).map_err(|_| TooLarge)
}

fn extend<const N: usize>(
    bytes: &mut Vec<u8>,
    fields: Option<[i64; N]>,
) -> Result<(), MatEncodeError> {
    for octet in fields.ok_or(TooLarge)? {
        bytes.push(u8::try_from(octet).map_err(|_| TooLarge)?);
    }
    Ok(())
}

pub(super) fn element(
    name: &str,
    rows: usize,
    cols: usize,
    row_major: &[f64],
    level4: bool,
) -> Result<Vec<u8>, MatEncodeError> {
    if name.is_empty() || name.as_bytes().contains(&0) {
        return Err(MatEncodeError::InvalidName);
    }
    if rows.checked_mul(cols) != Some(row_major.len()) {
        return Err(MatEncodeError::ShapeMismatch);
    }
    let dim = |n| i32::try_from(n).map(i64::from).map_err(|_| TooLarge);
    let (m, n) = (dim(rows)?, dim(cols)?);
    dim(name.len())?;
    let prefix = if level4 {
        LEVEL4_HEADER_LEN + name.len() + 1
    } else {
        56 + name.len().next_multiple_of(8)
    };
    let mut bytes = Vec::new();
    reserve(
        &mut bytes,
        prefix.checked_add(size_of_val(row_major)).ok_or(TooLarge)?,
    )?;
    let text: Vec<_> = name.bytes().map(i64::from).collect();
    let mut fields = vec![0; prefix];
    let frame = if level4 {
        frames::array_level4_prefix
    } else {
        frames::array_level5_prefix
    };
    frame(text.len(), &text, m, n, &mut fields).ok_or(TooLarge)?;
    for octet in fields {
        bytes.push(u8::try_from(octet).map_err(|_| TooLarge)?);
    }
    if !row_major.is_empty() {
        for col in 0..cols {
            for value in row_major.iter().skip(col).step_by(cols) {
                bytes.extend_from_slice(&value.to_le_bytes());
            }
        }
    }
    Ok(bytes)
}

fn compressed(bytes: &mut Vec<u8>, data: &[u8]) -> Result<(), MatEncodeError> {
    const BLOCK: usize = u16::MAX as usize;
    let blocks = data.chunks(BLOCK);
    let len = data.len() + 6 + 5 * blocks.len();
    reserve(bytes, 8 + len)?;
    extend(bytes, frames::array_compressed_tag(len as i64))?;
    extend(bytes, frames::array_zlib_header())?;
    let (mut a, mut b) = (1, 0);
    let mut octets = Vec::with_capacity(data.len().min(BLOCK));
    let count = blocks.len();
    for (index, chunk) in blocks.enumerate() {
        extend(
            bytes,
            frames::array_stored_block(chunk.len() as i64, index + 1 == count),
        )?;
        bytes.extend_from_slice(chunk);
        octets.clear();
        octets.extend(chunk.iter().copied().map(i64::from));
        (a, b) = frames::array_adler32(octets.len(), &octets, a, b).ok_or(TooLarge)?;
    }
    extend(bytes, frames::array_checksum(a, b))
}
