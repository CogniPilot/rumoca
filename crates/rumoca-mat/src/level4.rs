//! Read a named Level 4 variable one column at a time. The caller supplies
//! the byte source. A trajectory can be much larger than its working set.

use super::{Endian, MatError, MatMatrix};
use std::io::{self, Cursor, Read, Seek, SeekFrom};

#[derive(Debug)]
pub enum Error {
    Source(io::Error),
    Format(MatError),
}

impl From<io::Error> for Error {
    fn from(err: io::Error) -> Self {
        Self::Source(err)
    }
}

impl From<MatError> for Error {
    fn from(err: MatError) -> Self {
        Self::Format(err)
    }
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Source(err) => err.fmt(f),
            Self::Format(err) => write!(f, "invalid Level 4 MAT variable ({err:?})"),
        }
    }
}

impl std::error::Error for Error {}

/// One level 4 matrix header: `MOPT` type, extents, imaginary flag, and the
/// name length including its terminating NUL.
struct Level4Header {
    endian: Endian,
    precision: u32,
    kind: usize,
    rows: usize,
    cols: usize,
    complex: bool,
    name_len: usize,
}

pub(super) const LEVEL4_HEADER_LEN: usize = 20;

fn level4_header(bytes: &[u8]) -> Result<Level4Header, MatError> {
    let words = bytes.get(..LEVEL4_HEADER_LEN).ok_or(MatError::Malformed)?;
    // The `M` digit of `MOPT` names the byte order; a type read in the wrong
    // order is not a valid `MOPT` value.
    let endian = [Endian::Little, Endian::Big]
        .into_iter()
        .find(|endian| {
            endian
                .u32(words)
                .is_some_and(|mopt| mopt < 2000 && (mopt / 100) % 10 == 0)
        })
        .ok_or(MatError::Malformed)?;
    let word = |index: usize| {
        endian
            .u32(&words[index * 4..])
            .map(|value| value as usize)
            .ok_or(MatError::Malformed)
    };
    let mopt = word(0)?;
    let precision = (mopt / 10 % 10) as u32;
    if precision > 5 {
        return Err(MatError::Malformed);
    }
    Ok(Level4Header {
        endian,
        precision,
        kind: mopt % 10,
        rows: word(1)?,
        cols: word(2)?,
        complex: word(3)? != 0,
        name_len: word(4)?,
    })
}

impl Level4Header {
    fn width(&self) -> usize {
        [8, 4, 4, 2, 2, 1][self.precision as usize]
    }

    fn payload_bytes(&self) -> Result<usize, MatError> {
        self.rows
            .checked_mul(self.cols)
            .and_then(|n| n.checked_mul(self.width()))
            .and_then(|n| n.checked_mul(if self.complex { 2 } else { 1 }))
            .ok_or(MatError::Malformed)
    }

    fn real(&self, chunk: &[u8]) -> f64 {
        let endian = self.endian;
        match self.precision {
            0 => f64::from_le_bytes(endian.array(chunk)),
            1 => f64::from(f32::from_le_bytes(endian.array(chunk))),
            2 => f64::from(i32::from_le_bytes(endian.array(chunk))),
            3 => f64::from(i16::from_le_bytes(endian.array(chunk))),
            4 => f64::from(u16::from_le_bytes(endian.array(chunk))),
            _ => f64::from(chunk[0]),
        }
    }
}

/// A named matrix whose full payload fits within the source. Both the
/// ordinary MAT reader and streaming consumers use this same layout.
pub struct Matrix<R> {
    input: R,
    header: Level4Header,
    remaining: usize,
    buffer: Vec<u8>,
}

impl<R: Read + Seek> Matrix<R> {
    /// Open the first exact match from the start of the file. Name storage
    /// is bounded by the requested name, even for an untrusted file.
    pub fn open(mut input: R, name: &str) -> Result<Self, Error> {
        let end = input.seek(SeekFrom::End(0))?;
        let mut offset = 0;
        let mut prefix = vec![0; name.len() + 1];
        while offset < end {
            input.seek(SeekFrom::Start(offset))?;
            let mut raw = [0; LEVEL4_HEADER_LEN];
            input.read_exact(&mut raw)?;
            let header = level4_header(&raw)?;
            let start = offset
                .checked_add(LEVEL4_HEADER_LEN as u64)
                .and_then(|n| n.checked_add(header.name_len as u64))
                .ok_or(MatError::Malformed)?;
            offset = start
                .checked_add(header.payload_bytes()? as u64)
                .filter(|&n| n <= end)
                .ok_or(MatError::Malformed)?;
            let len = prefix.len().min(header.name_len);
            input.read_exact(&mut prefix[..len])?;
            if prefix[..len].split(|&b| b == 0).next() == Some(name.as_bytes()) {
                input.seek(SeekFrom::Start(start))?;
                return Ok(Self {
                    input,
                    remaining: header.cols,
                    header,
                    buffer: Vec::new(),
                });
            }
        }
        Err(MatError::NotFound.into())
    }
}

impl<R: Read> Matrix<R> {
    pub fn rows(&self) -> usize {
        self.header.rows
    }

    pub fn cols(&self) -> usize {
        self.header.cols
    }

    fn check_type(&self, kind: usize) -> Result<(), MatError> {
        if self.header.kind != kind {
            return Err(if kind == 0 {
                MatError::NotNumeric
            } else {
                MatError::Malformed
            });
        }
        if self.header.complex {
            return Err(MatError::Complex);
        }
        Ok(())
    }

    fn next(&mut self) -> Result<(), Error> {
        self.remaining = self.remaining.checked_sub(1).ok_or(MatError::Malformed)?;
        self.buffer.resize(self.rows() * self.header.width(), 0);
        self.input.read_exact(&mut self.buffer)?;
        Ok(())
    }

    /// Decode exactly one column into a caller-owned slice.
    pub fn read_numeric_column(&mut self, output: &mut [f64]) -> Result<(), Error> {
        self.check_type(0)?;
        if output.len() != self.rows() {
            return Err(MatError::Malformed.into());
        }
        self.next()?;
        let chunks = self.buffer.chunks_exact(self.header.width());
        for (target, chunk) in output.iter_mut().zip(chunks) {
            *target = self.header.real(chunk);
        }
        Ok(())
    }

    /// Borrow the next column of a byte text matrix, including any padding.
    pub fn read_text_column(&mut self) -> Result<&[u8], Error> {
        self.check_type(1)?;
        if self.header.precision != 5 {
            return Err(MatError::Malformed.into());
        }
        self.next()?;
        Ok(&self.buffer)
    }

    fn into_numeric(mut self) -> Result<MatMatrix, Error> {
        self.check_type(0)?;
        let (rows, cols) = (self.rows(), self.cols());
        let mut column_major = vec![0.0; rows * cols];
        for column in column_major.chunks_mut(rows.max(1)) {
            self.read_numeric_column(column)?;
        }
        Ok(MatMatrix {
            rows,
            cols,
            column_major,
        })
    }
}

pub(super) fn read_matrix(bytes: &[u8], name: &str) -> Result<MatMatrix, MatError> {
    Matrix::open(Cursor::new(bytes), name)
        .and_then(Matrix::into_numeric)
        .map_err(|err| match err {
            Error::Source(_) => MatError::Malformed,
            Error::Format(err) => err,
        })
}
