//! Compiler-defined bodies of cataloged foreign functions that run only at
//! translation (SPEC_0040 FLAT-C06).
//!
//! An external function has the meaning of its foreign body (MLS §12.9). A
//! foreign entry point that takes or returns String values, as the file
//! readers and the String functions of `ModelicaStrings.c` do, can run only
//! at translation: the runtime owns no String storage.
//! Each row of this closed catalog names its exact entry point, its ordered
//! external argument interface, and one evaluator that reproduces the MSL 4.1
//! C source over the values of its input arguments. A file name that is an
//! MLS §13.5 URI names the resource the URI resolves to, as the tool's
//! `ModelicaServices` resolves it; any other name has the C meaning.

mod resources;
mod scanning;
mod text_files;
// The expression renderer preserves the Modelica grouping and digit bounds.
#[rustfmt::skip]
#[allow(clippy::double_parens, clippy::manual_range_contains)]
mod tokens;

use rumoca_core::foreign_read::{
    FULL_PATH_NAME, MatRead, READ_LINE, ReadArgument, ReadElement, TextScan,
};
use rumoca_core::resource_roots::ResourceRoots;
use rumoca_mat as mat;

use crate::constant::Value;
pub(crate) use text_files::TextFiles;

/// One cataloged translation-only foreign function.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TranslationRead {
    /// `fullName = ModelicaInternal_fullPathName(name)`.
    FullPathName,
    /// `text = ModelicaInternal_readLine(fileName, lineNumber, endOfFile)`.
    ReadLine,
    /// `ModelicaIO_readMatrixSizes(fileName, matrixName, dim)`.
    ReadMatrixSizes,
    /// `ModelicaIO_readRealMatrix(fileName, matrixName, matrix, nrow, ncol,
    /// verboseRead)`.
    ReadRealMatrix,
    /// `result = ModelicaStrings_compare(string1, string2, caseSensitive)`.
    StringsCompare,
    /// `result = ModelicaStrings_length(string)`: `strlen`, the number of bytes.
    StringsLength,
    /// `result = ModelicaStrings_substring(string, startIndex, endIndex)`.
    StringsSubstring,
    /// One-based byte index after leading ASCII whitespace.
    SkipWhiteSpace,
    /// Next byte index and signed C integer, in external argument order.
    ScanInteger,
    /// `external "builtin" utf8Octets(text, octets)`.
    Utf8Octets,
}

/// Why a reader produced no result.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TranslationReadError {
    /// The operands do not match the row's interface.
    OperandMismatch { read: TranslationRead },
    /// The foreign body reports an error, as it does through `ModelicaError`.
    Failure {
        read: TranslationRead,
        message: String,
    },
}

impl std::fmt::Display for TranslationReadError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::OperandMismatch { read } => write!(
                formatter,
                "foreign reader `{}` received operands outside its interface",
                read.entry_point()
            ),
            Self::Failure { read, message } => {
                write!(formatter, "`{}`: {message}", read.entry_point())
            }
        }
    }
}

impl std::error::Error for TranslationReadError {}

use ReadArgument::Input;
use ReadElement::{Boolean, Integer};

impl TranslationRead {
    /// The catalog row of an external declaration, identified by its exact
    /// language and entry point.
    pub fn from_external(language: &str, entry_point: &str) -> Option<Self> {
        if language == "builtin" {
            return (entry_point == Self::Utf8Octets.entry_point()).then_some(Self::Utf8Octets);
        }
        if language != "C" {
            return None;
        }
        if let Some(read) = MatRead::from_external(language, entry_point) {
            return Some(match read {
                MatRead::MatrixSizes => Self::ReadMatrixSizes,
                MatRead::RealMatrix => Self::ReadRealMatrix,
            });
        }
        [
            Self::FullPathName,
            Self::ReadLine,
            Self::StringsCompare,
            Self::StringsLength,
            Self::StringsSubstring,
            Self::SkipWhiteSpace,
            Self::ScanInteger,
        ]
        .into_iter()
        .find(|read| read.entry_point() == entry_point)
    }

    /// The foreign entry point.
    pub const fn entry_point(self) -> &'static str {
        match self {
            Self::FullPathName => FULL_PATH_NAME,
            Self::ReadLine => READ_LINE,
            Self::ReadMatrixSizes => MatRead::MatrixSizes.entry_point(),
            Self::ReadRealMatrix => MatRead::RealMatrix.entry_point(),
            Self::StringsCompare => "ModelicaStrings_compare",
            Self::StringsLength => "ModelicaStrings_length",
            Self::Utf8Octets => "utf8Octets",
            Self::StringsSubstring => "ModelicaStrings_substring",
            Self::SkipWhiteSpace => TextScan::SkipWhiteSpace.entry_point(),
            Self::ScanInteger => TextScan::Integer.entry_point(),
        }
    }

    /// The ordered external argument interface.
    pub const fn interface(self) -> &'static [ReadArgument] {
        const STRING: ReadArgument = Input(ReadElement::String);
        match self {
            Self::FullPathName | Self::StringsLength => &[STRING],
            Self::ReadLine => &[STRING, Input(Integer), ReadArgument::Output(Boolean, 0)],
            Self::Utf8Octets => &[STRING, ReadArgument::Output(Integer, 1)],
            Self::ReadMatrixSizes => MatRead::MatrixSizes.interface(),
            Self::ReadRealMatrix => MatRead::RealMatrix.interface(),
            Self::StringsCompare => &[STRING, STRING, Input(Boolean)],
            Self::StringsSubstring => &[STRING, Input(Integer), Input(Integer)],
            Self::SkipWhiteSpace => TextScan::SkipWhiteSpace.interface(),
            Self::ScanInteger => TextScan::Integer.interface(),
        }
    }

    /// The element type of the `output = symbol(...)` return form, if any.
    pub const fn returns(self) -> Option<ReadElement> {
        match self {
            Self::FullPathName | Self::StringsSubstring | Self::ReadLine => {
                Some(ReadElement::String)
            }
            Self::ReadMatrixSizes | Self::ReadRealMatrix | Self::Utf8Octets => None,
            Self::StringsCompare => Some(ReadElement::Enumeration(COMPARE_LITERALS)),
            Self::StringsLength => Some(Integer),
            Self::SkipWhiteSpace => TextScan::SkipWhiteSpace.returns(),
            Self::ScanInteger => TextScan::Integer.returns(),
        }
    }

    /// Check a foreign destination's declared storage before opening a file.
    /// The builtin octet transfer owns its variable extent.
    pub(crate) fn accepts_output_extents(self, inputs: &[Value], dims: &[i64]) -> bool {
        match self {
            Self::ReadMatrixSizes => dims == [2],
            Self::ReadRealMatrix => matches!(
                inputs,
                [_, _, Value::Integer(rows), Value::Integer(cols), _] if dims == [*rows, *cols]
            ),
            Self::Utf8Octets => dims.len() == 1,
            _ => dims.is_empty(),
        }
    }

    /// Evaluate the row over its input values, in interface order, returning
    /// its output values in interface order followed by the returned value.
    /// An enumeration is returned as its one-based ordinal.
    pub fn evaluate(
        self,
        inputs: &[Value],
        resources: &ResourceRoots,
    ) -> Result<Vec<Value>, TranslationReadError> {
        self.evaluate_with_files(inputs, Some((resources, &TextFiles::default())))
    }

    pub(crate) fn evaluate_with_files(
        self,
        inputs: &[Value],
        files: Option<(&ResourceRoots, &TextFiles)>,
    ) -> Result<Vec<Value>, TranslationReadError> {
        let mismatch = || TranslationReadError::OperandMismatch { read: self };
        let failure = |message: String| TranslationReadError::Failure {
            read: self,
            message,
        };
        let files = || files.ok_or_else(mismatch);
        match (self, inputs) {
            (Self::SkipWhiteSpace | Self::ScanInteger, _) => {
                scanning::evaluate(self, inputs).ok_or_else(mismatch)
            }
            (Self::FullPathName, [Value::String(name)]) => {
                let (resources, files) = files()?;
                let path = resources.file_name(name).map_err(failure)?;
                let full = resources::full_path_name(&path, name);
                files.remember(resources, name, &full);
                Ok(vec![Value::String(full)])
            }
            (Self::ReadLine, [Value::String(name), Value::Integer(number)]) => {
                let index = i32::try_from(*number)
                    .ok()
                    .and_then(|n| usize::try_from(n).ok())
                    .and_then(|n| n.checked_sub(1))
                    .ok_or_else(mismatch)?;
                let (resources, files) = files()?;
                files.read_line(resources, name, index).map_err(failure)
            }
            (Self::ReadMatrixSizes, [Value::String(file), Value::String(name)]) => {
                let matrix = self.read(file, name, files()?.0)?;
                Ok(vec![Value::Array(vec![
                    Value::Integer(extent(matrix.rows())),
                    Value::Integer(extent(matrix.cols())),
                ])])
            }
            (
                Self::ReadRealMatrix,
                [
                    Value::String(file),
                    Value::String(name),
                    Value::Integer(rows),
                    Value::Integer(cols),
                    Value::Bool(_),
                ],
            ) => {
                let matrix = self.read(file, name, files()?.0)?;
                let shape = format!("\"{name}({},{})\"", matrix.rows(), matrix.cols());
                if usize::try_from(*rows).ok() != Some(matrix.rows()) {
                    return Err(failure(format!(
                        "Cannot read {rows} rows of array {shape} from file \"{file}\""
                    )));
                }
                if usize::try_from(*cols).ok() != Some(matrix.cols()) {
                    return Err(failure(format!(
                        "Cannot read {cols} columns of array {shape} from file \"{file}\""
                    )));
                }
                Ok(vec![row_major(&matrix)])
            }
            (
                Self::StringsCompare,
                [
                    Value::String(left),
                    Value::String(right),
                    Value::Bool(case_sensitive),
                ],
            ) => Ok(vec![Value::Integer(compare(left, right, *case_sensitive))]),
            (Self::Utf8Octets, [Value::String(text)]) => Ok(vec![Value::Array(
                text.bytes()
                    .map(|byte| Value::Integer(i64::from(byte)))
                    .collect(),
            )]),
            (Self::StringsLength, [Value::String(text)]) => {
                Ok(vec![Value::Integer(extent(text.len()))])
            }
            (
                Self::StringsSubstring,
                [
                    Value::String(text),
                    Value::Integer(first),
                    Value::Integer(last),
                ],
            ) => {
                let first = i32::try_from(*first).map_err(|_| mismatch())?;
                let last = i32::try_from(*last).map_err(|_| mismatch())?;
                let part = substring(text, first, last)
                    .ok_or_else(|| failure("substring splits a UTF-8 code point".to_owned()))?;
                Ok(vec![Value::String(part.to_owned())])
            }
            _ => Err(mismatch()),
        }
    }

    /// The rank-2 real numeric variable `name` of the MAT file `file`.
    fn read(
        self,
        file: &str,
        name: &str,
        resources: &ResourceRoots,
    ) -> Result<mat::MatMatrix, TranslationReadError> {
        let failure = |message: String| TranslationReadError::Failure {
            read: self,
            message,
        };
        if name.contains('.') {
            return Err(failure(format!(
                "struct field path \"{name}\" is not a supported variable name"
            )));
        }
        let path = resources.file_name(file).map_err(failure)?;
        let bytes = std::fs::read(&path).map_err(|_| {
            failure(format!(
                "Not possible to open file \"{file}\": No such file or directory"
            ))
        })?;
        mat::read_matrix(&bytes, name).map_err(|error| {
            failure(match error {
                mat::MatError::NotFound => {
                    format!("Variable \"{name}\" not found in file \"{file}\".")
                }
                mat::MatError::NotRank2 => format!("Variable \"{name}\" is not of rank 2."),
                mat::MatError::NotNumeric => {
                    format!("Matrix \"{name}\" is not a numeric array.")
                }
                mat::MatError::Complex => format!("Matrix \"{name}\" must not be complex."),
                mat::MatError::Hdf5 => {
                    format!("File \"{file}\" is a v7.3 (HDF5) MAT file, which is not supported")
                }
                mat::MatError::Malformed => {
                    format!(
                        "Error when reading numeric data of matrix \"{name}\" from file \"{file}\""
                    )
                }
            })
        })
    }
}

/// The literals of `Modelica.Utilities.Types.Compare`, in the ordinal order of
/// the `ModelicaStrings.c` result (`Modelica_Utilities_Types_Compare`).
const COMPARE_LITERALS: &[&str] = &["Less", "Equal", "Greater"];

/// `ModelicaStrings_compare`: `strcmp` of the two strings, or of their
/// `tolower` images when case is ignored, as the ordinal of its sign. The "C"
/// locale folds only ASCII letters, and bytes compare unsigned.
fn compare(left: &str, right: &str, case_sensitive: bool) -> i64 {
    let fold = |byte: u8| {
        if case_sensitive {
            byte
        } else {
            byte.to_ascii_lowercase()
        }
    };
    let ordering = left.bytes().map(fold).cmp(right.bytes().map(fold));
    match ordering {
        std::cmp::Ordering::Less => 1,
        std::cmp::Ordering::Equal => 2,
        std::cmp::Ordering::Greater => 3,
    }
}

/// MSL 4.1 ModelicaStrings.c indexes bytes from one, inclusive. The index
/// corrections precede slicing, so even an empty range inside a multibyte
/// character is well-defined.
fn substring(text: &str, first: i32, last: i32) -> Option<&str> {
    let first = first.max(1);
    let last = if last < 0 { first } else { last };
    let start = usize::try_from(first - 1).ok()?;
    if start >= text.len() || last < first {
        return Some("");
    }
    text.get(start..usize::try_from(last).ok()?.min(text.len()))
}

fn extent(value: usize) -> i64 {
    i64::try_from(value).unwrap_or(i64::MAX)
}

/// The Modelica row-major array of a column-major matrix.
fn row_major(matrix: &mat::MatMatrix) -> Value {
    Value::Array(
        (0..matrix.rows())
            .map(|row| {
                Value::Array(
                    (0..matrix.cols())
                        .map(|col| Value::Real(matrix.column_major()[col * matrix.rows() + row]))
                        .collect(),
                )
            })
            .collect(),
    )
}

#[cfg(test)]
mod tests;
