//! Foreign reader declarations shared by translation and DAE.

/// The C entry point for a path lookup, independent of its Modelica name.
pub const FULL_PATH_NAME: &str = "ModelicaInternal_fullPathName";

/// The numbered-line reader returns the text and writes the end-of-file flag.
pub const READ_LINE: &str = "ModelicaInternal_readLine";

/// The Modelica scalar type of a reader operand.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReadElement {
    String,
    Integer,
    Real,
    Boolean,
    /// The declared literals in ordinal order.
    Enumeration(&'static [&'static str]),
}

/// An ordered argument position in a reader's foreign interface.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReadArgument {
    Input(ReadElement),
    /// The element type and rank of an unsubscripted output formal.
    Output(ReadElement, usize),
}

/// Pure, scalar scanners. The function's output order is the order of
/// the output arguments, followed by the optional C return value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TextScan {
    SkipWhiteSpace,
    Integer,
    Real,
    Identifier,
    String,
}

impl TextScan {
    pub fn from_symbol(symbol: &str) -> Option<Self> {
        [
            Self::SkipWhiteSpace,
            Self::Integer,
            Self::Real,
            Self::Identifier,
            Self::String,
        ]
        .into_iter()
        .find(|scan| scan.entry_point() == symbol)
    }

    pub const fn entry_point(self) -> &'static str {
        match self {
            Self::SkipWhiteSpace => "ModelicaStrings_skipWhiteSpace",
            Self::Integer => "ModelicaStrings_scanInteger",
            Self::Real => "ModelicaStrings_scanReal",
            Self::Identifier => "ModelicaStrings_scanIdentifier",
            Self::String => "ModelicaStrings_scanString",
        }
    }

    pub const fn interface(self) -> &'static [ReadArgument] {
        use ReadArgument::{Input, Output};
        use ReadElement::{Boolean, Integer, Real, String};
        const TEXT: ReadArgument = Input(String);
        const START: ReadArgument = Input(Integer);
        const NEXT: ReadArgument = Output(Integer, 0);
        const UNSIGNED: ReadArgument = Input(Boolean);

        match self {
            Self::SkipWhiteSpace => &[TEXT, START],
            Self::Integer => &[TEXT, START, UNSIGNED, NEXT, Output(Integer, 0)],
            Self::Real => &[TEXT, START, UNSIGNED, NEXT, Output(Real, 0)],
            Self::Identifier | Self::String => &[TEXT, START, NEXT, Output(String, 0)],
        }
    }

    pub const fn returns(self) -> Option<ReadElement> {
        match self {
            Self::SkipWhiteSpace => Some(ReadElement::Integer),
            _ => None,
        }
    }
}

/// A MAT reader with an output argument and no return-form output.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MatRead {
    MatrixSizes,
    RealMatrix,
}

impl MatRead {
    pub fn from_external(language: &str, entry_point: &str) -> Option<Self> {
        if language != "C" {
            return None;
        }
        [Self::MatrixSizes, Self::RealMatrix]
            .into_iter()
            .find(|read| read.entry_point() == entry_point)
    }

    pub const fn entry_point(self) -> &'static str {
        match self {
            Self::MatrixSizes => "ModelicaIO_readMatrixSizes",
            Self::RealMatrix => "ModelicaIO_readRealMatrix",
        }
    }

    pub const fn interface(self) -> &'static [ReadArgument] {
        use ReadArgument::{Input, Output};
        use ReadElement::{Boolean, Integer, Real, String};

        match self {
            Self::MatrixSizes => &[Input(String), Input(String), Output(Integer, 1)],
            Self::RealMatrix => &[
                Input(String),
                Input(String),
                Output(Real, 2),
                Input(Integer),
                Input(Integer),
                Input(Boolean),
            ],
        }
    }
}
