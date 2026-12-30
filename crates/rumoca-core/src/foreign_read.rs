//! Foreign reader declarations shared by translation and DAE.

/// The C entry point for a path lookup, independent of its Modelica name.
pub const FULL_PATH_NAME: &str = "ModelicaInternal_fullPathName";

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
