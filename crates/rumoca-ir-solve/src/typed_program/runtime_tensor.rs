use rumoca_core::{CheckedExtents, ExtentConstraint, ExtentError};
use serde::{Deserialize, Deserializer, Serialize};

use super::{
    SolveRegisterId, SolveScalarType, SolveTensorViewAxis, SolveTypeConstructionError,
    SolveValueType,
};

/// A function-local tensor whose rank and element type are known before the
/// concrete extents are established by a value.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize)]
pub struct SolveRuntimeTensorType {
    element_type: SolveScalarType,
    axes: Box<[ExtentConstraint]>,
}

impl<'de> Deserialize<'de> for SolveRuntimeTensorType {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        #[derive(Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Wire {
            element_type: SolveScalarType,
            axes: Box<[ExtentConstraint]>,
        }

        let Wire { element_type, axes } = Wire::deserialize(deserializer)?;
        Self::construct(element_type, axes).map_err(serde::de::Error::custom)
    }
}

impl SolveRuntimeTensorType {
    pub fn construct(
        element_type: SolveScalarType,
        axes: Box<[ExtentConstraint]>,
    ) -> Result<Self, SolveTypeConstructionError> {
        if !axes.contains(&ExtentConstraint::Flexible) {
            return Err(SolveTypeConstructionError::NoFlexibleTensorExtent);
        }
        Ok(Self { element_type, axes })
    }

    pub const fn element_type(&self) -> SolveScalarType {
        self.element_type
    }

    pub fn axes(&self) -> &[ExtentConstraint] {
        &self.axes
    }

    pub fn bind(&self, lengths: &[i64]) -> Result<CheckedExtents, ExtentError> {
        CheckedExtents::bind(self.axes(), lengths)
    }
}

/// Identity of one descriptor and payload in a function frame.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(transparent)]
pub struct SolveRuntimeTensorId(pub(super) u32);

impl SolveRuntimeTensorId {
    pub const fn index(self) -> usize {
        self.0 as usize
    }
}

/// Operations over function-local tensors. Numeric model workspace never
/// packs these descriptors as binary64 values.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(tag = "tensor_operation", rename_all = "snake_case")]
pub enum SolveRuntimeTensorOperation {
    Fill {
        destination: SolveRuntimeTensorId,
        tensor_type: SolveRuntimeTensorType,
        element: SolveRegisterId,
        lengths: Box<[SolveRegisterId]>,
    },
    Constrain {
        destination: SolveRuntimeTensorId,
        tensor: SolveRuntimeTensorId,
        tensor_type: SolveRuntimeTensorType,
    },
    Size {
        destination: SolveRegisterId,
        tensor: SolveRuntimeTensorId,
        axis: SolveRegisterId,
    },
    Sum {
        destination: SolveRegisterId,
        tensor: SolveRuntimeTensorId,
    },
    Index {
        destination: SolveRegisterId,
        tensor: SolveRuntimeTensorId,
        indices: Box<[SolveRegisterId]>,
    },
    ProjectView {
        destination: SolveRegisterId,
        tensor: SolveRuntimeTensorId,
        axes: Box<[SolveTensorViewAxis]>,
        #[serde(skip_serializing)]
        value_type: SolveValueType,
    },
    UpdateElement {
        destination: SolveRuntimeTensorId,
        tensor: SolveRuntimeTensorId,
        indices: Box<[SolveRegisterId]>,
        element: SolveRegisterId,
    },
    Publish {
        output: usize,
        tensor: SolveRuntimeTensorId,
    },
}
