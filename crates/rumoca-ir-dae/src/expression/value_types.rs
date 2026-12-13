use super::*;
use rumoca_core::ExtentConstraint;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ScalarType {
    Real,
    Integer,
    Enumeration,
    Boolean,
    String,
    Record,
}

impl std::hash::Hash for ScalarType {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        let tag = match self {
            Self::Real => 0,
            Self::Integer => 1,
            Self::Enumeration => 2,
            Self::Boolean => 3,
            Self::String => 4,
            Self::Record => 5,
        };
        state.write_u8(tag);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ExpressionVariability {
    Constant,
    Parameter,
    Discrete,
    Continuous,
}

impl ScalarType {
    pub(crate) fn is_numeric(self) -> bool {
        matches!(self, Self::Real | Self::Integer)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ValueType {
    scalar: ScalarType,
    dimensions: Box<[u32]>,
    runtime_axes: Option<Box<[ExtentConstraint]>>,
    record_name: Option<rumoca_core::VarName>,
    record_fields: Box<[RecordFieldType]>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct RecordFieldType {
    name: rumoca_core::VarName,
    value_type: u32,
}

impl ValueType {
    pub fn scalar(scalar: ScalarType) -> Self {
        Self {
            scalar,
            dimensions: Box::new([]),
            runtime_axes: None,
            record_name: None,
            record_fields: Box::new([]),
        }
    }

    pub fn array(scalar: ScalarType, dimensions: impl Into<Box<[u32]>>) -> Self {
        Self {
            scalar,
            dimensions: dimensions.into(),
            runtime_axes: None,
            record_name: None,
            record_fields: Box::new([]),
        }
    }

    /// A primitive tensor whose concrete extents are checked when evaluated.
    pub fn runtime_tensor(
        scalar: ScalarType,
        axes: impl Into<Box<[ExtentConstraint]>>,
    ) -> Option<Self> {
        let axes = axes.into();
        if axes.is_empty()
            || !matches!(
                scalar,
                ScalarType::Real | ScalarType::Integer | ScalarType::Boolean
            )
        {
            return None;
        }
        Some(Self {
            runtime_axes: Some(axes),
            ..Self::scalar(scalar)
        })
    }

    pub(crate) fn record_array(
        name: rumoca_core::VarName,
        fields: impl Into<Box<[RecordFieldType]>>,
        dimensions: impl Into<Box<[u32]>>,
    ) -> Self {
        Self {
            scalar: ScalarType::Record,
            dimensions: dimensions.into(),
            runtime_axes: None,
            record_name: Some(name),
            record_fields: fields.into(),
        }
    }

    pub(crate) fn with_dimensions(&self, dimensions: impl Into<Box<[u32]>>) -> Self {
        Self {
            scalar: self.scalar,
            dimensions: dimensions.into(),
            runtime_axes: None,
            record_name: self.record_name.clone(),
            record_fields: self.record_fields.clone(),
        }
    }

    pub(crate) fn with_prefixed_dimensions(&self, prefix: &[u32]) -> Self {
        let mut dimensions = Vec::with_capacity(prefix.len() + self.dimensions.len());
        dimensions.extend_from_slice(prefix);
        dimensions.extend_from_slice(&self.dimensions);
        self.with_dimensions(dimensions)
    }

    pub const fn scalar_type(&self) -> ScalarType {
        self.scalar
    }

    pub fn dimensions(&self) -> &[u32] {
        &self.dimensions
    }

    pub fn runtime_axes(&self) -> Option<&[ExtentConstraint]> {
        self.runtime_axes.as_deref()
    }

    pub fn rank(&self) -> usize {
        self.runtime_axes()
            .map_or(self.dimensions.len(), <[ExtentConstraint]>::len)
    }

    /// MLS §10.6.13 permits shape-preserving Integer-to-Real assignment.
    pub fn accepts_value_type(&self, source: &Self) -> bool {
        match (self.runtime_axes(), source.runtime_axes()) {
            (Some(target), Some(source_axes)) => {
                self.scalar_type() == source.scalar_type()
                    && rumoca_core::compatible_extent_constraints(target, source_axes)
            }
            (None, None) => {
                self == source
                    || (self.dimensions() == source.dimensions()
                        && self.scalar_type() == ScalarType::Real
                        && source.scalar_type() == ScalarType::Integer)
            }
            _ => false,
        }
    }

    pub fn is_scalar(&self) -> bool {
        self.scalar != ScalarType::Record && self.rank() == 0
    }

    pub fn scalar_count(&self) -> Option<usize> {
        if self.scalar == ScalarType::Record || self.runtime_axes.is_some() {
            return None;
        }
        rumoca_core::checked_extent_count(&self.dimensions).ok()
    }

    pub fn scalar_subscripts(&self, flat_index: usize) -> Option<Vec<u32>> {
        if self.scalar == ScalarType::Record || self.runtime_axes.is_some() {
            return None;
        }
        let mut coordinates = rumoca_core::row_major_coordinates(&self.dimensions, flat_index)?;
        for coordinate in &mut coordinates {
            *coordinate = coordinate.checked_add(1)?;
        }
        Some(coordinates)
    }

    pub fn is_record(&self) -> bool {
        self.scalar == ScalarType::Record
    }

    pub fn record_name(&self) -> Option<&rumoca_core::VarName> {
        self.record_name.as_ref()
    }

    pub fn record_field_count(&self) -> usize {
        self.record_fields.len()
    }

    pub fn record_field_name(&self, ordinal: usize) -> Option<&rumoca_core::VarName> {
        self.record_fields.get(ordinal).map(|field| &field.name)
    }

    pub(crate) fn record_field_type(&self, ordinal: usize) -> Option<u32> {
        self.record_fields
            .get(ordinal)
            .map(|field| field.value_type)
    }

    pub(crate) fn record_fields(
        &self,
    ) -> impl ExactSizeIterator<Item = (&rumoca_core::VarName, u32)> {
        self.record_fields
            .iter()
            .map(|field| (&field.name, field.value_type))
    }
}

impl RecordFieldType {
    pub(crate) fn new(name: rumoca_core::VarName, value_type: u32) -> Self {
        Self { name, value_type }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum DaeLiteral {
    Real(f64),
    Integer(i64),
    Enumeration(i64),
    Boolean(bool),
    String(String),
}

impl DaeLiteral {
    pub(super) fn scalar_type(&self) -> ScalarType {
        match self {
            Self::Real(_) => ScalarType::Real,
            Self::Integer(_) => ScalarType::Integer,
            Self::Enumeration(_) => ScalarType::Enumeration,
            Self::Boolean(_) => ScalarType::Boolean,
            Self::String(_) => ScalarType::String,
        }
    }
}
