use rumoca_core::CheckedExtents;
use serde::{Deserialize, Deserializer, Serialize};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveRealFormat {
    Binary32,
    Binary64,
}

/// A finite constant that is too large for the issued Real format.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct SolveConstantOverflow {
    pub value: f64,
    pub format: SolveRealFormat,
}

/// How rows in a Real format treat subnormal values.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SolveSubnormals {
    /// IEEE 754 gradual underflow: a subnormal result is kept, never flushed
    /// to zero, so every backend evaluates the same values.
    Kept,
}

impl SolveRealFormat {
    /// How rows in this format treat subnormals. Both formats keep them; a
    /// backend whose hardware could flush them is told not to from this.
    pub const fn subnormals(self) -> SolveSubnormals {
        match self {
            Self::Binary32 | Self::Binary64 => SolveSubnormals::Kept,
        }
    }

    /// `value` as this format holds it: rounded to nearest, ties to even, and
    /// stored exactly in an f64. A finite value beyond the format's range is
    /// refused rather than turned into an infinity.
    pub fn issue(self, value: f64) -> Result<f64, SolveConstantOverflow> {
        match self {
            Self::Binary64 => Ok(value),
            Self::Binary32 => {
                let rounded = value as f32;
                if value.is_finite() && rounded.is_infinite() {
                    return Err(SolveConstantOverflow {
                        value,
                        format: self,
                    });
                }
                Ok(f64::from(rounded))
            }
        }
    }

    /// The largest finite value of this format (a clamp bound or sentinel).
    #[must_use]
    pub fn largest_finite(self) -> f64 {
        match self {
            Self::Binary32 => f64::from(f32::MAX),
            Self::Binary64 => f64::MAX,
        }
    }

    /// Whether `value` is exactly a value of this format (NaN included).
    #[must_use]
    pub fn represents(self, value: f64) -> bool {
        match self {
            Self::Binary64 => true,
            Self::Binary32 => {
                value.is_nan() || f64::from(value as f32).to_bits() == value.to_bits()
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
pub struct SolveIntegerDomain {
    minimum: i64,
    maximum: i64,
}

impl<'de> Deserialize<'de> for SolveIntegerDomain {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        #[derive(Deserialize)]
        struct Wire {
            minimum: i64,
            maximum: i64,
        }

        let wire = Wire::deserialize(deserializer)?;
        Self::construct(wire.minimum, wire.maximum).map_err(serde::de::Error::custom)
    }
}

impl SolveIntegerDomain {
    /// The whole `i64` range.
    ///
    /// [`SolveIntegerDomain::construct`] is fallible because a caller can name
    /// an empty range. The full range is not one, so naming it as a constant is
    /// what removes the emptiness obligation from every caller that wants it.
    pub const FULL: Self = Self {
        minimum: i64::MIN,
        maximum: i64::MAX,
    };

    pub fn construct(minimum: i64, maximum: i64) -> Result<Self, SolveTypeConstructionError> {
        if minimum > maximum {
            return Err(SolveTypeConstructionError::EmptyIntegerDomain { minimum, maximum });
        }
        Ok(Self { minimum, maximum })
    }

    #[must_use]
    pub const fn minimum(self) -> i64 {
        self.minimum
    }

    #[must_use]
    pub const fn maximum(self) -> i64 {
        self.maximum
    }

    #[must_use]
    pub const fn contains(self, value: i64) -> bool {
        self.minimum <= value && value <= self.maximum
    }
}

/// The arithmetic a program's values are evaluated in: the Real format and the
/// Integer domain.
///
/// Rounding is not among them. Every Real operation this IR admits rounds to
/// nearest, ties to even, on every backend it reaches, so a field carrying that
/// one choice discriminated nothing and made every profile equality a
/// tautology. SPEC_0047 §4.3 reserves a real rounding *contract* for this
/// profile (accumulator, order, per-step and result rounding, contraction),
/// and that contract arrives with the operations that can differ under it, not
/// before.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct SolveArithmeticProfile {
    real_format: SolveRealFormat,
    integer_domain: SolveIntegerDomain,
}

impl SolveArithmeticProfile {
    /// Standard Modelica real arithmetic with the full signed integer domain.
    pub const BINARY64: Self = Self::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);

    #[must_use]
    pub const fn construct(
        real_format: SolveRealFormat,
        integer_domain: SolveIntegerDomain,
    ) -> Self {
        Self {
            real_format,
            integer_domain,
        }
    }

    #[must_use]
    pub const fn real_format(self) -> SolveRealFormat {
        self.real_format
    }

    #[must_use]
    pub const fn integer_domain(self) -> SolveIntegerDomain {
        self.integer_domain
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(tag = "kind", content = "profile", rename_all = "snake_case")]
pub enum SolveScalarType {
    Real { format: SolveRealFormat },
    Integer(SolveIntegerDomain),
    Boolean,
}

impl SolveScalarType {
    #[must_use]
    pub const fn real(profile: SolveArithmeticProfile) -> Self {
        Self::Real {
            format: profile.real_format,
        }
    }

    #[must_use]
    pub const fn integer(profile: SolveArithmeticProfile) -> Self {
        Self::Integer(profile.integer_domain)
    }

    #[must_use]
    pub const fn is_numeric(self) -> bool {
        matches!(self, Self::Real { .. } | Self::Integer(_))
    }

    #[must_use]
    pub fn belongs_to(self, profile: SolveArithmeticProfile) -> bool {
        match self {
            Self::Real { format } => format == profile.real_format,
            Self::Integer(domain) => {
                domain.minimum == profile.integer_domain.minimum
                    && domain.maximum == profile.integer_domain.maximum
            }
            Self::Boolean => true,
        }
    }
}

/// Target-neutral presentation of an exact Real scalar. The decimal is numeric
/// data, never a target-language expression or a literal suffix.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "class", rename_all = "snake_case")]
pub enum SolveRealLiteralFacts {
    Finite { decimal: String },
    Infinity { negative: bool },
    Nan,
}

impl SolveValueKind {
    /// Present a Real without losing the original bits. NaN payloads must
    /// remain exact-bit constants; no decimal spelling can carry them.
    pub fn real_literal_facts(self) -> Option<SolveRealLiteralFacts> {
        let value = match self {
            Self::Real32(bits) => f64::from(f32::from_bits(bits)),
            Self::Real64(bits) => f64::from_bits(bits),
            _ => return None,
        };
        Some(if value.is_nan() {
            SolveRealLiteralFacts::Nan
        } else if value.is_infinite() {
            SolveRealLiteralFacts::Infinity {
                negative: value.is_sign_negative(),
            }
        } else {
            SolveRealLiteralFacts::Finite {
                decimal: format!("{value:?}"),
            }
        })
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize)]
pub struct SolveValueType {
    scalar: SolveScalarType,
    dimensions: Box<[u32]>,
    scalar_count: u32,
}

impl<'de> Deserialize<'de> for SolveValueType {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        #[derive(Deserialize)]
        struct Wire {
            scalar: SolveScalarType,
            dimensions: Vec<u32>,
            scalar_count: u32,
        }

        let wire = Wire::deserialize(deserializer)?;
        let value_type = if wire.dimensions.is_empty() {
            Self::scalar(wire.scalar)
        } else {
            Self::tensor(wire.scalar, wire.dimensions).map_err(serde::de::Error::custom)?
        };
        if value_type.scalar_count != wire.scalar_count {
            return Err(serde::de::Error::custom(
                "typed value scalar count does not match its dimensions",
            ));
        }
        Ok(value_type)
    }
}

impl SolveValueType {
    #[must_use]
    pub fn scalar(scalar: SolveScalarType) -> Self {
        Self {
            scalar,
            dimensions: Box::new([]),
            scalar_count: 1,
        }
    }

    pub fn tensor(
        scalar: SolveScalarType,
        dimensions: Vec<u32>,
    ) -> Result<Self, SolveTypeConstructionError> {
        if dimensions.is_empty() {
            return Err(SolveTypeConstructionError::EmptyTensorRank);
        }
        if dimensions.contains(&0) {
            return Err(SolveTypeConstructionError::ZeroTensorExtent);
        }
        let shape = CheckedExtents::new(dimensions.into_boxed_slice())
            .map_err(|_| SolveTypeConstructionError::TensorScalarCountOverflow)?;
        let scalar_count = u32::try_from(shape.element_count())
            .map_err(|_| SolveTypeConstructionError::TensorScalarCountOverflow)?;
        Ok(Self {
            scalar,
            dimensions: shape.into_dimensions(),
            scalar_count,
        })
    }

    #[must_use]
    pub const fn element_type(&self) -> SolveScalarType {
        self.scalar
    }

    #[must_use]
    pub fn dimensions(&self) -> &[u32] {
        &self.dimensions
    }

    #[must_use]
    pub const fn scalar_count(&self) -> u32 {
        self.scalar_count
    }

    #[must_use]
    pub fn boolean_with_same_shape(&self) -> Self {
        Self {
            scalar: SolveScalarType::Boolean,
            dimensions: self.dimensions.clone(),
            scalar_count: self.scalar_count,
        }
    }

    #[must_use]
    pub fn with_element_type(&self, scalar: SolveScalarType) -> Self {
        Self {
            scalar,
            dimensions: self.dimensions.clone(),
            scalar_count: self.scalar_count,
        }
    }

    #[must_use]
    pub fn belongs_to(&self, profile: SolveArithmeticProfile) -> bool {
        self.scalar.belongs_to(profile)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(tag = "kind", content = "bits", rename_all = "snake_case")]
pub enum SolveValueKind {
    Real32(u32),
    Real64(u64),
    Integer(i64),
    Boolean(bool),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize)]
pub struct SolveValue {
    value_type: SolveValueType,
    kind: SolveValueKind,
}

impl<'de> Deserialize<'de> for SolveValue {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        #[derive(Deserialize)]
        struct Wire {
            value_type: SolveValueType,
            kind: SolveValueKind,
        }

        let wire = Wire::deserialize(deserializer)?;
        if !wire.value_type.dimensions().is_empty()
            || !value_kind_matches_type(wire.kind, wire.value_type.element_type())
        {
            return Err(serde::de::Error::custom(
                "typed scalar value does not match its declared type",
            ));
        }
        if let SolveValueKind::Integer(value) = wire.kind {
            let SolveScalarType::Integer(domain) = wire.value_type.element_type() else {
                return Err(serde::de::Error::custom(
                    "typed scalar value does not match its declared type",
                ));
            };
            if !domain.contains(value) {
                return Err(serde::de::Error::custom(
                    "typed Integer value is outside its declared domain",
                ));
            }
        }
        Ok(Self {
            value_type: wire.value_type,
            kind: wire.kind,
        })
    }
}

fn value_kind_matches_type(kind: SolveValueKind, scalar: SolveScalarType) -> bool {
    matches!(
        (kind, scalar),
        (
            SolveValueKind::Real32(_),
            SolveScalarType::Real {
                format: SolveRealFormat::Binary32,
                ..
            }
        ) | (
            SolveValueKind::Real64(_),
            SolveScalarType::Real {
                format: SolveRealFormat::Binary64,
                ..
            }
        ) | (SolveValueKind::Integer(_), SolveScalarType::Integer(_))
            | (SolveValueKind::Boolean(_), SolveScalarType::Boolean)
    )
}

impl SolveValue {
    /// Exact typed inactive storage, never a failed assertion's message capture.
    #[must_use]
    pub fn inactive_assertion_message(scalar: SolveScalarType) -> Self {
        let kind = match scalar {
            SolveScalarType::Real {
                format: SolveRealFormat::Binary32,
                ..
            } => SolveValueKind::Real32(0.0f32.to_bits()),
            SolveScalarType::Real {
                format: SolveRealFormat::Binary64,
                ..
            } => SolveValueKind::Real64(0.0f64.to_bits()),
            SolveScalarType::Integer(domain) => {
                SolveValueKind::Integer(0i64.clamp(domain.minimum(), domain.maximum()))
            }
            SolveScalarType::Boolean => SolveValueKind::Boolean(false),
        };
        Self {
            value_type: SolveValueType::scalar(scalar),
            kind,
        }
    }

    #[must_use]
    pub fn real(profile: SolveArithmeticProfile, value: f64) -> Self {
        let kind = match profile.real_format {
            SolveRealFormat::Binary32 => SolveValueKind::Real32((value as f32).to_bits()),
            SolveRealFormat::Binary64 => SolveValueKind::Real64(value.to_bits()),
        };
        Self {
            value_type: SolveValueType::scalar(SolveScalarType::real(profile)),
            kind,
        }
    }

    /// Bitwise Real sign inversion, including raw signaling NaN payloads.
    pub(crate) fn negated_real(&self) -> Option<Self> {
        let kind = match self.kind {
            SolveValueKind::Real32(bits) => SolveValueKind::Real32(bits ^ (1 << 31)),
            SolveValueKind::Real64(bits) => SolveValueKind::Real64(bits ^ (1 << 63)),
            _ => return None,
        };
        Some(Self {
            value_type: self.value_type.clone(),
            kind,
        })
    }

    pub fn integer(
        profile: SolveArithmeticProfile,
        value: i64,
    ) -> Result<Self, SolveTypeConstructionError> {
        if !profile.integer_domain.contains(value) {
            return Err(SolveTypeConstructionError::IntegerOutsideDomain {
                value,
                minimum: profile.integer_domain.minimum,
                maximum: profile.integer_domain.maximum,
            });
        }
        Ok(Self {
            value_type: SolveValueType::scalar(SolveScalarType::integer(profile)),
            kind: SolveValueKind::Integer(value),
        })
    }

    #[must_use]
    pub fn boolean(value: bool) -> Self {
        Self {
            value_type: SolveValueType::scalar(SolveScalarType::Boolean),
            kind: SolveValueKind::Boolean(value),
        }
    }

    #[must_use]
    pub const fn value_type(&self) -> &SolveValueType {
        &self.value_type
    }

    #[must_use]
    pub const fn kind(&self) -> SolveValueKind {
        self.kind
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SolveTypeConstructionError {
    EmptyIntegerDomain {
        minimum: i64,
        maximum: i64,
    },
    EmptyTensorRank,
    NoFlexibleTensorExtent,
    ZeroTensorExtent,
    TensorScalarCountOverflow,
    IntegerOutsideDomain {
        value: i64,
        minimum: i64,
        maximum: i64,
    },
}

impl std::fmt::Display for SolveTypeConstructionError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::EmptyIntegerDomain { minimum, maximum } => {
                write!(formatter, "empty Integer domain {minimum}..{maximum}")
            }
            Self::EmptyTensorRank => write!(formatter, "tensor type has no dimensions"),
            Self::NoFlexibleTensorExtent => {
                write!(formatter, "runtime tensor needs a flexible axis")
            }
            Self::ZeroTensorExtent => write!(formatter, "tensor type has a zero extent"),
            Self::TensorScalarCountOverflow => {
                write!(
                    formatter,
                    "tensor scalar count exceeds the Solve identity capacity"
                )
            }
            Self::IntegerOutsideDomain {
                value,
                minimum,
                maximum,
            } => write!(
                formatter,
                "Integer value {value} is outside target domain {minimum}..{maximum}"
            ),
        }
    }
}

impl std::error::Error for SolveTypeConstructionError {}

#[cfg(test)]
mod tests {
    use super::*;

    /// Both Real formats keep subnormals, so no backend flushes them to zero.
    #[test]
    fn both_real_formats_keep_subnormals() {
        assert_eq!(
            SolveRealFormat::Binary64.subnormals(),
            SolveSubnormals::Kept
        );
        assert_eq!(
            SolveRealFormat::Binary32.subnormals(),
            SolveSubnormals::Kept
        );
    }

    #[test]
    fn inactive_assertion_cells_preserve_exact_domains_and_wire_types() {
        for (minimum, maximum, expected) in [(2, 7, 2), (-9, -3, -3), (-2, 4, 0)] {
            let scalar =
                SolveScalarType::Integer(SolveIntegerDomain::construct(minimum, maximum).unwrap());
            let value = SolveValue::inactive_assertion_message(scalar);
            assert_eq!(value.value_type(), &SolveValueType::scalar(scalar));
            assert_eq!(value.kind(), SolveValueKind::Integer(expected));
            let replay: SolveValue =
                serde_json::from_str(&serde_json::to_string(&value).unwrap()).unwrap();
            assert_eq!(replay, value);
        }
        assert_eq!(
            SolveValue::inactive_assertion_message(SolveScalarType::Boolean),
            SolveValue::boolean(false)
        );
        for format in [SolveRealFormat::Binary32, SolveRealFormat::Binary64] {
            let profile = SolveArithmeticProfile::construct(format, SolveIntegerDomain::FULL);
            let scalar = SolveScalarType::real(profile);
            assert_eq!(
                SolveValue::inactive_assertion_message(scalar),
                SolveValue::real(profile, 0.0)
            );
        }
    }

    #[test]
    fn wire_rejects_empty_integer_domain() {
        let error = serde_json::from_str::<SolveIntegerDomain>(r#"{"minimum":2,"maximum":1}"#)
            .expect_err("wire cannot forge an empty Integer domain");
        assert!(error.to_string().contains("empty Integer domain"));
    }

    #[test]
    fn wire_rejects_forged_tensor_scalar_count() {
        let error = serde_json::from_str::<SolveValueType>(
            r#"{
                "scalar":{"kind":"boolean"},
                "dimensions":[2,3],
                "scalar_count":5
            }"#,
        )
        .expect_err("wire cannot forge a tensor scalar count");
        assert!(error.to_string().contains("scalar count"));
    }

    #[test]
    fn wire_rejects_value_kind_type_mismatch() {
        let error = serde_json::from_str::<SolveValue>(
            r#"{
                "value_type":{
                    "scalar":{"kind":"boolean"},
                    "dimensions":[],
                    "scalar_count":1
                },
                "kind":{"kind":"integer","bits":1}
            }"#,
        )
        .expect_err("wire cannot put Integer bits in Boolean storage");
        assert!(error.to_string().contains("does not match"));
    }
}

#[cfg(test)]
mod real_literal_facts_tests {
    use super::*;

    #[test]
    fn real_presentations_keep_bits_and_class_without_target_syntax() {
        for bits in [
            0u32,
            (-0.0f32).to_bits(),
            1,
            0.1f32.to_bits(),
            f32::MAX.to_bits(),
        ] {
            let Some(SolveRealLiteralFacts::Finite { decimal }) =
                SolveValueKind::Real32(bits).real_literal_facts()
            else {
                panic!("finite Real32")
            };
            assert_eq!(decimal.parse::<f64>().unwrap() as f32, f32::from_bits(bits));
            assert_eq!((decimal.parse::<f64>().unwrap() as f32).to_bits(), bits);
        }
        assert_eq!(
            SolveValueKind::Real64(f64::NEG_INFINITY.to_bits()).real_literal_facts(),
            Some(SolveRealLiteralFacts::Infinity { negative: true })
        );
        assert_eq!(
            SolveValueKind::Real32(0x7fc01234).real_literal_facts(),
            Some(SolveRealLiteralFacts::Nan)
        );
    }
}
