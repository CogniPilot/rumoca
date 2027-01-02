use serde::{Deserialize, Serialize};

use crate::Expression;

mod index_sets;
mod interval;

pub use index_sets::{IndexAxis, IndexBox, IndexUnion, Progression, SetAnswer, image, solve_point};
pub use interval::{IntegerInterval, RealInterval};

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct StructuredIndexBinder {
    /// Resolve-issued source declaration or an explicitly compiler-created axis.
    /// Required on the wire; spelling and axis ordinal do not supply identity.
    pub provenance: crate::IndexBinderProvenance,
    pub id: usize,
    pub display_name: String,
    pub lower: i64,
    pub upper: i64,
    pub step: i64,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct StructuredIndexDomain {
    pub binders: Vec<StructuredIndexBinder>,
}

/// An index expression written as `constant + Σ coeffs[b] · binder_b` over a
/// family's binder list (positional: `coeffs[b]` is the `b`-th binder's stride).
///
/// This is the compact, materialization-free description of how one array
/// subscript varies across a regular elementwise `for` family.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct AffineForm {
    pub constant: i64,
    pub coeffs: Vec<i64>,
}

impl AffineForm {
    pub fn constant(value: i64, binder_count: usize) -> Self {
        Self {
            constant: value,
            coeffs: vec![0; binder_count],
        }
    }

    pub fn unit_binder(index: usize, binder_count: usize) -> Self {
        let mut coeffs = vec![0; binder_count];
        coeffs[index] = 1;
        Self {
            constant: 0,
            coeffs,
        }
    }

    /// True when the form has no binder dependence (a plain integer).
    pub fn is_binder_free(&self) -> bool {
        self.coeffs.iter().all(|c| *c == 0)
    }

    pub fn checked_add(&self, other: &Self) -> Option<Self> {
        if self.coeffs.len() != other.coeffs.len() {
            return None;
        }
        Some(Self {
            constant: self.constant.checked_add(other.constant)?,
            coeffs: self
                .coeffs
                .iter()
                .zip(&other.coeffs)
                .map(|(a, b)| a.checked_add(*b))
                .collect::<Option<Vec<_>>>()?,
        })
    }

    pub fn checked_neg(&self) -> Option<Self> {
        Some(Self {
            constant: self.constant.checked_neg()?,
            coeffs: self
                .coeffs
                .iter()
                .map(|coefficient| coefficient.checked_neg())
                .collect::<Option<Vec<_>>>()?,
        })
    }

    pub fn checked_scale(&self, factor: i64) -> Option<Self> {
        Some(Self {
            constant: self.constant.checked_mul(factor)?,
            coeffs: self
                .coeffs
                .iter()
                .map(|coefficient| coefficient.checked_mul(factor))
                .collect::<Option<Vec<_>>>()?,
        })
    }
}

/// One subscripted array access within a regular family body, with each
/// subscript dimension resolved to an [`AffineForm`] over the family binders.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct ArrayAccess {
    /// Dotted source name of the accessed variable (e.g. `u`, `body.x`).
    pub var: String,
    /// Per-dimension affine index, in subscript order.
    pub subscripts: Vec<AffineForm>,
}

impl ArrayAccess {
    /// Per-binder stride of this access's flat (scalar) element index.
    ///
    /// Given the accessed array's row-major memory strides (`memory_strides[k]`
    /// is the element-index step for a unit increment of subscript dimension
    /// `k`), the flat index is
    /// `Σ_k memory_strides[k] · (constant_k + Σ_b coeffs_k[b] · binder_b)`, so a
    /// unit increment of binder `b` moves the flat index by
    /// `Σ_k memory_strides[k] · coeffs_k[b]`. The returned vector holds that step
    /// for each binder `b` in `0..binder_count`. The affine *constants* (stencil
    /// offsets such as the `+1` in `u[i+1, j]`) do not affect the stride -- they
    /// shift only the base element index, which the Solve-IR carries in the base
    /// row's operations.
    ///
    /// `memory_strides` must have one entry per subscript dimension, i.e.
    /// `memory_strides.len() == self.subscripts.len()`.
    pub fn binder_index_strides(
        &self,
        memory_strides: &[usize],
        binder_count: usize,
    ) -> Option<Vec<i64>> {
        if self.subscripts.len() != memory_strides.len()
            || self
                .subscripts
                .iter()
                .any(|subscript| subscript.coeffs.len() != binder_count)
        {
            return None;
        }
        (0..binder_count)
            .map(|binder| {
                self.subscripts
                    .iter()
                    .zip(memory_strides)
                    .try_fold(0i128, |stride, (subscript, memory_stride)| {
                        stride.checked_add(
                            i128::try_from(*memory_stride)
                                .ok()?
                                .checked_mul(i128::from(subscript.coeffs[binder]))?,
                        )
                    })
                    .and_then(|stride| i64::try_from(stride).ok())
            })
            .collect()
    }
}

/// Row-major (last dimension contiguous) element-index strides for an array of
/// the given dimensions: `strides[k]` is the flat element-index step for a unit
/// increment of dimension `k`. For `[NX, NY]` this is `[NY, 1]`; for `[a, b, c]`
/// it is `[b*c, c, 1]`. An empty `dims` yields an empty stride vector.
///
/// These are the `memory_strides` consumed by [`ArrayAccess::binder_index_strides`].
pub fn row_major_strides(dims: &[usize]) -> Option<Vec<usize>> {
    let mut strides = vec![1usize; dims.len()];
    for k in (0..dims.len().saturating_sub(1)).rev() {
        strides[k] = strides[k + 1].checked_mul(dims[k + 1])?;
    }
    Some(strides)
}

/// Convert one zero-based row-major scalar ordinal to zero-based coordinates.
///
/// Returns `None` for an out-of-range ordinal, a zero extent, or scalar-count
/// overflow. A scalar shape (`[]`) contains exactly ordinal zero.
pub fn row_major_coordinates(extents: &[u32], ordinal: usize) -> Option<Vec<u32>> {
    let scalar_count = extents
        .iter()
        .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))?;
    if ordinal >= scalar_count {
        return None;
    }
    let mut remainder = ordinal;
    let mut coordinates = vec![0; extents.len()];
    for (axis, extent) in extents.iter().enumerate().rev() {
        if *extent == 0 {
            return None;
        }
        coordinates[axis] = u32::try_from(remainder % *extent as usize).ok()?;
        remainder /= *extent as usize;
    }
    Some(coordinates)
}

/// Render one scalar declaration component using checked row-major geometry.
pub fn scalar_component_name(name: &str, extents: &[u32], ordinal: usize) -> Option<String> {
    let coordinates = row_major_coordinates(extents, ordinal)?
        .into_iter()
        .map(|coordinate| (coordinate as usize).checked_add(1))
        .collect::<Option<Vec<_>>>()?;
    scalar_component_display_name(name, &coordinates)
}

/// Render already selected one-based subscripts; display grants no identity proof.
pub fn scalar_component_display_name(name: &str, coordinates: &[usize]) -> Option<String> {
    use std::fmt::Write as _;
    if coordinates.contains(&0) {
        return None;
    }
    if coordinates.is_empty() {
        return Some(name.to_owned());
    }
    let mut result = String::with_capacity(name.len() + 4 * coordinates.len() + 2);
    result.push_str(name);
    result.push('[');
    for (axis, coordinate) in coordinates.iter().enumerate() {
        if axis > 0 {
            result.push(',');
        }
        write!(result, "{coordinate}").ok()?;
    }
    result.push(']');
    Some(result)
}

/// Convert zero-based coordinates to one zero-based row-major scalar ordinal.
///
/// Returns `None` for rank mismatch, an out-of-range coordinate, or address
/// overflow. A scalar shape (`[]`) maps its only coordinate tuple to zero.
pub fn flatten_coordinates(extents: &[u32], coordinates: &[u32]) -> Option<usize> {
    if extents.len() != coordinates.len() {
        return None;
    }
    extents
        .iter()
        .zip(coordinates)
        .try_fold(0usize, |flat, (extent, coordinate)| {
            if coordinate >= extent {
                return None;
            }
            flat.checked_mul(*extent as usize)?
                .checked_add(*coordinate as usize)
        })
}

/// Checked multiplication for tensor extents and row-major storage lengths.
pub const fn checked_product(lhs: usize, rhs: usize) -> Option<usize> {
    lhs.checked_mul(rhs)
}

/// A regular elementwise `for` family: its (possibly nested) loop binders and
/// the affine array accesses appearing in its uniform body.
///
/// This is the compact, materialization-free description of the family that the
/// Solve-IR lowering needs to build an `AffineStencil`: one base row plus, per
/// access, the per-binder strides recorded here.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct RegularForFamily {
    /// Loop binder names, outermost first (a nested `for i ... for j` is `[i, j]`).
    pub binders: Vec<String>,
    /// Every subscripted access in the body (loads and the output).
    pub accesses: Vec<ArrayAccess>,
}

/// The canonical "writable as an array comprehension" form of a structured family:
/// its loop body residual(s) written once with symbolic binder indices, e.g.
/// `{ body(i, j) for i in 1:NX, j in 1:NY }`. This is the source-of-truth shape of a
/// family — flatten captures it before expanding the loop, so downstream phases read
/// the template directly instead of reconstructing it from materialized corner cells.
///
/// [`RegularForFamily`] is a *derived* affine index over this template, present only
/// when every array access is affine in the binders. A family whose body uses
/// `sqrt`/`abs`/`if` (e.g. an immersed-boundary mask) is still a comprehension and
/// stays compact here even though it has no affine descriptor.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct ComprehensionTemplate {
    /// One residual `Expression` per template equation, in the family's equation
    /// order. Binder indices appear as variable references whose names match the
    /// family `domain`'s binder `display_name`s; binder-dependent array subscripts
    /// are kept symbolic (e.g. `u[i - 1, j]`).
    pub body: Vec<Expression>,
    /// How a domain point derives its scalar body from `body`.
    ///
    /// Source `for` equations substitute the domain binders into an already
    /// scalar body. Whole-array, slice, and connection equations instead project
    /// one row-major element from an aggregate residual. Keeping this distinction
    /// explicit prevents later phases from guessing based on rendered names or
    /// whether a binder happens to occur in the expression.
    #[serde(
        default,
        skip_serializing_if = "ComprehensionScalarView::is_binder_substitution"
    )]
    pub scalar_view: ComprehensionScalarView,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum ComprehensionScalarView {
    /// Substitute the family binder values into the symbolic scalar body.
    #[default]
    BinderSubstitution,
    /// Select the row-major domain element from the aggregate body.
    RowMajorProjection,
    /// Substitute the leading binders and project the remaining row-major axes.
    BinderPrefixProjection { binder_count: u32 },
}

impl ComprehensionScalarView {
    pub(crate) fn is_binder_substitution(&self) -> bool {
        matches!(self, Self::BinderSubstitution)
    }

    pub fn body_scalar(self, point: usize, extents: &[u32]) -> Option<usize> {
        match self {
            Self::BinderSubstitution => Some(0),
            Self::RowMajorProjection => Some(point),
            Self::BinderPrefixProjection { binder_count } => {
                let suffix = extents.get(usize::try_from(binder_count).ok()?..)?;
                let count = suffix.iter().try_fold(1usize, |count, extent| {
                    count.checked_mul(usize::try_from(*extent).ok()?)
                })?;
                (count > 0).then(|| point % count)
            }
        }
    }
}

impl StructuredIndexDomain {
    pub fn scalar_count(&self) -> Result<usize, StructuredIndexDomainError> {
        self.validate()
    }

    /// Number of values along each binder, in declaration order.
    pub fn extents(&self) -> Result<Vec<usize>, StructuredIndexDomainError> {
        self.validate()?;
        self.binders
            .iter()
            .map(StructuredIndexBinder::value_count)
            .collect()
    }

    /// Row-major ordinal strides, with the innermost binder varying fastest.
    pub fn ordinal_strides(&self) -> Result<Vec<usize>, StructuredIndexDomainError> {
        ordinal_strides_for_extents(&self.extents()?)
    }

    /// Convert a row-major domain ordinal to binder coordinates without
    /// materializing any preceding tuples.
    pub fn index_tuple_at(
        &self,
        ordinal: usize,
    ) -> Result<Option<Vec<i64>>, StructuredIndexDomainError> {
        let scalar_count = self.validate()?;
        if ordinal >= scalar_count {
            return Ok(None);
        }
        let extents = self.extents()?;
        let strides = ordinal_strides_for_extents(&extents)?;
        Ok(Some(
            self.index_tuple_at_validated(ordinal, &extents, &strides)?,
        ))
    }

    /// Convert binder coordinates to their row-major ordinal. Coordinates
    /// outside the domain return `None`.
    pub fn ordinal_of(
        &self,
        index_tuple: &[i64],
    ) -> Result<Option<usize>, StructuredIndexDomainError> {
        if self.validate()? == 0 || index_tuple.len() != self.binders.len() {
            return Ok(None);
        }
        let strides = self.ordinal_strides()?;
        let mut ordinal = 0usize;
        for ((binder, value), stride) in self.binders.iter().zip(index_tuple).zip(strides) {
            let Some(position) = binder.position_of(*value)? else {
                return Ok(None);
            };
            ordinal = ordinal
                .checked_add(
                    position
                        .checked_mul(stride)
                        .ok_or(StructuredIndexDomainError::ScalarCountOverflow)?,
                )
                .ok_or(StructuredIndexDomainError::ScalarCountOverflow)?;
        }
        Ok(Some(ordinal))
    }

    /// Ordinals needed to inspect the base point and one neighbor along every
    /// non-singleton binder. This is O(rank), independent of domain cardinality.
    pub fn corner_ordinals(&self) -> Result<Vec<usize>, StructuredIndexDomainError> {
        let scalar_count = self.validate()?;
        if scalar_count == 0 {
            return Ok(Vec::new());
        }
        let extents = self.extents()?;
        let strides = ordinal_strides_for_extents(&extents)?;
        let mut ordinals = Vec::with_capacity(1 + extents.len());
        ordinals.push(0);
        ordinals.extend(
            extents
                .into_iter()
                .zip(strides)
                .filter_map(|(extent, stride)| (extent > 1).then_some(stride)),
        );
        Ok(ordinals)
    }

    /// Lazily enumerate binder tuples in deterministic scalar-view order.
    pub fn index_tuple_iter(
        &self,
    ) -> Result<impl ExactSizeIterator<Item = Vec<i64>> + '_, StructuredIndexDomainError> {
        let scalar_count = self.validate()?;
        let extents = self.extents()?;
        let strides = if scalar_count == 0 {
            Vec::new()
        } else {
            ordinal_strides_for_extents(&extents)?
        };
        Ok((0..scalar_count).map(move |ordinal| {
            self.index_tuple_at_validated(ordinal, &extents, &strides)
                .expect("validated structured domain ordinal must produce coordinates")
        }))
    }

    pub fn index_tuples(&self) -> Result<Vec<Vec<i64>>, StructuredIndexDomainError> {
        let tuple_count = self.validate()?;
        let mut tuples = Vec::new();
        reserve_tuple_capacity(&mut tuples, tuple_count)?;
        tuples.extend(self.index_tuple_iter()?);
        Ok(tuples)
    }

    pub fn validate(&self) -> Result<usize, StructuredIndexDomainError> {
        let mut count = Some(1usize);
        for binder in &self.binders {
            let extent = binder.value_count()?;
            count = if extent == 0 || count == Some(0) {
                Some(0)
            } else {
                count.and_then(|count| count.checked_mul(extent))
            };
        }
        count.ok_or(StructuredIndexDomainError::ScalarCountOverflow)
    }

    fn index_tuple_at_validated(
        &self,
        ordinal: usize,
        extents: &[usize],
        strides: &[usize],
    ) -> Result<Vec<i64>, StructuredIndexDomainError> {
        let mut tuple = Vec::new();
        reserve_current_tuple_capacity(&mut tuple, self.binders.len())?;
        for ((binder, extent), stride) in self.binders.iter().zip(extents).zip(strides) {
            let position = (ordinal / stride) % extent;
            tuple.push(binder.value_at(position)?);
        }
        Ok(tuple)
    }
}

fn ordinal_strides_for_extents(
    extents: &[usize],
) -> Result<Vec<usize>, StructuredIndexDomainError> {
    let mut strides = vec![1usize; extents.len()];
    for index in (0..extents.len().saturating_sub(1)).rev() {
        strides[index] = strides[index + 1]
            .checked_mul(extents[index + 1])
            .ok_or(StructuredIndexDomainError::ScalarCountOverflow)?;
    }
    Ok(strides)
}

fn reserve_tuple_capacity(
    tuples: &mut Vec<Vec<i64>>,
    capacity: usize,
) -> Result<(), StructuredIndexDomainError> {
    tuples
        .try_reserve_exact(capacity)
        .map_err(|_| StructuredIndexDomainError::IndexTupleCapacityOverflow)
}

fn reserve_current_tuple_capacity(
    tuple: &mut Vec<i64>,
    capacity: usize,
) -> Result<(), StructuredIndexDomainError> {
    tuple
        .try_reserve_exact(capacity)
        .map_err(|_| StructuredIndexDomainError::IndexTupleCapacityOverflow)
}

impl StructuredIndexBinder {
    fn value_count(&self) -> Result<usize, StructuredIndexDomainError> {
        if self.step == 0 {
            return Err(StructuredIndexDomainError::ZeroStep {
                binder_id: self.id,
                display_name: self.display_name.clone(),
            });
        }
        let count = if self.step > 0 {
            self.positive_value_count()
        } else {
            self.negative_value_count()
        };
        usize::try_from(count).map_err(|_| StructuredIndexDomainError::ScalarCountOverflow)
    }

    fn positive_value_count(&self) -> u128 {
        if self.lower > self.upper {
            return 0;
        }
        let distance = (self.upper as i128 - self.lower as i128) as u128;
        let step = self.step as u128;
        distance / step + 1
    }

    fn negative_value_count(&self) -> u128 {
        if self.lower < self.upper {
            return 0;
        }
        let distance = (self.lower as i128 - self.upper as i128) as u128;
        let step = -(self.step as i128);
        distance / step as u128 + 1
    }

    fn value_at(&self, position: usize) -> Result<i64, StructuredIndexDomainError> {
        let offset = (self.step as i128) * (position as i128);
        i64::try_from(self.lower as i128 + offset).map_err(|_| {
            StructuredIndexDomainError::BinderValueOverflow {
                binder_id: self.id,
                display_name: self.display_name.clone(),
            }
        })
    }

    pub fn position_of(&self, value: i64) -> Result<Option<usize>, StructuredIndexDomainError> {
        let count = self.value_count()?;
        if count == 0 {
            return Ok(None);
        }
        let distance = value as i128 - self.lower as i128;
        let step = self.step as i128;
        if distance % step != 0 {
            return Ok(None);
        }
        let position = distance / step;
        if position < 0 {
            return Ok(None);
        }
        let position = usize::try_from(position)
            .map_err(|_| StructuredIndexDomainError::ScalarCountOverflow)?;
        Ok((position < count).then_some(position))
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum StructuredIndexDomainError {
    ZeroStep {
        binder_id: usize,
        display_name: String,
    },
    ScalarCountOverflow,
    BinderValueOverflow {
        binder_id: usize,
        display_name: String,
    },
    IndexTupleCapacityOverflow,
}

impl std::fmt::Display for StructuredIndexDomainError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::ZeroStep {
                binder_id,
                display_name,
            } => write!(
                f,
                "index binder `{display_name}` ({binder_id}) has zero step"
            ),
            Self::ScalarCountOverflow => {
                write!(f, "structured domain scalar count overflows usize")
            }
            Self::BinderValueOverflow {
                binder_id,
                display_name,
            } => write!(
                f,
                "index binder `{display_name}` ({binder_id}) value stepping overflows i64"
            ),
            Self::IndexTupleCapacityOverflow => {
                write!(
                    f,
                    "structured domain index tuple capacity exceeds host memory limits"
                )
            }
        }
    }
}

impl std::error::Error for StructuredIndexDomainError {}

#[cfg(test)]
mod tests {
    #[test]
    fn scalar_component_names_preserve_row_major_identity_and_empty_shapes() {
        assert_eq!(
            super::scalar_component_name("a.b", &[], 0).as_deref(),
            Some("a.b")
        );
        assert_eq!(
            super::scalar_component_name("a.b", &[2, 3], 0).as_deref(),
            Some("a.b[1,1]")
        );
        assert_eq!(
            super::scalar_component_name("a.b", &[2, 3], 3).as_deref(),
            Some("a.b[2,1]")
        );
        assert_eq!(
            super::scalar_component_name("a.b", &[2, 3], 5).as_deref(),
            Some("a.b[2,3]")
        );
        assert_eq!(super::scalar_component_name("a.b", &[2, 3], 6), None);
        assert_eq!(super::scalar_component_name("a.b", &[2, 0, 3], 0), None);
    }
    use super::*;

    #[test]
    fn structured_binder_wire_preserves_source_and_generated_identity() {
        for provenance in [
            crate::IndexBinderProvenance::Source(crate::DefId::new(23)),
            crate::IndexBinderProvenance::Generated,
        ] {
            let binder = StructuredIndexBinder {
                provenance,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: 2,
                step: 1,
            };
            let json = serde_json::to_string(&binder).unwrap();
            let binary = bincode::serialize(&binder).unwrap();
            assert_eq!(
                serde_json::from_str::<StructuredIndexBinder>(&json).unwrap(),
                binder
            );
            assert_eq!(
                bincode::deserialize::<StructuredIndexBinder>(&binary).unwrap(),
                binder
            );
            let reference = provenance.reference("i", crate::Span::DUMMY).unwrap();
            match provenance {
                crate::IndexBinderProvenance::Source(id) => {
                    assert_eq!(reference.target_def_id(), Some(id));
                    assert!(!reference.is_generated());
                }
                crate::IndexBinderProvenance::Generated => {
                    assert!(reference.is_generated());
                    assert_eq!(reference.target_def_id(), None);
                }
            }
        }
    }

    #[test]
    fn structured_binder_wire_requires_provenance() {
        let missing = r#"{"id":0,"display_name":"i","lower":1,"upper":2,"step":1}"#;
        assert!(
            serde_json::from_str::<StructuredIndexBinder>(missing)
                .unwrap_err()
                .to_string()
                .contains("missing field `provenance`")
        );
        let invalid = r#"{"provenance":{"Source":"0"},"id":0,"display_name":"i","lower":1,"upper":2,"step":1}"#;
        assert!(
            serde_json::from_str::<StructuredIndexBinder>(invalid)
                .unwrap_err()
                .to_string()
                .contains("resolved nonzero DefId")
        );
    }

    #[test]
    fn structured_index_domain_error_displays_zero_step() {
        let error = StructuredIndexDomainError::ZeroStep {
            binder_id: 3,
            display_name: "i".to_string(),
        };

        assert_eq!(error.to_string(), "index binder `i` (3) has zero step");
    }

    #[test]
    fn structured_index_domain_error_displays_scalar_count_overflow() {
        assert_eq!(
            StructuredIndexDomainError::ScalarCountOverflow.to_string(),
            "structured domain scalar count overflows usize"
        );
    }

    #[test]
    fn index_tuples_enumerates_cartesian_domain() {
        let domain = StructuredIndexDomain {
            binders: vec![
                StructuredIndexBinder {
                    provenance: crate::IndexBinderProvenance::Generated,
                    id: 0,
                    display_name: "i".to_string(),
                    lower: 1,
                    upper: 2,
                    step: 1,
                },
                StructuredIndexBinder {
                    provenance: crate::IndexBinderProvenance::Generated,
                    id: 1,
                    display_name: "j".to_string(),
                    lower: 3,
                    upper: 4,
                    step: 1,
                },
            ],
        };

        assert_eq!(
            domain.index_tuples(),
            Ok(vec![vec![1, 3], vec![1, 4], vec![2, 3], vec![2, 4]])
        );
    }

    #[test]
    fn index_tuples_rejects_zero_step() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: crate::IndexBinderProvenance::Generated,
                id: 7,
                display_name: "k".to_string(),
                lower: 1,
                upper: 3,
                step: 0,
            }],
        };

        assert_eq!(
            domain.index_tuples(),
            Err(StructuredIndexDomainError::ZeroStep {
                binder_id: 7,
                display_name: "k".to_string()
            })
        );
    }

    #[test]
    fn index_tuples_rejects_scalar_count_overflow() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: crate::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: i64::MIN,
                upper: i64::MAX,
                step: 1,
            }],
        };

        assert_eq!(
            domain.index_tuples(),
            Err(StructuredIndexDomainError::ScalarCountOverflow)
        );
    }

    #[test]
    fn ordinal_coordinates_support_reverse_and_non_unit_ranges() {
        let domain = StructuredIndexDomain {
            binders: vec![
                StructuredIndexBinder {
                    provenance: crate::IndexBinderProvenance::Generated,
                    id: 0,
                    display_name: "i".to_string(),
                    lower: 5,
                    upper: 1,
                    step: -2,
                },
                StructuredIndexBinder {
                    provenance: crate::IndexBinderProvenance::Generated,
                    id: 1,
                    display_name: "j".to_string(),
                    lower: 2,
                    upper: 8,
                    step: 3,
                },
            ],
        };

        assert_eq!(domain.extents(), Ok(vec![3, 3]));
        assert_eq!(domain.ordinal_strides(), Ok(vec![3, 1]));
        assert_eq!(domain.index_tuple_at(5), Ok(Some(vec![3, 8])));
        assert_eq!(domain.ordinal_of(&[3, 8]), Ok(Some(5)));
        assert_eq!(domain.ordinal_of(&[4, 8]), Ok(None));
        assert_eq!(domain.corner_ordinals(), Ok(vec![0, 3, 1]));
    }

    #[test]
    fn empty_domain_has_no_tuples_or_corners() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: crate::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 3,
                upper: 1,
                step: 1,
            }],
        };

        assert_eq!(domain.scalar_count(), Ok(0));
        assert_eq!(domain.index_tuple_at(0), Ok(None));
        assert_eq!(domain.ordinal_of(&[3]), Ok(None));
        assert_eq!(domain.corner_ordinals(), Ok(Vec::new()));
        assert_eq!(domain.index_tuple_iter().unwrap().next(), None);
    }

    #[test]
    fn distant_ordinal_is_computed_without_materializing_prefix() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: crate::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper: 1_000_000,
                step: 1,
            }],
        };

        assert_eq!(domain.index_tuple_at(999_999), Ok(Some(vec![1_000_000])));
        assert_eq!(domain.ordinal_of(&[1_000_000]), Ok(Some(999_999)));
    }

    #[test]
    fn affine_form_arithmetic_declines_overflow_and_rank_mismatch() {
        let maximum = AffineForm {
            constant: i64::MAX,
            coeffs: vec![i64::MAX],
        };
        let one = AffineForm {
            constant: 1,
            coeffs: vec![1],
        };
        let minimum = AffineForm {
            constant: i64::MIN,
            coeffs: vec![i64::MIN],
        };

        assert_eq!(maximum.checked_add(&one), None);
        assert_eq!(minimum.checked_neg(), None);
        assert_eq!(maximum.checked_scale(2), None);
        assert_eq!(
            one.checked_add(&AffineForm {
                constant: 1,
                coeffs: vec![1, 0],
            }),
            None
        );
    }

    fn access(var: &str, subscripts: Vec<AffineForm>) -> ArrayAccess {
        ArrayAccess {
            var: var.to_string(),
            subscripts,
        }
    }

    #[test]
    fn row_major_strides_are_inner_dimension_contiguous() {
        assert_eq!(row_major_strides(&[]), Some(Vec::<usize>::new()));
        assert_eq!(row_major_strides(&[4]), Some(vec![1]));
        assert_eq!(row_major_strides(&[3, 4]), Some(vec![4, 1]));
        assert_eq!(row_major_strides(&[2, 3, 4]), Some(vec![12, 4, 1]));
        assert_eq!(row_major_strides(&[2, usize::MAX, 2]), None);
    }

    #[test]
    fn row_major_coordinates_and_flattening_are_exact_inverses() {
        let extents = [2, 3, 4];
        for ordinal in 0..24 {
            let coordinates = row_major_coordinates(&extents, ordinal).unwrap();
            assert_eq!(flatten_coordinates(&extents, &coordinates), Some(ordinal));
        }
        assert_eq!(row_major_coordinates(&[], 0), Some(Vec::new()));
        assert_eq!(flatten_coordinates(&[], &[]), Some(0));
        assert_eq!(row_major_coordinates(&[2, 0, 3], 0), None);
        assert_eq!(row_major_coordinates(&[2, 3], 6), None);
        assert_eq!(flatten_coordinates(&[2, 3], &[2, 0]), None);
        assert_eq!(flatten_coordinates(&[2, 3], &[1]), None);
    }

    #[test]
    fn row_major_strides_compose_with_binder_index_strides() {
        // u[NX, NY] with NX=5, NY=4: a unit i-step moves the index by NY=4,
        // a unit j-step by 1 -- exactly what binder_index_strides recovers.
        let memory_strides = row_major_strides(&[5, 4]).unwrap();
        let u_ij = access(
            "u",
            vec![
                AffineForm {
                    constant: 0,
                    coeffs: vec![1, 0],
                },
                AffineForm {
                    constant: 0,
                    coeffs: vec![0, 1],
                },
            ],
        );
        assert_eq!(
            u_ij.binder_index_strides(&memory_strides, 2),
            Some(vec![4, 1])
        );
    }

    #[test]
    fn binder_index_strides_for_2d_stencil_offsets() {
        // A 2-D field `u[NX, NY]` is row-major, so a unit step of binder i (the
        // outer subscript) moves the flat index by NY and a unit step of binder j
        // by 1. The +1 offset in u[i+1, j] must not change the stride.
        let memory_strides = [4, 1]; // NY = 4
        let u_ij = access(
            "u",
            vec![
                AffineForm {
                    constant: 0,
                    coeffs: vec![1, 0],
                },
                AffineForm {
                    constant: 0,
                    coeffs: vec![0, 1],
                },
            ],
        );
        let u_ip1_j = access(
            "u",
            vec![
                AffineForm {
                    constant: 1,
                    coeffs: vec![1, 0],
                },
                AffineForm {
                    constant: 0,
                    coeffs: vec![0, 1],
                },
            ],
        );
        assert_eq!(
            u_ij.binder_index_strides(&memory_strides, 2),
            Some(vec![4, 1])
        );
        assert_eq!(
            u_ip1_j.binder_index_strides(&memory_strides, 2),
            Some(vec![4, 1])
        );
    }

    #[test]
    fn binder_index_strides_account_for_scaled_subscripts() {
        // A `2*i` outer subscript doubles the per-i stride.
        let memory_strides = [4, 1];
        let scaled = access(
            "u",
            vec![
                AffineForm {
                    constant: 0,
                    coeffs: vec![2, 0],
                },
                AffineForm {
                    constant: 0,
                    coeffs: vec![0, 1],
                },
            ],
        );
        assert_eq!(
            scaled.binder_index_strides(&memory_strides, 2),
            Some(vec![8, 1])
        );
    }

    #[test]
    fn binder_index_strides_sum_across_subscript_dimensions() {
        // A coupled access u[i + j, j]: binder j appears in BOTH subscript
        // dimensions, so its stride sums both contributions (4*1 + 1*1 = 5),
        // while binder i appears only in the outer dimension (4).
        let memory_strides = [4, 1];
        let coupled = access(
            "u",
            vec![
                AffineForm {
                    constant: 0,
                    coeffs: vec![1, 1],
                }, // i + j
                AffineForm {
                    constant: 0,
                    coeffs: vec![0, 1],
                }, // j
            ],
        );
        assert_eq!(
            coupled.binder_index_strides(&memory_strides, 2),
            Some(vec![4, 5])
        );
    }

    #[test]
    fn binder_index_strides_zero_for_binder_free_access() {
        // A boundary access at a fixed index (e.g. u[NX, j]) has no i-stride.
        let memory_strides = [4, 1];
        let boundary = access(
            "u",
            vec![
                AffineForm {
                    constant: 6,
                    coeffs: vec![0, 0],
                },
                AffineForm {
                    constant: 0,
                    coeffs: vec![0, 1],
                },
            ],
        );
        assert_eq!(
            boundary.binder_index_strides(&memory_strides, 2),
            Some(vec![0, 1])
        );
    }

    #[test]
    fn binder_index_strides_decline_invalid_shape_and_overflow() {
        let wrong_rank = access(
            "u",
            vec![AffineForm {
                constant: 0,
                coeffs: vec![1, 0],
            }],
        );
        assert_eq!(wrong_rank.binder_index_strides(&[4, 1], 2), None);

        let overflowing = access(
            "u",
            vec![AffineForm {
                constant: 0,
                coeffs: vec![i64::MAX],
            }],
        );
        assert_eq!(overflowing.binder_index_strides(&[usize::MAX], 1), None);
    }
}

#[cfg(test)]
#[test]
fn binder_prefix_projection_empty_suffix_has_no_body_scalar() {
    assert_eq!(
        ComprehensionScalarView::BinderPrefixProjection { binder_count: 1 }.body_scalar(0, &[2, 0]),
        None
    );
}

#[cfg(test)]
#[test]
fn empty_domain_with_huge_extents_enumerates_no_points_in_any_order() {
    let binder = |id, lower, upper| StructuredIndexBinder {
        provenance: IndexBinderProvenance::Generated,
        id,
        display_name: format!("i{id}"),
        lower,
        upper,
        step: 1,
    };
    for binders in [
        vec![
            binder(0, 2, 1),
            binder(1, 1, i64::MAX),
            binder(2, 1, i64::MAX),
        ],
        vec![
            binder(0, 1, i64::MAX),
            binder(1, 1, i64::MAX),
            binder(2, 2, 1),
        ],
    ] {
        let domain = StructuredIndexDomain { binders };
        assert_eq!(domain.validate(), Ok(0));
        assert_eq!(domain.index_tuple_iter().unwrap().len(), 0);
        assert_eq!(domain.ordinal_of(&[1, 1, 1]).unwrap(), None);
    }
}
