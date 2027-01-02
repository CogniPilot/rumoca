//! Point queries for affine output images with separable axis strides.

use super::{
    StructuredIndexDomain, TensorOutputMap, TensorOutputMapError, aggregate_affine_index_strides,
    domain_error,
};

/// An injective output image ordered by the source domain, including gaps and
/// axis permutations. Stores one coordinate descriptor per varying axis.
#[derive(Debug, Clone)]
pub struct AffineOutputOrdinalImage {
    minimum: usize,
    count: usize,
    axes: Box<[Axis]>,
}

#[derive(Debug, Clone)]
struct Axis {
    extent: usize,
    domain_stride: usize,
    output_stride: usize,
    reversed: bool,
}

impl TensorOutputMap {
    /// Check that every varying axis strides beyond the full span of the
    /// smaller axes. This permits an exact inverse without storing any lanes.
    /// Other injective affine images may still use the general output map.
    pub fn checked_ordinal_image(
        &self,
        domain: &StructuredIndexDomain,
    ) -> Result<Option<AffineOutputOrdinalImage>, TensorOutputMapError> {
        let bounds = self.output_span(domain)?;
        if bounds.is_empty() {
            return Ok(None);
        }
        let extents = domain.extents().map_err(domain_error)?;
        let domain_strides = domain.ordinal_strides().map_err(domain_error)?;
        let strides = aggregate_affine_index_strides(&self.strides, extents.len())?;
        let mut axes = extents
            .into_iter()
            .zip(domain_strides)
            .zip(strides)
            .filter(|&((extent, _), _)| extent > 1)
            .map(|((extent, domain_stride), stride)| {
                let output_stride = usize::try_from(stride.unsigned_abs())
                    .map_err(|_| TensorOutputMapError::OutputIndexOverflow)?;
                Ok(Axis {
                    extent,
                    domain_stride,
                    output_stride,
                    reversed: stride < 0,
                })
            })
            .collect::<Result<Vec<_>, _>>()?;
        axes.sort_unstable_by_key(|axis| axis.output_stride);
        let mut span = 0;
        for axis in &axes {
            if axis.output_stride <= span {
                return Ok(None);
            }
            // Each positive contribution fits within the checked output span.
            span += axis.output_stride * (axis.extent - 1);
        }
        Ok(Some(AffineOutputOrdinalImage {
            minimum: bounds.start,
            count: domain.scalar_count().map_err(domain_error)?,
            axes: axes.into_boxed_slice(),
        }))
    }
}

impl AffineOutputOrdinalImage {
    pub(crate) fn len(&self) -> usize {
        self.count
    }

    pub(crate) fn intervals(&self) -> impl Iterator<Item = std::ops::RangeInclusive<usize>> + '_ {
        let mut width = 1;
        let dense_axes = self
            .axes
            .iter()
            .take_while(|axis| {
                if axis.output_stride != width {
                    return false;
                }
                width *= axis.extent;
                true
            })
            .count();
        let sparse_axes = &self.axes[dense_axes..];
        (0..self.count / width).map(move |mut ordinal| {
            let mut start = self.minimum;
            for axis in sparse_axes {
                start += (ordinal % axis.extent) * axis.output_stride;
                ordinal /= axis.extent;
            }
            start..=start + width - 1
        })
    }

    /// Owning ordinal-run iterator. Its ascending order follows separable
    /// strides, and its memory is the image's rank, not its cardinality.
    pub(super) fn into_intervals(self) -> AffineOutputIntervals {
        let mut width = 1;
        let dense_axes = self
            .axes
            .iter()
            .take_while(|axis| {
                if axis.output_stride != width {
                    return false;
                }
                width *= axis.extent;
                true
            })
            .count();
        AffineOutputIntervals {
            image: self,
            dense_axes,
            width,
            ordinal: 0,
        }
    }

    pub fn output_at(&self, ordinal: usize) -> Option<usize> {
        (ordinal < self.count).then(|| self.output_in_range(ordinal))
    }

    /// Every output in the source domain's ordinal order, including gaps.
    pub(crate) fn outputs(&self) -> impl Iterator<Item = usize> + '_ {
        (0..self.count).map(|ordinal| self.output_in_range(ordinal))
    }

    fn output_in_range(&self, ordinal: usize) -> usize {
        let offset = self
            .axes
            .iter()
            .map(|axis| {
                let digit = (ordinal / axis.domain_stride) % axis.extent;
                axis.oriented_digit(digit) * axis.output_stride
            })
            .sum::<usize>();
        self.minimum + offset
    }

    pub fn ordinal_of(&self, output: usize) -> Option<usize> {
        let mut remaining = output.checked_sub(self.minimum)?;
        let mut ordinal = 0;
        for axis in self.axes.iter().rev() {
            let digit = remaining / axis.output_stride;
            if digit >= axis.extent {
                return None;
            }
            remaining %= axis.output_stride;
            ordinal += axis.oriented_digit(digit) * axis.domain_stride;
        }
        (remaining == 0).then_some(ordinal)
    }
}

pub(super) struct AffineOutputIntervals {
    image: AffineOutputOrdinalImage,
    dense_axes: usize,
    width: usize,
    ordinal: usize,
}

impl Iterator for AffineOutputIntervals {
    type Item = std::ops::Range<usize>;
    fn next(&mut self) -> Option<Self::Item> {
        if self.ordinal >= self.image.count / self.width {
            return None;
        }
        let mut ordinal = self.ordinal;
        self.ordinal += 1;
        let mut start = self.image.minimum;
        for axis in &self.image.axes[self.dense_axes..] {
            start += (ordinal % axis.extent) * axis.output_stride;
            ordinal /= axis.extent;
        }
        // The checked image's enclosing half-open span established that
        // one-past-end fits usize, including the final dense run.
        Some(start..start + self.width)
    }
}

impl Axis {
    fn oriented_digit(&self, digit: usize) -> usize {
        if self.reversed {
            self.extent - 1 - digit
        } else {
            digit
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::AffineStencilIndexStrideTerm;
    use rumoca_core::{IndexBinderProvenance, StructuredIndexBinder};

    #[test]
    fn dense_ordered_range_refuses_the_same_rows_in_reverse_order() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: 3,
                step: 1,
            }],
        };
        let dense = TensorOutputMap::dense_contiguous(5, &domain).unwrap();
        assert_eq!(dense.dense_ordered_range(&domain), Ok(Some(5..8)));

        let reverse = TensorOutputMap {
            start: 7,
            strides: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: -1,
            }],
        };
        assert_eq!(reverse.output_span(&domain), Ok(5..8));
        assert_eq!(reverse.dense_ordered_range(&domain), Ok(None));

        let overflow = TensorOutputMap {
            start: usize::MAX,
            ..dense
        };
        assert_eq!(
            overflow.dense_ordered_range(&domain),
            Err(TensorOutputMapError::OutputIndexOverflow)
        );
    }

    #[test]
    fn ordinal_image_keeps_reversed_axes_and_gaps() {
        let domain = StructuredIndexDomain {
            binders: (0..2)
                .map(|id| StructuredIndexBinder {
                    provenance: IndexBinderProvenance::Generated,
                    id,
                    display_name: format!("i{id}"),
                    lower: 1,
                    upper: 3,
                    step: 1,
                })
                .collect(),
        };
        let mut map = TensorOutputMap {
            start: 3,
            strides: vec![
                AffineStencilIndexStrideTerm {
                    dimension: 0,
                    stride: -1,
                },
                AffineStencilIndexStrideTerm {
                    dimension: 1,
                    stride: 5,
                },
            ],
        };
        let image = map.checked_ordinal_image(&domain).unwrap().unwrap();
        assert_eq!(
            image.intervals().collect::<Vec<_>>(),
            [1..=3, 6..=8, 11..=13]
        );
        for (point, output) in map.output_indices(&domain).unwrap().into_iter().enumerate() {
            assert_eq!(image.output_at(point), Some(output));
            assert_eq!(image.ordinal_of(output), Some(point));
        }
        for hole in [0, 4, 5, 9, 14] {
            assert_eq!(image.ordinal_of(hole), None);
        }
        assert_eq!(image.output_at(9), None);
        map.strides[1].stride = 2;
        assert!(map.checked_ordinal_image(&domain).unwrap().is_none());
    }

    #[test]
    fn ordinal_image_refuses_an_invalid_domain_with_its_binder_identity() {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: IndexBinderProvenance::Generated,
                id: 7,
                display_name: "lane".into(),
                lower: 1,
                upper: 3,
                step: 0,
            }],
        };
        let map = TensorOutputMap {
            start: 0,
            strides: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 1,
            }],
        };
        assert!(matches!(
            map.checked_ordinal_image(&domain),
            Err(TensorOutputMapError::StructuredIndexDomain {
                error: rumoca_core::StructuredIndexDomainError::ZeroStep {
                    binder_id: 7,
                    display_name,
                },
            }) if display_name == "lane"
        ));
    }
}
