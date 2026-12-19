//! Derive one constant stride across a ranked row-major slice.
use serde::Serialize;

use super::super::{SolveOperation, SolveTensorViewAxis, SolveValueType};

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct Span {
    offset: u32,
    step: u32,
    indices: Vec<DynamicIndex>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct DynamicIndex {
    register: usize,
    extent: u32,
    stride: u32,
}

impl Span {
    pub(super) fn of(types: &[SolveValueType], operation: &SolveOperation) -> Option<Self> {
        match operation {
            SolveOperation::UpdateSlice {
                aggregate,
                value,
                origin,
                ..
            }
            | SolveOperation::ProjectSlice {
                destination: value,
                aggregate,
                origin,
            } => Self::derive(
                types[aggregate.index()].dimensions(),
                origin
                    .iter()
                    .copied()
                    .zip(types[value.index()].dimensions().iter().copied())
                    .map(|(origin, extent)| SolveTensorViewAxis::Span { origin, extent }),
            ),
            SolveOperation::UpdateView {
                aggregate, axes, ..
            }
            | SolveOperation::ProjectView {
                aggregate, axes, ..
            } => Self::derive(types[aggregate.index()].dimensions(), axes.iter().copied()),
            _ => None,
        }
    }

    pub(super) fn is_contiguous(&self) -> bool {
        self.step == 1
    }

    fn derive(
        shape: &[u32],
        axes: impl ExactSizeIterator<Item = SolveTensorViewAxis> + DoubleEndedIterator,
    ) -> Option<Self> {
        if shape.len() != axes.len() {
            return None;
        }
        let (mut offset, mut covered, mut stride, mut step) = (0u32, 1u32, 1u32, 1u32);
        let mut indices = Vec::new();
        for (extent, axis) in shape.iter().copied().zip(axes).rev() {
            match axis {
                SolveTensorViewAxis::Index(register) => indices.push(DynamicIndex {
                    register: register.index(),
                    extent,
                    stride,
                }),
                SolveTensorViewAxis::Span { origin, extent } => {
                    step = span_step(extent, covered, stride, step)?;
                    offset = offset.checked_add(origin.checked_mul(stride)?)?;
                    covered = covered.checked_mul(extent)?;
                }
                // A window is a runtime offset whose largest valid start is
                // `extent - window + 1`, over `window` retained elements.
                SolveTensorViewAxis::Window {
                    start,
                    extent: window,
                } => {
                    indices.push(DynamicIndex {
                        register: start.index(),
                        extent: extent.checked_sub(window)?.checked_add(1)?,
                        stride,
                    });
                    step = span_step(window, covered, stride, step)?;
                    covered = covered.checked_mul(window)?;
                }
            }
            stride = stride.checked_mul(extent)?;
        }
        indices.reverse();
        Some(Self {
            offset,
            step,
            indices,
        })
    }
}

fn span_step(extent: u32, covered: u32, stride: u32, step: u32) -> Option<u32> {
    if extent <= 1 {
        Some(step)
    } else if covered == 1 {
        Some(stride)
    } else {
        (stride == covered.checked_mul(step)?).then_some(step)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn row_major_spans_require_one_stride_across_rows() {
        fn axis(origin: u32, extent: u32) -> SolveTensorViewAxis {
            SolveTensorViewAxis::Span { origin, extent }
        }

        let shape = [4, 4];
        for (axes, offset, step) in [
            ([axis(1, 2), axis(0, 4)], 4, 1),
            ([axis(0, 4), axis(2, 1)], 2, 4),
        ] {
            let span = Span::derive(&shape, axes.into_iter()).unwrap();
            assert_eq!((span.offset, span.step), (offset, step));
        }
        assert!(Span::derive(&shape, [axis(1, 2), axis(1, 2)].into_iter()).is_none());
    }
}
