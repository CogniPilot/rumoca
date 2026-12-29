//! Where each element of a reshaped or assembled value comes from: an
//! element of an operand, an exact value, or nothing known.

use super::super::{SolveRegisterId, SolveValueType, promoted_concatenate_dimensions};

#[derive(Debug, Clone, Copy)]
pub(in crate::typed_program::program) enum Source {
    Element(SolveRegisterId, usize),
    Exact(f64),
    Unknown,
}

fn product(extents: &[u32]) -> usize {
    extents.iter().map(|&extent| extent as usize).product()
}

pub(super) fn transpose(operand: SolveRegisterId, dimensions: &[u32]) -> Option<Vec<Source>> {
    let [rows, columns, trailing @ ..] = dimensions else {
        return None;
    };
    let (rows, columns, width) = (*rows as usize, *columns as usize, product(trailing));
    let cell = |index: usize| {
        let (cell, part) = (index / width.max(1), index % width.max(1));
        let (column, row) = (cell / rows.max(1), cell % rows.max(1));
        Source::Element(operand, (row * columns + column) * width + part)
    };
    Some((0..rows * columns * width).map(cell).collect())
}

pub(super) fn identity(dimensions: &[u32]) -> Vec<Source> {
    let columns = dimensions.get(1).copied().unwrap_or(0) as usize;
    let cell = |index: usize| {
        let diagonal = index / columns.max(1) == index % columns.max(1);
        Source::Exact(f64::from(u8::from(diagonal)))
    };
    (0..product(dimensions)).map(cell).collect()
}

pub(super) fn diagonal(operand: SolveRegisterId, extent: usize) -> Vec<Source> {
    let cell = |index: usize| match index / extent.max(1) == index % extent.max(1) {
        true => Source::Element(operand, index / extent.max(1)),
        false => Source::Exact(0.0),
    };
    (0..extent * extent).map(cell).collect()
}

pub(super) fn fill(value: SolveRegisterId, count: usize) -> Vec<Source> {
    vec![Source::Element(value, 0); count]
}

/// The elements of `parts`, each `(register, element count)`, in order.
pub(super) fn aggregate(parts: impl IntoIterator<Item = (SolveRegisterId, usize)>) -> Vec<Source> {
    parts
        .into_iter()
        .flat_map(|(register, count)| (0..count).map(move |index| Source::Element(register, index)))
        .collect()
}

pub(in crate::typed_program::program) fn concatenate(
    types: &[SolveValueType],
    destination: SolveRegisterId,
    axis: usize,
    operands: &[SolveRegisterId],
) -> Option<Vec<Source>> {
    let dimensions = types[destination.index()].dimensions();
    let parts: Vec<_> = operands
        .iter()
        .map(|&id| {
            let promoted = promoted_concatenate_dimensions(&types[id.index()], dimensions.len());
            (id, promoted[axis] as usize)
        })
        .collect();
    let inner = product(dimensions.get(axis + 1..)?);
    let outer = product(dimensions.get(..axis)?);
    let mut sources = Vec::with_capacity(product(dimensions));
    for block in 0..outer {
        for &(operand, extent) in &parts {
            let width = extent * inner;
            sources
                .extend((0..width).map(|offset| Source::Element(operand, block * width + offset)));
        }
    }
    Some(sources)
}

pub(super) fn slice(
    aggregate: SolveRegisterId,
    source: &[u32],
    target: &[u32],
    origin: &[u32],
) -> Vec<Source> {
    let cell = |index: usize| {
        let coordinate = coordinate_of(target, index)
            .into_iter()
            .zip(origin)
            .map(|(coordinate, &origin)| coordinate + i64::from(origin));
        row_major_offset(source, coordinate)
            .map_or(Source::Unknown, |offset| Source::Element(aggregate, offset))
    };
    (0..product(target)).map(cell).collect()
}

fn coordinate_of(dimensions: &[u32], mut index: usize) -> Vec<i64> {
    let mut coordinate = vec![0i64; dimensions.len()];
    for (axis, &extent) in dimensions.iter().enumerate().rev() {
        let extent = (extent as usize).max(1);
        coordinate[axis] = (index % extent) as i64;
        index /= extent;
    }
    coordinate
}

/// The row-major offset of zero-based `coordinates`, when each lies inside
/// its axis.
pub(in crate::typed_program::program) fn row_major_offset(
    dimensions: &[u32],
    coordinates: impl IntoIterator<Item = i64>,
) -> Option<usize> {
    let mut offset = 0usize;
    let mut axes = 0usize;
    for (&extent, coordinate) in dimensions.iter().zip(coordinates) {
        let coordinate = usize::try_from(coordinate)
            .ok()
            .filter(|&c| c < extent as usize)?;
        offset = offset
            .checked_mul(extent as usize)?
            .checked_add(coordinate)?;
        axes += 1;
    }
    (axes == dimensions.len()).then_some(offset)
}
