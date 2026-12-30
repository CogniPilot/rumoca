//! Address a checked tensor view once per operation, including all dynamic
//! index checks. A slice is a view with a fixed span on every axis.

use super::{CompileError, IntCC, ProgramLowerer, Value, ValueLocation, solve, types};
use cranelift_codegen::ir::InstBuilder;
use solve::SolveTensorViewAxis as Axis;

/// An ordinary access exits on the first invalid axis. SelectElement
/// instead combines unresolved axes into a single fallback predicate.
pub(super) enum Bounds<'a> {
    Require,
    Select(&'a mut Option<Value>),
}

pub(super) enum Transfer {
    Read,
    Write,
}

pub(super) fn slice_axes(part: &ValueLocation, origin: &[u32]) -> Result<Vec<Axis>, CompileError> {
    let dimensions = part.value_type.dimensions();
    if origin.len() != dimensions.len() {
        return Err(CompileError::Backend(
            "checked tensor slice rank differs".into(),
        ));
    }
    Ok(origin
        .iter()
        .zip(dimensions)
        .map(|(&origin, &extent)| Axis::Span { origin, extent })
        .collect())
}

/// A varying coordinate occupies one axis in the packed part and one
/// (possibly different) axis in the full tensor.
struct ViewCoordinate {
    extent: i64,
    packed: i64,
    tensor: i64,
}

fn strides(dimensions: &[u32]) -> Result<Vec<usize>, CompileError> {
    let dimensions = dimensions.iter().map(|&n| n as usize).collect::<Vec<_>>();
    rumoca_core::row_major_strides(&dimensions)
        .ok_or_else(|| CompileError::Backend("tensor coordinate stride overflows".into()))
}

impl ProgramLowerer<'_, '_> {
    /// One-based dynamic coordinates share the same bounds and first-fault
    /// semantics across element reads, functional updates, and windows.
    fn dynamic_axis(
        &mut self,
        index: solve::SolveRegisterId,
        extent: u32,
        bounds: &mut Bounds<'_>,
    ) -> Result<Value, CompileError> {
        let location = self.register(index)?.clone();
        let zero = self.builder.ins().iconst(types::I64, 0);
        let one_based = self.load_scalar(&location, zero)?;
        let coordinate = self.builder.ins().iadd_imm(one_based, -1);
        if self
            .intervals
            .register(index)
            .is_some_and(|range| range.within(1, i64::from(extent)))
        {
            return Ok(coordinate);
        }
        // The full unsigned range above a u32 extent includes every
        // negative coordinate and the wrapped predecessor of i64::MIN.
        let valid =
            self.builder
                .ins()
                .icmp_imm(IntCC::UnsignedLessThan, coordinate, i64::from(extent));
        match bounds {
            Bounds::Require => {
                let source = self.operation();
                super::super::super::native_fault::checked_index(
                    self.module,
                    self.builder,
                    (valid, one_based, extent),
                    source,
                )?;
            }
            Bounds::Select(mask) => {
                **mask = Some(mask.map_or(valid, |old| self.builder.ins().band(old, valid)));
            }
        }
        Ok(coordinate)
    }

    pub(super) fn dynamic_row_major_offset(
        &mut self,
        dimensions: &[u32],
        indices: &[solve::SolveRegisterId],
        mut bounds: Bounds<'_>,
    ) -> Result<Value, CompileError> {
        if dimensions.len() != indices.len() {
            return Err(CompileError::Backend(
                "checked dynamic projection rank differs".into(),
            ));
        }
        let mut offset = self.builder.ins().iconst(types::I64, 0);
        for (&extent, &index) in dimensions.iter().zip(indices) {
            let coordinate = self.dynamic_axis(index, extent, &mut bounds)?;
            offset = self.builder.ins().imul_imm(offset, i64::from(extent));
            offset = self.builder.ins().iadd(offset, coordinate);
        }
        Ok(offset)
    }

    fn view_layout(
        &mut self,
        tensor: &[u32],
        part: &[u32],
        axes: &[Axis],
    ) -> Result<(Value, Vec<ViewCoordinate>), CompileError> {
        if axes.len() != tensor.len() {
            return Err(CompileError::Backend(
                "checked tensor view rank differs".into(),
            ));
        }
        let mut origin = self.builder.ins().iconst(types::I64, 0);
        let mut packed = part.iter().zip(strides(part)?);
        let mut coordinates = Vec::with_capacity(part.len());
        for ((axis, &width), stride) in axes.iter().zip(tensor).zip(strides(tensor)?) {
            let (start, extent) = match *axis {
                Axis::Index(index) => (Some((index, width)), None),
                Axis::Window { start, extent } => {
                    (Some((start, window_starts(width, extent)?)), Some(extent))
                }
                Axis::Span {
                    origin: start,
                    extent,
                } => {
                    origin = self
                        .builder
                        .ins()
                        .iadd_imm(origin, i64::from(start) * stride as i64);
                    (None, Some(extent))
                }
            };
            if let Some((register, bound)) = start {
                let base = self.dynamic_axis(register, bound, &mut Bounds::Require)?;
                let distance = self.builder.ins().imul_imm(base, stride as i64);
                origin = self.builder.ins().iadd(origin, distance);
            }
            let Some(extent) = extent else { continue };
            let Some((&size, step)) = packed.next() else {
                return Err(view_shape_error());
            };
            if size != extent {
                return Err(view_shape_error());
            }
            if extent > 1 {
                coordinates.push(ViewCoordinate {
                    extent: i64::from(size),
                    packed: step as i64,
                    tensor: stride as i64,
                });
            }
        }
        if packed.next().is_some() {
            return Err(view_shape_error());
        }
        Ok((origin, coordinates))
    }

    pub(super) fn transfer_view(
        &mut self,
        tensor: &ValueLocation,
        part: &ValueLocation,
        axes: &[Axis],
        direction: Transfer,
    ) -> Result<(), CompileError> {
        let count = part.value_type.scalar_count();
        if count == 0 {
            return Ok(());
        }
        let (origin, coordinates) = self.view_layout(
            tensor.value_type.dimensions(),
            part.value_type.dimensions(),
            axes,
        )?;
        if coordinates.iter().all(|axis| axis.tensor == axis.packed) {
            crate::expansion::path("contiguous-view");
            let segment = ValueLocation {
                base: tensor.base,
                cell: 0,
                value_type: part.value_type.clone(),
            };
            let address = self.cell_address(self.base(tensor)?, tensor.cell, origin);
            let packed = self.base(part)?;
            return match direction {
                Transfer::Read => self.copy_between_bases(&segment, part, address, packed),
                Transfer::Write => self.copy_between_bases(part, &segment, packed, address),
            };
        }
        self.for_each_element(count, |this, ordinal| {
            let mut offset = origin;
            for axis in &coordinates {
                let quotient = this.builder.ins().udiv_imm(ordinal, axis.packed);
                let index = this.builder.ins().urem_imm(quotient, axis.extent);
                let distance = this.builder.ins().imul_imm(index, axis.tensor);
                offset = this.builder.ins().iadd(offset, distance);
            }
            let (src, from, dst, to) = match direction {
                Transfer::Read => (tensor, offset, part, ordinal),
                Transfer::Write => (part, ordinal, tensor, offset),
            };
            let value = this.load_scalar(src, from)?;
            this.store_scalar(dst, to, value)
        })
    }
}

fn view_shape_error() -> CompileError {
    CompileError::Backend("checked tensor view shape differs".into())
}

/// How many starts a window of `extent` has on an axis of `aggregate_extent`:
/// valid one-based starts are 1 ..= aggregate_extent - extent + 1.
fn window_starts(aggregate_extent: u32, extent: u32) -> Result<u32, CompileError> {
    aggregate_extent
        .checked_sub(extent)
        .and_then(|room| room.checked_add(1))
        .ok_or_else(|| CompileError::Backend("tensor view window exceeds its axis".into()))
}
