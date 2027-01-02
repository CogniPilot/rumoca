//! Reads, initialization and storage permutations over element-major lane groups.

use super::{TypedRow, render_err};
use rumoca_ir_solve::{self as solve, LinearOp, Reg};

impl TypedRow<'_, '_> {
    pub(super) fn tensor_layout(&mut self, op: &LinearOp) -> Result<(), minijinja::Error> {
        match *op {
            LinearOp::TensorTranspose {
                dst_start,
                src_start,
                rows,
                columns,
                element_width,
                lanes,
            } => self.transpose(dst_start, src_start, rows, columns, element_width, lanes),
            LinearOp::TensorConcatenate {
                dst_start,
                ref sources,
                ref dimensions,
                axis,
                lanes,
            } => self.concatenate(dst_start, sources, dimensions, axis, lanes),
            LinearOp::TensorUpdate {
                dst_start,
                base_start,
                value_start,
                ref dimensions,
                ref subscripts,
                lanes,
            } => self.update(
                dst_start,
                base_start,
                value_start,
                dimensions,
                subscripts,
                lanes,
            ),
            LinearOp::TensorFill {
                dst_start,
                value_start,
                count,
                lanes,
            } => self.fill(dst_start, value_start, count, lanes),
            LinearOp::TensorIdentity {
                dst_start,
                size,
                lanes,
            } => self.identity(dst_start, size, lanes),
            LinearOp::TensorLoad {
                dst_start,
                input,
                input_start,
                count,
                seed_start,
                lanes,
            } => self.load(dst_start, input, input_start, count, seed_start, lanes),
            ref other => Err(render_err(format!(
                "unsupported solve LinearOp: {}",
                other.kind_name()
            ))),
        }
    }

    fn transpose(
        &mut self,
        dst_start: Reg,
        src_start: Reg,
        rows: usize,
        columns: usize,
        element_width: usize,
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        let value_width = element_width
            .checked_mul(lanes)
            .ok_or_else(|| render_err("tensor-transpose value width overflows"))?;
        for row in 0..rows {
            for column in 0..columns {
                for value_offset in 0..value_width {
                    let dst = dst_start
                        + ((row * columns + column) * value_width + value_offset) as solve::Reg;
                    let src = src_start
                        + ((column * rows + row) * value_width + value_offset) as solve::Reg;
                    let value = self.read(src, "tensor-transpose source register")?;
                    self.write(dst, "tensor-transpose destination register", value)?;
                }
            }
        }
        Ok(())
    }

    fn concatenate(
        &mut self,
        dst_start: Reg,
        sources: &[solve::TensorConcatenateSource],
        dimensions: &[u32],
        axis: usize,
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        let inner = dimensions[axis + 1..]
            .iter()
            .fold(1usize, |count, extent| count * *extent as usize);
        let result_axis = dimensions[axis] as usize;
        let mut axis_offset = 0usize;
        for source in sources {
            let source_axis = source.dimensions[axis] as usize;
            let source_count = source
                .dimensions
                .iter()
                .fold(1usize, |count, extent| count * *extent as usize);
            let source_block = source_axis * inner;
            for element in 0..source_count {
                let outer = element / source_block;
                let within = element % source_block;
                let destination = outer * result_axis * inner + axis_offset * inner + within;
                for lane in 0..lanes {
                    let value = self.read(
                        source.start + (element * lanes + lane) as solve::Reg,
                        "tensor-concatenate source register",
                    )?;
                    self.write(
                        dst_start + (destination * lanes + lane) as solve::Reg,
                        "tensor-concatenate destination register",
                        value,
                    )?;
                }
            }
            axis_offset += source_axis;
        }
        Ok(())
    }

    fn fill(
        &mut self,
        dst_start: Reg,
        value_start: Reg,
        count: usize,
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        for element in 0..count {
            for lane in 0..lanes {
                let value = self.read(
                    value_start + lane as solve::Reg,
                    "tensor-fill value register",
                )?;
                self.write(
                    dst_start + (element * lanes + lane) as solve::Reg,
                    "tensor-fill destination register",
                    value,
                )?;
            }
        }
        Ok(())
    }

    fn identity(
        &mut self,
        dst_start: Reg,
        size: usize,
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        let dialect = self.dialect;
        for row in 0..size {
            for column in 0..size {
                for lane in 0..lanes {
                    let value =
                        dialect.format_const(u8::from(lane == 0 && row == column).to_string());
                    self.write(
                        dst_start + ((row * size + column) * lanes + lane) as solve::Reg,
                        "tensor-identity destination register",
                        value,
                    )?;
                }
            }
        }
        Ok(())
    }

    fn load(
        &mut self,
        dst_start: Reg,
        input: solve::TensorInputKind,
        input_start: usize,
        count: usize,
        seed_start: Option<usize>,
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        let cfg = self.cfg;
        let dialect = self.dialect;
        for element in 0..count {
            let input_index = input_start.checked_add(element).ok_or_else(|| {
                render_err("tensor-load input index overflow in solve-row output")
            })?;
            let primal = match input {
                solve::TensorInputKind::Y => cfg.y_access(input_index),
                solve::TensorInputKind::P => cfg.p_access(input_index),
            };
            self.write(
                dst_start + (element * lanes) as solve::Reg,
                "tensor-load primal destination register",
                primal,
            )?;
            for lane in 1..lanes {
                let tangent = if let Some(seed_start) = seed_start {
                    // Element-major tangent seeds: `lanes - 1` per element.
                    let seed_index = seed_start
                        .checked_add(element)
                        .and_then(|index| index.checked_mul(lanes - 1))
                        .and_then(|index| index.checked_add(lane - 1))
                        .ok_or_else(|| {
                            render_err("tensor-load seed index overflow in solve-row output")
                        })?;
                    cfg.seed_access(seed_index).ok_or_else(|| {
                            render_err(
                                "seeded TensorLoad requires a `seed` access pattern in solve-row output",
                            )
                        })?
                } else {
                    dialect.format_const("0".to_string())
                };
                self.write(
                    dst_start + (element * lanes + lane) as solve::Reg,
                    "tensor-load tangent destination register",
                    tangent,
                )?;
            }
        }
        Ok(())
    }
}
