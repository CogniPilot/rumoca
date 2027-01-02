//! Register products preserve the checked term order and the adjacent tangent lanes.

use super::super::{
    MAX_INLINE_POWER_OPERATION_BYTES, RenderResult, render_err, render_integer_power_element,
    render_tensor_binary_primal, render_tensor_binary_tangent, solve_reg, solve_reg_index,
    store_solve_reg,
};
use super::{SolveRowDialect, TypedRow};
use rumoca_ir_solve::{self as solve, LinearOp, MatrixProductShape, Reg, StridedOperand};

impl TypedRow<'_, '_> {
    pub(super) fn product(&mut self, op: &LinearOp) -> Result<(), minijinja::Error> {
        match *op {
            LinearOp::DotProduct {
                dst,
                lhs_start,
                rhs_start,
                count,
                lhs_stride,
                rhs_stride,
            } => self.dot(
                dst,
                StridedOperand {
                    start: lhs_start,
                    stride: lhs_stride,
                },
                StridedOperand {
                    start: rhs_start,
                    stride: rhs_stride,
                },
                count,
            ),
            LinearOp::MatrixMultiply {
                dst_start,
                lhs_start,
                rhs_start,
                rows,
                inner,
                columns,
                lanes,
            } => self.matrix_product(
                dst_start,
                lhs_start,
                rhs_start,
                MatrixProductShape {
                    rows,
                    inner,
                    columns,
                    lanes,
                },
            ),
            LinearOp::TensorBinary {
                dst_start,
                op,
                lhs_start,
                rhs_start,
                count,
                lhs_stride,
                rhs_stride,
                lanes,
            } => self.binary_elements(
                dst_start,
                op,
                StridedOperand {
                    start: lhs_start,
                    stride: lhs_stride,
                },
                StridedOperand {
                    start: rhs_start,
                    stride: rhs_stride,
                },
                count,
                lanes,
            ),
            LinearOp::TensorIntegerPower {
                dst_start,
                src_start,
                count,
                power,
                lanes,
            } => self.integer_power(dst_start, src_start, count, power, lanes),
            LinearOp::TensorCross {
                dst_start,
                lhs_start,
                rhs_start,
                lanes,
            } => self.cross(dst_start, lhs_start, rhs_start, lanes),
            _ => self.tensor_layout(op),
        }
    }

    fn dot(
        &mut self,
        dst: Reg,
        left: StridedOperand,
        right: StridedOperand,
        count: usize,
    ) -> Result<(), minijinja::Error> {
        let dialect = self.dialect;
        let mut sum = None;
        for term in 0..count {
            let lhs = self.read(
                left.start + (term * left.stride) as solve::Reg,
                "dot-product lhs register",
            )?;
            let rhs = self.read(
                right.start + (term * right.stride) as solve::Reg,
                "dot-product rhs register",
            )?;
            let product = dialect.render_binary("Mul", lhs, rhs)?;
            sum = Some(accumulate(dialect, sum, product)?);
        }
        let value = sum.unwrap_or_else(|| dialect.format_const("0.0".to_string()));
        self.write(dst, "dot-product destination register", value)?;
        Ok(())
    }

    fn matrix_product(
        &mut self,
        dst_start: Reg,
        lhs_start: Reg,
        rhs_start: Reg,
        shape: MatrixProductShape,
    ) -> Result<(), minijinja::Error> {
        for row in 0..shape.rows {
            for column in 0..shape.columns {
                self.matrix_entry(dst_start, lhs_start, rhs_start, shape, row, column)?;
            }
        }
        Ok(())
    }

    fn matrix_entry(
        &mut self,
        dst_start: Reg,
        lhs_start: Reg,
        rhs_start: Reg,
        shape: MatrixProductShape,
        row: usize,
        column: usize,
    ) -> Result<(), minijinja::Error> {
        let MatrixProductShape {
            inner,
            columns,
            lanes,
            ..
        } = shape;
        let dialect = self.dialect;
        let output = (row * columns + column) * lanes;
        // The first term is its own sum, as for DotProduct; an
        // empty dot is 0.0.
        let mut primal = None;
        let mut tangents = vec![None; lanes.saturating_sub(1)];
        for term in 0..inner {
            let lhs = (row * inner + term) * lanes;
            let rhs = (term * columns + column) * lanes;
            let lhs_re = self.read(
                lhs_start + lhs as solve::Reg,
                "matrix-multiply lhs register",
            )?;
            let rhs_re = self.read(
                rhs_start + rhs as solve::Reg,
                "matrix-multiply rhs register",
            )?;
            let product = dialect.render_binary("Mul", lhs_re.clone(), rhs_re.clone())?;
            primal = Some(accumulate(dialect, primal, product)?);
            for (lane, tangent) in tangents.iter_mut().enumerate() {
                let lane = lane as solve::Reg + 1;
                let lhs_du = self.read(
                    lhs_start + lhs as solve::Reg + lane,
                    "matrix-multiply lhs tangent register",
                )?;
                let rhs_du = self.read(
                    rhs_start + rhs as solve::Reg + lane,
                    "matrix-multiply rhs tangent register",
                )?;
                let lhs_term = dialect.render_binary("Mul", lhs_du, rhs_re.clone())?;
                let rhs_term = dialect.render_binary("Mul", lhs_re.clone(), rhs_du)?;
                let term = dialect.render_binary("Add", lhs_term, rhs_term)?;
                *tangent = Some(accumulate(dialect, tangent.take(), term)?);
            }
        }
        let zero = || dialect.format_const("0.0".to_string());
        let primal = primal.unwrap_or_else(zero);
        self.write(
            dst_start + output as solve::Reg,
            "matrix-multiply destination register",
            primal,
        )?;
        for (lane, tangent) in tangents.into_iter().enumerate() {
            let tangent = tangent.unwrap_or_else(zero);
            self.write(
                dst_start + output as solve::Reg + lane as solve::Reg + 1,
                "matrix-multiply tangent destination register",
                tangent,
            )?;
        }
        Ok(())
    }

    fn binary_elements(
        &mut self,
        dst_start: Reg,
        op: solve::BinaryOp,
        left: StridedOperand,
        right: StridedOperand,
        count: usize,
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        let dialect = self.dialect;
        for element in 0..count {
            let lhs = left.start + (element * left.stride * lanes) as solve::Reg;
            let rhs = right.start + (element * right.stride * lanes) as solve::Reg;
            let dst = dst_start + (element * lanes) as solve::Reg;
            let lhs_re = self.read(lhs, "tensor-binary lhs register")?;
            let rhs_re = self.read(rhs, "tensor-binary rhs register")?;
            let primal =
                render_tensor_binary_primal(dialect, op, lhs_re.clone(), rhs_re.clone(), lanes)?;
            self.write(dst, "tensor-binary destination register", primal)?;
            for lane in 1..lanes as solve::Reg {
                let lhs_du = self.read(lhs + lane, "tensor-binary lhs tangent register")?;
                let rhs_du = self.read(rhs + lane, "tensor-binary rhs tangent register")?;
                let tangent = render_tensor_binary_tangent(
                    dialect,
                    op,
                    (lhs_re.clone(), lhs_du),
                    (rhs_re.clone(), rhs_du),
                )?;
                self.write(
                    dst + lane,
                    "tensor-binary tangent destination register",
                    tangent,
                )?;
            }
        }
        Ok(())
    }

    fn integer_power(
        &mut self,
        dst_start: Reg,
        src_start: Reg,
        count: usize,
        power: solve::IntegerPower,
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        let dialect = self.dialect;
        let mut rendered = 0usize;
        for element in 0..count {
            let source = src_start + (element * lanes) as solve::Reg;
            let dst = dst_start + (element * lanes) as solve::Reg;
            let source = (0..lanes as solve::Reg)
                .map(|lane| self.read(source + lane, "tensor-power source register"))
                .collect::<Result<Vec<_>, _>>()?;
            let values = render_integer_power_element(dialect, power, source)?;
            rendered = values
                .iter()
                .fold(rendered, |bytes, lane| bytes.saturating_add(lane.len()));
            if rendered > MAX_INLINE_POWER_OPERATION_BYTES {
                return Err(render_err(format!(
                    "elementwise power `.^ {}` over {count} elements inlines past the \
                         {MAX_INLINE_POWER_OPERATION_BYTES}-byte bound of one WGSL operation",
                    power.exponent()
                )));
            }
            for (lane, value) in values.into_iter().enumerate() {
                self.write(
                    dst + lane as solve::Reg,
                    "tensor-power destination register",
                    value,
                )?;
            }
        }
        Ok(())
    }

    fn cross(
        &mut self,
        dst_start: Reg,
        lhs_start: Reg,
        rhs_start: Reg,
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        let dialect = self.dialect;
        let count = 3usize
            .checked_mul(lanes)
            .ok_or_else(|| render_err("tensor-cross width overflow"))?;
        let mut lhs = Vec::with_capacity(count);
        let mut rhs = Vec::with_capacity(count);
        for offset in 0..count {
            lhs.push(solve_reg(
                self.regs,
                solve_reg_index(lhs_start, "tensor-cross lhs start")? + offset,
            )?);
            rhs.push(solve_reg(
                self.regs,
                solve_reg_index(rhs_start, "tensor-cross rhs start")? + offset,
            )?);
        }
        for (component, (first, second)) in
            [(1usize, 2usize), (2, 0), (0, 1)].into_iter().enumerate()
        {
            let first = first * lanes;
            let second = second * lanes;
            let positive = dialect.render_binary("Mul", lhs[first].clone(), rhs[second].clone())?;
            let negative = dialect.render_binary("Mul", lhs[second].clone(), rhs[first].clone())?;
            let primal = dialect.render_binary("Sub", positive, negative)?;
            let dst =
                solve_reg_index(dst_start, "tensor-cross destination start")? + component * lanes;
            store_solve_reg(self.regs, dst, primal)?;
            for lane in 1..lanes {
                let first_lhs =
                    dialect.render_binary("Mul", lhs[first + lane].clone(), rhs[second].clone())?;
                let first_rhs =
                    dialect.render_binary("Mul", lhs[first].clone(), rhs[second + lane].clone())?;
                let second_lhs =
                    dialect.render_binary("Mul", lhs[second + lane].clone(), rhs[first].clone())?;
                let second_rhs =
                    dialect.render_binary("Mul", lhs[second].clone(), rhs[first + lane].clone())?;
                let positive = dialect.render_binary("Add", first_lhs, first_rhs)?;
                let negative = dialect.render_binary("Add", second_lhs, second_rhs)?;
                let tangent = dialect.render_binary("Sub", positive, negative)?;
                store_solve_reg(self.regs, dst + lane, tangent)?;
            }
        }
        Ok(())
    }
}

/// Keep the first term as-is. Inserting an initial zero would change signed
/// zero and the expression tree of every nonempty dot product.
fn accumulate(dialect: SolveRowDialect<'_>, sum: Option<String>, term: String) -> RenderResult {
    match sum {
        Some(sum) => dialect.render_binary("Add", sum, term),
        None => Ok(term),
    }
}
