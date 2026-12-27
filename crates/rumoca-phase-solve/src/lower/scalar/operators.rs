//! Unary, binary, and conditional operator lowering.
//!
//! Each Modelica operator maps to the Solve op with the same scalar meaning.
//! Multiplication is the one shape-sensitive case: its scalar projection picks
//! the dot product the operand ranks call for.

use super::*;

/// A unary operator that still has an operation to issue once lowering has
/// erased the ones that do not.
///
/// MLS §3.4 unary plus is the identity on its operand, so lowering answers it
/// with the operand register and never issues an op for it. Naming the
/// remaining operators in their own type is what keeps that erasure from
/// having to be restated as an assertion at each place the operator is mapped.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LoweredUnaryOperator {
    Negate,
    Not,
}

impl LoweredUnaryOperator {
    /// `None` for the identity operator, whose lowering is its operand.
    const fn of(operator: dae::UnaryOperator) -> Option<Self> {
        match operator {
            dae::UnaryOperator::Plus => None,
            dae::UnaryOperator::Negate => Some(Self::Negate),
            dae::UnaryOperator::Not => Some(Self::Not),
        }
    }
}

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    pub(super) fn unary(
        &mut self,
        operator: dae::UnaryOperator,
        operand: solve::Reg,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let Some(operator) = LoweredUnaryOperator::of(operator) else {
            return Ok(operand);
        };
        if operator == LoweredUnaryOperator::Negate
            && let Some(folded) = self.fold_negation(operand, span)?
        {
            return Ok(folded);
        }
        let op = match operator {
            LoweredUnaryOperator::Negate => solve::UnaryOp::Neg,
            LoweredUnaryOperator::Not => solve::UnaryOp::Not,
        };
        let dst = self.solve_unary(op, operand, span)?;
        if operator == LoweredUnaryOperator::Negate {
            self.record_negation(dst, operand)?;
        }
        let integer = self
            .integer_register(operand)
            .and_then(|value| match operator {
                LoweredUnaryOperator::Negate => value.checked_neg(),
                LoweredUnaryOperator::Not => Some(i64::from(value == 0)),
            });
        self.set_integer_register(dst, integer)?;
        Ok(dst)
    }

    pub(super) fn binary(
        &mut self,
        operator: dae::BinaryOperator,
        lhs: solve::Reg,
        rhs: solve::Reg,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        if let Some(folded) = self.fold_binary(operator, lhs, rhs, span)? {
            return Ok(folded);
        }
        let dst = self.register(span)?;
        let operation = match operator {
            dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd => {
                solve::LinearOp::Binary {
                    dst,
                    op: solve::BinaryOp::Add,
                    lhs,
                    rhs,
                }
            }
            dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract => {
                solve::LinearOp::Binary {
                    dst,
                    op: solve::BinaryOp::Sub,
                    lhs,
                    rhs,
                }
            }
            dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => {
                solve::LinearOp::Binary {
                    dst,
                    op: solve::BinaryOp::Mul,
                    lhs,
                    rhs,
                }
            }
            dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide => {
                solve::LinearOp::Binary {
                    dst,
                    op: solve::BinaryOp::Div,
                    lhs,
                    rhs,
                }
            }
            dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower => {
                solve::LinearOp::Binary {
                    dst,
                    op: solve::BinaryOp::Pow,
                    lhs,
                    rhs,
                }
            }
            dae::BinaryOperator::And => solve::LinearOp::Binary {
                dst,
                op: solve::BinaryOp::And,
                lhs,
                rhs,
            },
            dae::BinaryOperator::Or => solve::LinearOp::Binary {
                dst,
                op: solve::BinaryOp::Or,
                lhs,
                rhs,
            },
            comparison => solve::LinearOp::Compare {
                dst,
                op: compare_operator(comparison),
                lhs,
                rhs,
            },
        };
        self.emit(operation)?;
        let integer = self.integer_binary_result(operator, lhs, rhs);
        self.set_integer_register(dst, integer)?;
        Ok(dst)
    }

    /// `lhs` raised to a literal Integer exponent as the shared plan of the
    /// canonical integer-power rule.
    fn literal_power(
        &mut self,
        lhs: solve::Reg,
        plan: LiteralPower,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let one = self.constant(1.0, span)?;
        if plan.magnitude == 0 {
            return Ok(one);
        }
        let base = if plan.reciprocal {
            self.binary(dae::BinaryOperator::Divide, one, lhs, span)?
        } else {
            lhs
        };
        let mut values = vec![base];
        let mut latest = base;
        for (first, second) in plan.steps() {
            latest = self.binary(
                dae::BinaryOperator::Multiply,
                values[first],
                values[second],
                span,
            )?;
            values.push(latest);
        }
        Ok(latest)
    }

    /// Element `scalar` of `base .^ n` for an aggregate base, computed once
    /// for every element. An exponent with a product is one
    /// `TensorIntegerPower` over the packed base, which every backend
    /// evaluates as the plan's division and products in their order: its
    /// registers are those of the result, whatever the exponent. Exponent
    /// `-1` is the one quotient `1 / x`, the elementwise division it already
    /// is, and exponent `1` is the base.
    fn packed_literal_power(
        &mut self,
        base: dae::ExprId<'dae>,
        plan: LiteralPower,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let count = scalar_count(self.view, base);
        if scalar >= count {
            return Err(LowerError::contract(
                "literal power scalar is out of range",
                span,
            ));
        }
        let key = (self.context_id, base, plan.reciprocal, plan.magnitude);
        if let Some(&start) = self.literal_power_cache.get(&key) {
            // Exponent 0 caches its one constant, which every element reads.
            let offset = if plan.magnitude == 0 { 0 } else { scalar };
            return Ok(start + offset as solve::Reg);
        }
        // The base is evaluated whatever the exponent, as the scalar spelling
        // evaluates its base before `x ^ 0` answers 1, so any call it holds
        // keeps its evaluation and its assertions.
        let src_start = self.pack_expression(base)?;
        if plan.magnitude == 0 {
            let one = self.constant(1.0, span)?;
            self.literal_power_cache.insert(key, one);
            return Ok(one);
        }
        let start = match solve::IntegerPower::new(plan.exponent()) {
            Some(power) => {
                let dst_start = self.register_range(count, span)?;
                self.emit(solve::LinearOp::TensorIntegerPower {
                    dst_start,
                    src_start,
                    count,
                    power,
                    lanes: 1,
                })?;
                dst_start
            }
            None if plan.reciprocal => {
                let one = self.constant(1.0, span)?;
                let dst_start = self.register_range(count, span)?;
                self.emit(solve::LinearOp::TensorBinary {
                    dst_start,
                    op: solve::BinaryOp::Div,
                    lhs_start: one,
                    rhs_start: src_start,
                    count,
                    lhs_stride: 0,
                    rhs_stride: 1,
                    lanes: 1,
                })?;
                dst_start
            }
            None => src_start,
        };
        self.literal_power_cache.insert(key, start);
        Ok(start + scalar as solve::Reg)
    }

    fn integer_binary_result(
        &self,
        operator: dae::BinaryOperator,
        lhs: solve::Reg,
        rhs: solve::Reg,
    ) -> Option<i64> {
        let lhs = self.integer_register(lhs)?;
        let rhs = self.integer_register(rhs)?;
        match operator {
            dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd => lhs.checked_add(rhs),
            dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract => {
                lhs.checked_sub(rhs)
            }
            dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => {
                lhs.checked_mul(rhs)
            }
            dae::BinaryOperator::And => Some(i64::from(lhs != 0 && rhs != 0)),
            dae::BinaryOperator::Or => Some(i64::from(lhs != 0 || rhs != 0)),
            dae::BinaryOperator::Less => Some(i64::from(lhs < rhs)),
            dae::BinaryOperator::LessEqual => Some(i64::from(lhs <= rhs)),
            dae::BinaryOperator::Greater => Some(i64::from(lhs > rhs)),
            dae::BinaryOperator::GreaterEqual => Some(i64::from(lhs >= rhs)),
            dae::BinaryOperator::Equal => Some(i64::from(lhs == rhs)),
            dae::BinaryOperator::NotEqual => Some(i64::from(lhs != rhs)),
            dae::BinaryOperator::Divide
            | dae::BinaryOperator::ElementwiseDivide
            | dae::BinaryOperator::Power
            | dae::BinaryOperator::ElementwisePower => None,
        }
    }

    pub(super) fn binary_expression(
        &mut self,
        operator: dae::BinaryOperator,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        if let Some((operand, operand_scalar)) =
            self.identity_operand_scalar(operator, lhs, rhs, scalar)
        {
            return self.expression(operand, operand_scalar);
        }
        if operator == dae::BinaryOperator::Subtract
            && let Some(argument) = self.centered_logistic_argument(lhs, rhs)
        {
            let x = self.expression(argument, 0)?;
            let scale = self.constant(-0.5, span)?;
            let scaled = self.binary(dae::BinaryOperator::Multiply, x, scale, span)?;
            return self.solve_unary(solve::UnaryOp::Tanh, scaled, span);
        }
        // A literal Integer exponent is read from the source literal, so its
        // magnitude never passes through a Real register (SOLVE-C86).
        if let Some(plan) = crate::lower::literal_power_plan(self.view, operator, lhs, rhs) {
            if scalar_count(self.view, lhs) > 1 && !self.is_literal_operand(lhs) {
                return self.packed_literal_power(lhs, plan, scalar, span);
            }
            let lhs_scalar = if scalar_count(self.view, lhs) == 1 {
                0
            } else {
                scalar
            };
            let base = self.expression(lhs, lhs_scalar)?;
            return self.literal_power(base, plan, span);
        }
        if let Some(output) =
            self.compact_tensor_binary_expression(operator, lhs, rhs, scalar, span)?
        {
            return Ok(output);
        }
        if operator == dae::BinaryOperator::Multiply {
            return self.multiply_expression(lhs, rhs, scalar, span);
        }
        if operator == dae::BinaryOperator::Power && !self.node(lhs).value_type().is_scalar() {
            return Err(LowerError::unsupported(
                "matrix power does not yet have checked Solve lowering",
                span,
            ));
        }
        let lhs_scalar = if scalar_count(self.view, lhs) == 1 {
            0
        } else {
            scalar
        };
        let rhs_scalar = if scalar_count(self.view, rhs) == 1 {
            0
        } else {
            scalar
        };
        let integer_exponent =
            self.node(rhs).value_type().scalar_type() == dae::ScalarType::Integer;
        let lhs = self.expression(lhs, lhs_scalar)?;
        let rhs = self.expression(rhs, rhs_scalar)?;
        if integer_exponent
            && matches!(
                operator,
                dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower
            )
            && let Some(exponent) = self.integer_register(rhs)
        {
            return self.literal_power(lhs, LiteralPower::new(exponent), span);
        }
        self.binary(operator, lhs, rhs, span)
    }

    fn compact_tensor_binary_expression(
        &mut self,
        operator: dae::BinaryOperator,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<Option<solve::Reg>, LowerError> {
        let lhs_count = scalar_count(self.view, lhs);
        let rhs_count = scalar_count(self.view, rhs);
        let count = lhs_count.max(rhs_count);
        // A literal operand lowers per scalar, where its lanes fold exactly. A
        // sum or difference with any small constant operand does too: each lane
        // costs one scalar op either way, and packing the other operand would
        // materialize lanes a product term already dropped.
        let additive = matches!(
            operator,
            dae::BinaryOperator::Add
                | dae::BinaryOperator::ElementwiseAdd
                | dae::BinaryOperator::Subtract
                | dae::BinaryOperator::ElementwiseSubtract
        );
        let per_scalar = |operand| {
            if additive {
                self.is_small_constant(operand)
            } else {
                self.is_literal_operand(operand)
            }
        };
        if count <= 1 || per_scalar(lhs) || per_scalar(rhs) {
            return Ok(None);
        }
        // A compiler bound to one point of a structured family reads one lane
        // of each operand. Packing the whole operation would materialize every
        // lane for every point (the family's compilers share no cache), which
        // is quadratic in the family's extent.
        if !self.domain_points.is_empty() {
            return Ok(None);
        }
        let scaled = matches!(operator, dae::BinaryOperator::Multiply);
        let op = match operator {
            dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd => solve::BinaryOp::Add,
            dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract => {
                solve::BinaryOp::Sub
            }
            dae::BinaryOperator::ElementwiseMultiply => solve::BinaryOp::Mul,
            dae::BinaryOperator::Multiply if lhs_count == 1 || rhs_count == 1 => {
                solve::BinaryOp::Mul
            }
            dae::BinaryOperator::ElementwiseDivide => solve::BinaryOp::Div,
            dae::BinaryOperator::Divide if lhs_count == 1 || rhs_count == 1 => solve::BinaryOp::Div,
            _ => return Ok(None),
        };
        // Every scalar of the operation reads this one packed owner, so the
        // cache answers them all; only a miss proves the operation packable.
        let key = (self.context_id, op, scaled, lhs, rhs);
        if let Some(&(start, cached_count)) = self.tensor_binary_cache.get(&key) {
            return (scalar < cached_count)
                .then(|| start + scalar as solve::Reg)
                .map(Some)
                .ok_or_else(|| LowerError::contract("tensor binary scalar is out of range", span));
        }
        // A scaled tensor packs only when structural incidence keeps every
        // product term; otherwise each scalar lowers its kept terms alone.
        if scaled && (0..count).any(|scalar| self.omits_product_term(lhs, rhs, scalar)) {
            return Ok(None);
        }
        let lhs_start = self.pack_expression(lhs)?;
        let rhs_start = self.pack_expression(rhs)?;
        let dst_start = self.register_range(count, span)?;
        self.emit(solve::LinearOp::TensorBinary {
            dst_start,
            op,
            lhs_start,
            rhs_start,
            count,
            lhs_stride: usize::from(lhs_count != 1),
            rhs_stride: usize::from(rhs_count != 1),
            lanes: 1,
        })?;
        self.tensor_binary_cache.insert(key, (dst_start, count));
        (scalar < count)
            .then(|| Some(dst_start + scalar as solve::Reg))
            .ok_or_else(|| LowerError::contract("tensor binary scalar is out of range", span))
    }

    fn multiply_expression(
        &mut self,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let lhs_dimensions = self.node(lhs).value_type().dimensions().to_vec();
        let rhs_dimensions = self.node(rhs).value_type().dimensions().to_vec();
        if self.omits_product_term(lhs, rhs, scalar)
            || self.is_literal_operand(lhs)
            || self.is_literal_operand(rhs)
        {
            return self.sparse_product(lhs, rhs, scalar, span);
        }
        match (lhs_dimensions.as_slice(), rhs_dimensions.as_slice()) {
            ([], _) => {
                let lhs = self.expression(lhs, 0)?;
                let rhs = self.expression(rhs, scalar)?;
                self.binary(dae::BinaryOperator::Multiply, lhs, rhs, span)
            }
            (_, []) => {
                let lhs = self.expression(lhs, scalar)?;
                let rhs = self.expression(rhs, 0)?;
                self.binary(dae::BinaryOperator::Multiply, lhs, rhs, span)
            }
            ([inner], [rhs_inner]) if inner == rhs_inner => self.packed_multiply_outputs(
                lhs,
                rhs,
                solve::MatrixProductShape {
                    rows: 1,
                    inner: *inner as usize,
                    columns: 1,
                    lanes: 1,
                },
                scalar,
                span,
            ),
            ([rows, inner], [rhs_inner]) if inner == rhs_inner => self.packed_multiply_outputs(
                lhs,
                rhs,
                solve::MatrixProductShape {
                    rows: *rows as usize,
                    inner: *inner as usize,
                    columns: 1,
                    lanes: 1,
                },
                scalar,
                span,
            ),
            ([inner], [rhs_inner, columns]) if inner == rhs_inner => self.packed_multiply_outputs(
                lhs,
                rhs,
                solve::MatrixProductShape {
                    rows: 1,
                    inner: *inner as usize,
                    columns: *columns as usize,
                    lanes: 1,
                },
                scalar,
                span,
            ),
            ([rows, inner], [rhs_inner, columns]) if inner == rhs_inner => self
                .packed_multiply_outputs(
                    lhs,
                    rhs,
                    solve::MatrixProductShape {
                        rows: *rows as usize,
                        inner: *inner as usize,
                        columns: *columns as usize,
                        lanes: 1,
                    },
                    scalar,
                    span,
                ),
            _ => Err(LowerError::contract(
                "checked multiplication shape has no scalar projection",
                span,
            )),
        }
    }

    /// Whether scalar `scalar` of `lhs * rhs` has a product term structural
    /// incidence omits as exactly zero.
    fn omits_product_term(
        &mut self,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        scalar: usize,
    ) -> bool {
        let pairs = rumoca_eval_dae::multiplication_scalar_pairs(
            self.node(lhs).value_type().dimensions(),
            self.node(rhs).value_type().dimensions(),
            scalar,
        );
        pairs.into_iter().any(|(lhs_index, rhs_index)| {
            self.zero_coefficients
                .omits_term(self.view, lhs, rhs, lhs_index, rhs_index)
        })
    }

    /// Lower scalar `scalar` of `lhs * rhs` as the sum of the product terms
    /// structural incidence keeps, so the program reads exactly the
    /// coordinates the structural analysis matched.
    fn sparse_product(
        &mut self,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let pairs = rumoca_eval_dae::multiplication_scalar_pairs(
            self.node(lhs).value_type().dimensions(),
            self.node(rhs).value_type().dimensions(),
            scalar,
        );
        let mut sum = None;
        for (lhs_index, rhs_index) in pairs {
            if self
                .zero_coefficients
                .omits_term(self.view, lhs, rhs, lhs_index, rhs_index)
            {
                continue;
            }
            let term = if self.exact_literal(lhs, lhs_index) == Some(1.0) {
                self.expression(rhs, rhs_index)?
            } else if self.exact_literal(rhs, rhs_index) == Some(1.0) {
                self.expression(lhs, lhs_index)?
            } else {
                let factor = self.expression(lhs, lhs_index)?;
                let other = self.expression(rhs, rhs_index)?;
                self.binary(dae::BinaryOperator::Multiply, factor, other, span)?
            };
            sum = Some(match sum {
                None => term,
                Some(partial) => self.binary(dae::BinaryOperator::Add, partial, term, span)?,
            });
        }
        match sum {
            Some(sum) => Ok(sum),
            None => self.constant(0.0, span),
        }
    }

    fn packed_multiply_outputs(
        &mut self,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        shape: solve::MatrixProductShape,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let solve::MatrixProductShape {
            rows,
            inner,
            columns,
            lanes,
        } = shape;
        let key = (self.context_id, lhs, rhs);
        if let Some(&(start, count)) = self.matrix_multiply_cache.get(&key) {
            return (scalar < count)
                .then(|| start + scalar as solve::Reg)
                .ok_or_else(|| {
                    LowerError::contract("matrix product scalar is out of range", span)
                });
        }
        let lhs_start = self.pack_expression(lhs)?;
        let rhs_start = self.pack_expression(rhs)?;
        let count = rows
            .checked_mul(columns)
            .ok_or_else(|| LowerError::contract("matrix product output extent overflow", span))?;
        let dst_start = self.register_range(count, span)?;
        if inner == 0 {
            // A product over an empty inner extent is zero (and a matrix
            // multiply requires nonzero extents); an empty product is empty.
            for offset in 0..count {
                let dst = dst_start + offset as solve::Reg;
                self.emit(solve::LinearOp::Const { dst, value: 0.0 })?;
                self.ledger.set_real(dst, 0.0)?;
                self.set_integer_register(dst, Some(0))?;
            }
        } else if count > 0 {
            self.emit(solve::LinearOp::MatrixMultiply {
                dst_start,
                lhs_start,
                rhs_start,
                rows,
                inner,
                columns,
                lanes,
            })?;
        }
        self.matrix_multiply_cache.insert(key, (dst_start, count));
        (scalar < count)
            .then(|| dst_start + scalar as solve::Reg)
            .ok_or_else(|| LowerError::contract("matrix product scalar is out of range", span))
    }

    pub(super) fn conditional(
        &mut self,
        operands: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
        track_activation: bool,
    ) -> Result<solve::Reg, LowerError> {
        let operands = operands.conditional().ok_or_else(|| {
            LowerError::contract("conditional operands have no checked branch shape", span)
        })?;
        let mut conditions = Vec::with_capacity(operands.branch_count());
        let mut fallback = operands.fallback();
        for (condition, value) in operands.branches() {
            let condition_value = self.expression(condition, 0)?;
            match self.integer_register(condition_value) {
                Some(0) => {}
                Some(_) => {
                    fallback = value;
                    break;
                }
                None => conditions.push((condition, condition_value, value)),
            }
        }
        // The eager event path has already proved the operands total. Its
        // assignments read one snapshot and can share the enclosing scope.
        if !track_activation {
            let mut selected = self.expression(fallback, scalar)?;
            for (_, condition_value, value) in conditions.into_iter().rev() {
                let value = self.expression(value, scalar)?;
                selected = self.select(condition_value, value, selected, span)?;
            }
            return Ok(selected);
        }
        for (condition, condition_value, _) in &conditions {
            self.push_activation(*condition, *condition_value, false);
        }
        let mut selected = self.expression(fallback, scalar)?;
        for _ in 0..conditions.len() {
            self.pop_activation();
        }
        for (branch, (condition, condition_value, value)) in
            conditions.iter().copied().enumerate().rev()
        {
            for (previous, previous_value, _) in conditions.iter().copied().take(branch) {
                self.push_activation(previous, previous_value, false);
            }
            self.push_activation(condition, condition_value, true);
            let value = self.expression(value, scalar)?;
            self.pop_activation();
            for _ in 0..branch {
                self.pop_activation();
            }
            selected = self.select(condition_value, value, selected, span)?;
        }
        Ok(selected)
    }

    pub(super) fn solve_unary(
        &mut self,
        op: solve::UnaryOp,
        argument: solve::Reg,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let key = (self.context_id, op, argument);
        if let Some(&value) = self.unary_values.get(&key) {
            return Ok(value);
        }
        let dst = self.register(span)?;
        self.emit(solve::LinearOp::Unary {
            dst,
            op,
            arg: argument,
        })?;
        self.unary_values.insert(key, dst);
        Ok(dst)
    }
}
