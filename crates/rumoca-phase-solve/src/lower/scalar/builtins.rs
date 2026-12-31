//! Pure builtin lowering.
//!
//! Every builtin expands into ops Solve already owns, so a program stays a
//! flat register sequence with no runtime builtin dispatch. Reductions fold
//! their operand's scalars in declaration order under the operator this same
//! module emits for the equivalent explicit expression.

use super::*;

#[derive(Clone, Copy)]
enum ReductionKind {
    Sum,
    Product,
    Minimum,
    Maximum,
}

impl ReductionKind {
    fn operator(self) -> solve::BinaryOp {
        match self {
            Self::Sum => solve::BinaryOp::Add,
            Self::Product => solve::BinaryOp::Mul,
            Self::Minimum => solve::BinaryOp::Min,
            Self::Maximum => solve::BinaryOp::Max,
        }
    }

    fn identity(self) -> Option<f64> {
        match self {
            Self::Sum => Some(0.0),
            Self::Product => Some(1.0),
            Self::Minimum | Self::Maximum => None,
        }
    }
}

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    pub(super) fn pack_tensor_generator(
        &mut self,
        expression: dae::ExprId<'dae>,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let key = (self.context_id, expression);
        if let Some(&(start, _)) = self.tensor_generate_cache.get(&key) {
            return Ok(start);
        }
        let dimensions = self.node(expression).value_type().dimensions();
        let count = dimensions
            .iter()
            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize));
        let count =
            count.ok_or_else(|| LowerError::contract("tensor generator extent overflow", span))?;
        let dst_start = self.register_range(count, span)?;
        // Each filling generator names its value in the same match that selects
        // it. Deciding twice on one operand is what forces the second decision
        // to carry a residual case that the first one already ruled out.
        match builtin {
            dae::PureBuiltin::Zeros => {
                let value_start = self.constant(0.0, span)?;
                self.push_tensor_fill(dst_start, value_start, count)?;
            }
            dae::PureBuiltin::Ones => {
                let value_start = self.constant(1.0, span)?;
                self.push_tensor_fill(dst_start, value_start, count)?;
            }
            dae::PureBuiltin::Fill => {
                let value_start =
                    self.expression(arguments.get(0).expect("checked fill value argument"), 0)?;
                self.push_tensor_fill(dst_start, value_start, count)?;
            }
            dae::PureBuiltin::Identity => {
                let [rows, columns] = dimensions else {
                    return Err(LowerError::contract(
                        "identity result must be rank two",
                        span,
                    ));
                };
                if rows != columns {
                    return Err(LowerError::contract("identity result must be square", span));
                }
                self.emit(solve::LinearOp::TensorIdentity {
                    dst_start,
                    size: *rows as usize,
                    lanes: 1,
                })?;
            }
            _ => unreachable!("only tensor generators use compact generator lowering"),
        }
        self.tensor_generate_cache.insert(key, (dst_start, count));
        Ok(dst_start)
    }

    /// Issue the compact fill that every filling tensor generator shares.
    fn push_tensor_fill(
        &mut self,
        dst_start: solve::Reg,
        value_start: solve::Reg,
        count: usize,
    ) -> Result<(), LowerError> {
        self.emit(solve::LinearOp::TensorFill {
            dst_start,
            value_start,
            count,
            lanes: 1,
        })
    }

    pub(super) fn builtin(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        dims: &[u32],
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        match builtin {
            dae::PureBuiltin::Abs
            | dae::PureBuiltin::Sign
            | dae::PureBuiltin::Sqrt
            | dae::PureBuiltin::Floor
            | dae::PureBuiltin::Ceil
            | dae::PureBuiltin::Integer
            | dae::PureBuiltin::Sin
            | dae::PureBuiltin::Cos
            | dae::PureBuiltin::Tan
            | dae::PureBuiltin::Asin
            | dae::PureBuiltin::Acos
            | dae::PureBuiltin::Atan
            | dae::PureBuiltin::Sinh
            | dae::PureBuiltin::Cosh
            | dae::PureBuiltin::Tanh
            | dae::PureBuiltin::Exp
            | dae::PureBuiltin::Log
            | dae::PureBuiltin::Log10 => {
                let argument = self.expression(
                    arguments.get(0).expect("checked unary builtin argument"),
                    scalar,
                )?;
                let op = unary_builtin(builtin);
                // Keep domain failures on the original branch. A call in
                // a conditional arm may never be executed.
                if let Some(value) = self
                    .elementary_operand(argument)
                    .map(|input| rumoca_eval_solve::eval_unary(op, input))
                    .filter(|result| result.is_finite())
                {
                    return self.constant(value, span);
                }
                self.solve_unary(op, argument, span)
            }
            dae::PureBuiltin::Atan2 => self.atan2(arguments, scalar, span),
            dae::PureBuiltin::Div | dae::PureBuiltin::Mod | dae::PureBuiltin::Rem => {
                self.quotient(builtin, arguments, scalar, span)
            }
            dae::PureBuiltin::Smooth => self.expression(
                arguments.get(1).expect("checked smooth value argument"),
                scalar,
            ),
            dae::PureBuiltin::NoEvent => {
                let argument = arguments.get(0).expect("checked noEvent value argument");
                self.with_no_event(|compiler| compiler.expression(argument, scalar))
            }
            dae::PureBuiltin::Vector => {
                self.expression(arguments.get(0).expect("checked vector operand"), scalar)
            }
            dae::PureBuiltin::Transpose => self.transpose(arguments, scalar),
            dae::PureBuiltin::Diagonal | dae::PureBuiltin::OuterProduct => {
                self.matrix(builtin, arguments, dims, scalar, span)
            }
            dae::PureBuiltin::Homotopy => self.homotopy(arguments, scalar, span),
            dae::PureBuiltin::Sum => self.reduction(
                arguments.get(0).expect("checked reduction argument"),
                ReductionKind::Sum,
                span,
            ),
            dae::PureBuiltin::Product => self.reduction(
                arguments.get(0).expect("checked reduction argument"),
                ReductionKind::Product,
                span,
            ),
            dae::PureBuiltin::Min | dae::PureBuiltin::Max => {
                self.extremum(builtin, arguments, scalar, span)
            }
            dae::PureBuiltin::Size => self.size_builtin(arguments, scalar, span),
            dae::PureBuiltin::Zeros => self.constant(0.0, span),
            dae::PureBuiltin::Ones => self.constant(1.0, span),
            dae::PureBuiltin::Fill => {
                self.expression(arguments.get(0).expect("checked fill value argument"), 0)
            }
            dae::PureBuiltin::Linspace => self.linspace(arguments, scalar, span),
            dae::PureBuiltin::Cross => self.cross(arguments, scalar, span),
            dae::PureBuiltin::Skew => self.skew(arguments, scalar, span),
            dae::PureBuiltin::LinearSolve => Err(LowerError::non_computable(
                "linear solve requires an aggregate function owner",
                span,
            )),
            dae::PureBuiltin::Identity => self.identity(dims, scalar, span),
            dae::PureBuiltin::PromotedCat1 | dae::PureBuiltin::PromotedCat2 => {
                let axis = usize::from(builtin == dae::PureBuiltin::PromotedCat2);
                self.promoted_concatenation(arguments, axis, scalar)
            }
        }
    }

    fn transpose(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
    ) -> Result<solve::Reg, LowerError> {
        let operand = arguments.get(0).expect("checked transpose operand");
        let selector = ScalarSelector::from_points(self.view, &self.domain_points);
        self.expression(operand, selector.transpose_scalar(operand, scalar))
    }

    pub(super) fn pack_transpose(
        &mut self,
        expression: dae::ExprId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let key = (self.context_id, expression);
        if let Some(&(start, _)) = self.tensor_transpose_cache.get(&key) {
            return Ok(start);
        }
        let operand = arguments.get(0).expect("checked transpose operand");
        let dimensions = self.node(expression).value_type().dimensions();
        let [rows, columns, trailing @ ..] = dimensions else {
            return Err(LowerError::contract(
                "transpose result must have rank two or greater",
                span,
            ));
        };
        let rows = *rows as usize;
        let columns = *columns as usize;
        let element_width = trailing.iter().try_fold(1usize, |width, extent| {
            width
                .checked_mul(*extent as usize)
                .ok_or_else(|| LowerError::contract("transpose trailing extent overflow", span))
        })?;
        let count = rows
            .checked_mul(columns)
            .and_then(|count| count.checked_mul(element_width))
            .ok_or_else(|| LowerError::contract("transpose extent overflow", span))?;
        let src_start = self.pack_expression(operand)?;
        let dst_start = self.register_range(count, span)?;
        // An empty operand has an empty transpose: there is nothing to move
        // (and a tensor transpose requires nonzero extents)
        if count == 0 {
            self.tensor_transpose_cache.insert(key, (dst_start, count));
            return Ok(dst_start);
        }
        self.emit(solve::LinearOp::TensorTranspose {
            dst_start,
            src_start,
            rows,
            columns,
            element_width,
            lanes: 1,
        })?;
        self.tensor_transpose_cache.insert(key, (dst_start, count));
        Ok(dst_start)
    }

    fn identity(
        &mut self,
        dimensions: &[u32],
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let [_, columns] = dimensions else {
            unreachable!("checked identity result has rank two")
        };
        let diagonal = scalar / *columns as usize == scalar % *columns as usize;
        self.constant(f64::from(u8::from(diagonal)), span)
    }

    fn diagonal(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        result_dimensions: &[u32],
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let [_, columns] = result_dimensions else {
            unreachable!("checked diagonal result has rank two")
        };
        let row = scalar / *columns as usize;
        let column = scalar % *columns as usize;
        if row != column {
            return self.constant(0.0, span);
        }
        self.expression(
            arguments.get(0).expect("checked diagonal has one operand"),
            row,
        )
    }

    fn outer_product(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        result_dimensions: &[u32],
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let [_, columns] = result_dimensions else {
            unreachable!("checked outerProduct result has rank two")
        };
        let lhs = self.expression(
            arguments
                .get(0)
                .expect("checked outerProduct has a left operand"),
            scalar / *columns as usize,
        )?;
        let rhs = self.expression(
            arguments
                .get(1)
                .expect("checked outerProduct has a right operand"),
            scalar % *columns as usize,
        )?;
        self.binary(dae::BinaryOperator::Multiply, lhs, rhs, span)
    }

    fn matrix(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        result_dimensions: &[u32],
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        match builtin {
            dae::PureBuiltin::Diagonal => self.diagonal(arguments, result_dimensions, scalar, span),
            dae::PureBuiltin::OuterProduct => {
                self.outer_product(arguments, result_dimensions, scalar, span)
            }
            _ => unreachable!("only compact matrix products use this lowering"),
        }
    }

    fn promoted_concatenation(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        axis: usize,
        scalar: usize,
    ) -> Result<solve::Reg, LowerError> {
        let rank = arguments
            .iter()
            .map(|argument| self.node(argument).value_type().dimensions().len())
            .max()
            .unwrap_or(0)
            .max(2);
        let mut result_dimensions = vec![1_u32; rank];
        let first = arguments
            .get(0)
            .expect("checked concatenation owns an operand");
        let first_dimensions = self.node(first).value_type().dimensions();
        result_dimensions[..first_dimensions.len()].copy_from_slice(first_dimensions);
        for argument in arguments.iter().skip(1) {
            let dimensions = self.node(argument).value_type().dimensions();
            result_dimensions[axis] = result_dimensions[axis]
                .checked_add(dimensions.get(axis).copied().unwrap_or(1))
                .expect("checked concatenation extent remains in the u32 domain");
        }
        let selector = ScalarSelector::from_points(self.view, &self.domain_points);
        let (argument, argument_scalar) =
            selector.promoted_concatenation_scalar(arguments, axis, &result_dimensions, scalar)?;
        self.expression(argument, argument_scalar)
    }

    pub(super) fn pack_promoted_concatenation(
        &mut self,
        expression: dae::ExprId<'dae>,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let key = (self.context_id, expression);
        if let Some(&(start, _)) = self.tensor_concatenate_cache.get(&key) {
            return Ok(start);
        }
        let axis = usize::from(builtin == dae::PureBuiltin::PromotedCat2);
        let dimensions = self.node(expression).value_type().dimensions().to_vec();
        if axis >= dimensions.len() {
            return Err(LowerError::contract(
                "promoted concatenation axis exceeds its result rank",
                span,
            ));
        }
        if dimensions.contains(&0) {
            return Ok(self.next_register);
        }
        let mut sources = Vec::with_capacity(arguments.len());
        for argument in arguments.iter() {
            let argument_dimensions = self.node(argument).value_type().dimensions();
            // Empty operands contribute to the checked shape but own no registers.
            if argument_dimensions.contains(&0) {
                continue;
            }
            let mut promoted = vec![1_u32; dimensions.len()];
            promoted[..argument_dimensions.len()].copy_from_slice(argument_dimensions);
            sources.push(solve::TensorConcatenateSource {
                start: self.pack_expression(argument)?,
                dimensions: promoted.into_boxed_slice(),
            });
        }
        let count = dimensions
            .iter()
            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize));
        if let [source] = sources.as_slice() {
            return Ok(source.start);
        }
        let count =
            count.ok_or_else(|| LowerError::contract("concatenation extent overflow", span))?;
        let dst_start = self.register_range(count, span)?;
        self.emit(solve::LinearOp::TensorConcatenate {
            dst_start,
            sources: sources.into_boxed_slice(),
            dimensions: dimensions.into_boxed_slice(),
            axis,
            lanes: 1,
        })?;
        self.tensor_concatenate_cache
            .insert(key, (dst_start, count));
        Ok(dst_start)
    }

    fn atan2(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let [lhs, rhs] = arguments.binary().ok_or_else(|| {
            LowerError::contract("atan2 operands are not a checked binary pair", span)
        })?;
        let lhs = self.expression(lhs, scalar)?;
        let rhs = self.expression(rhs, scalar)?;
        let op = solve::BinaryOp::Atan2;
        if let (Some(a), Some(b)) = (self.elementary_operand(lhs), self.elementary_operand(rhs)) {
            let result = rumoca_eval_solve::eval_binary(op, a, b);
            if result.is_finite() {
                return self.constant(result, span);
            }
        }
        let dst = self.register(span)?;
        self.emit(solve::LinearOp::Binary { dst, op, lhs, rhs })?;
        Ok(dst)
    }

    fn quotient(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let [lhs, rhs] = arguments.binary().ok_or_else(|| {
            LowerError::contract("quotient operands are not a checked binary pair", span)
        })?;
        let lhs = self.expression(lhs, scalar)?;
        let rhs = self.expression(rhs, scalar)?;
        let ratio = self.binary(dae::BinaryOperator::Divide, lhs, rhs, span)?;
        let quotient = self.quotient_step(builtin, ratio, span)?;
        self.quotient_result(builtin, lhs, rhs, quotient, span)
    }

    pub(super) fn quotient_step(
        &mut self,
        builtin: dae::PureBuiltin,
        ratio: solve::Reg,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        self.solve_unary(crate::layout::quotient_step_operator(builtin), ratio, span)
    }

    fn quotient_result(
        &mut self,
        builtin: dae::PureBuiltin,
        lhs: solve::Reg,
        rhs: solve::Reg,
        quotient: solve::Reg,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        if builtin == dae::PureBuiltin::Div {
            return Ok(quotient);
        }
        let multiple = self.binary(dae::BinaryOperator::Multiply, quotient, rhs, span)?;
        self.binary(dae::BinaryOperator::Subtract, lhs, multiple, span)
    }

    pub(super) fn buffered_quotient(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        memory: crate::layout::QuotientMemory<'dae>,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let [lhs, rhs] = arguments.binary().ok_or_else(|| {
            LowerError::contract("quotient operands are not a checked binary pair", span)
        })?;
        let lhs = self.expression(lhs, scalar)?;
        let rhs = self.expression(rhs, scalar)?;
        let quotient = self.quotient_memory_read(memory, span)?;
        self.quotient_result(builtin, lhs, rhs, quotient, span)
    }

    pub(in crate::lower) fn quotient_memory_program(
        mut self,
        expression: dae::ExprId<'dae>,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let memory = self
            .layout
            .buffered_quotients
            .get(expression)
            .expect("construction-issued quotient memory");
        let span = self.node(expression).provenance().span();
        // The indicator's ratio remains live; only its integer-valued step is
        // assigned at initialization and accepted event transactions.
        let step = if let Some(guard) = memory.activation_guard {
            let held = self.load_slot(solve::scalar_slot_p(memory.parameter), span)?;
            self.guarded_quotient_step(memory, guard, held, span)?
        } else {
            let ratio = self.expression(memory.ratio, 0)?;
            self.quotient_step(memory.builtin, ratio, span)?
        };
        self.ops.push(solve::LinearOp::StoreOutput { src: step });
        Ok(solve::prune_dead_constants(self.ops))
    }

    /// Lower `homotopy(actual, simplified)` as the blend MLS 3.6 §3.7.4.3
    /// writes: `lambda*actual + (1 - lambda)*simplified`.
    ///
    /// The spelling matters. The algebraically equal
    /// `simplified + lambda*(actual - simplified)` loses `actual` to
    /// cancellation at λ = 1 whenever `|simplified| >> |actual|`: in IEEE
    /// double, `1e17 + 1.0*(1.0 - 1e17)` is `0.0`, not `1.0`. λ is a plain `P`
    /// slot pinned to `1.0` outside the initialization continuation, so that
    /// error would persist for the whole run, not just initialization. The form
    /// below is exact at both endpoints — `1*actual + 0*simplified` is `actual`
    /// and `0*actual + 1*simplified` is `simplified` — for the same op count.
    fn homotopy(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let actual = self.expression(
            arguments.get(0).expect("checked homotopy actual argument"),
            scalar,
        )?;
        let simplified = self.expression(
            arguments
                .get(1)
                .expect("checked homotopy simplified argument"),
            scalar,
        )?;
        let index = self
            .layout
            .solve_layout
            .initial_homotopy_parameter_index
            .ok_or_else(|| {
                LowerError::non_computable("homotopy expression has no checked Solve storage", span)
            })?;
        let lambda = self.load_slot(solve::scalar_slot_p(index), span)?;
        let one = self.constant(1.0, span)?;
        let complement = self.binary(dae::BinaryOperator::Subtract, one, lambda, span)?;
        let actual_term = self.binary(dae::BinaryOperator::Multiply, lambda, actual, span)?;
        let simplified_term =
            self.binary(dae::BinaryOperator::Multiply, complement, simplified, span)?;
        self.binary(dae::BinaryOperator::Add, actual_term, simplified_term, span)
    }

    fn linspace(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let start = self.expression(arguments.get(0).expect("checked linspace start"), 0)?;
        let stop = self.expression(arguments.get(1).expect("checked linspace stop"), 0)?;
        let count = u32::try_from(
            ScalarSelector::from_points(self.view, &self.domain_points)
                .integer(arguments.get(2).expect("checked linspace extent"), 0)?,
        )
        .expect("checked linspace extent is in the u32 domain");
        let ordinal = u32::try_from(scalar).expect("linspace scalar is below its u32 extent");
        let fraction = self.constant(f64::from(ordinal) / f64::from(count - 1), span)?;
        let difference = self.binary(dae::BinaryOperator::Subtract, stop, start, span)?;
        let scaled = self.binary(dae::BinaryOperator::Multiply, difference, fraction, span)?;
        self.binary(dae::BinaryOperator::Add, start, scaled, span)
    }

    fn cross(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let (first, second) = [(1, 2), (2, 0), (0, 1)][scalar];
        let lhs = self.expression(arguments.get(0).expect("checked cross lhs"), first)?;
        let rhs = self.expression(arguments.get(1).expect("checked cross rhs"), second)?;
        let positive = self.binary(dae::BinaryOperator::Multiply, lhs, rhs, span)?;
        let lhs = self.expression(arguments.get(0).expect("checked cross lhs"), second)?;
        let rhs = self.expression(arguments.get(1).expect("checked cross rhs"), first)?;
        let negative = self.binary(dae::BinaryOperator::Multiply, lhs, rhs, span)?;
        self.binary(dae::BinaryOperator::Subtract, positive, negative, span)
    }

    pub(super) fn pack_cross(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let lhs = arguments.get(0).expect("checked cross lhs");
        let rhs = arguments.get(1).expect("checked cross rhs");
        if scalar_count(self.view, lhs) != 3 || scalar_count(self.view, rhs) != 3 {
            return Err(LowerError::contract(
                "cross product operands must both contain three scalars",
                span,
            ));
        }
        let lhs_start = self.pack_expression(lhs)?;
        let rhs_start = self.pack_expression(rhs)?;
        let dst_start = self.register_range(3, span)?;
        self.emit(solve::LinearOp::TensorCross {
            dst_start,
            lhs_start,
            rhs_start,
            lanes: 1,
        })?;
        Ok(dst_start)
    }

    fn skew(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let (operand_scalar, negate) = match scalar {
            0 | 4 | 8 => return self.constant(0.0, span),
            1 => (2, true),
            2 => (1, false),
            3 => (2, false),
            5 => (0, true),
            6 => (1, true),
            7 => (0, false),
            _ => unreachable!("checked skew scalar belongs to its 3x3 result"),
        };
        let value = self.expression(
            arguments.get(0).expect("checked skew has one operand"),
            operand_scalar,
        )?;
        if negate {
            self.unary(dae::UnaryOperator::Negate, value, span)
        } else {
            Ok(value)
        }
    }

    fn extremum(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let reduction = if builtin == dae::PureBuiltin::Min {
            ReductionKind::Minimum
        } else {
            ReductionKind::Maximum
        };
        if arguments.len() == 1 {
            return self.reduction(
                arguments.get(0).expect("checked reduction argument"),
                reduction,
                span,
            );
        }
        let values = arguments
            .iter()
            .map(|argument| {
                let scalar = scalar_operand(self.view, argument, scalar);
                self.expression(argument, scalar)
            })
            .collect::<Result<Vec<_>, _>>()?;
        self.fold_registers(values, reduction.operator(), span)
    }

    fn reduction(
        &mut self,
        expression: dae::ExprId<'dae>,
        reduction: ReductionKind,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let count = scalar_count(self.view, expression);
        if count == 0 {
            return reduction.identity().map_or_else(
                || {
                    Err(LowerError::non_computable(
                        "minimum and maximum require a nonempty array",
                        span,
                    ))
                },
                |identity| self.constant(identity, span),
            );
        }
        let mut values = Vec::with_capacity(count);
        for scalar in 0..count {
            values.push(self.expression(expression, scalar)?);
        }
        self.fold_registers(values, reduction.operator(), span)
    }

    fn fold_registers(
        &mut self,
        values: Vec<solve::Reg>,
        operator: solve::BinaryOp,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let mut values = values.into_iter();
        let mut result = values
            .next()
            .expect("checked reduction supplies an identity or a nonempty operand");
        for value in values {
            let dst = self.register(span)?;
            self.emit(solve::LinearOp::Binary {
                dst,
                op: operator,
                lhs: result,
                rhs: value,
            })?;
            result = dst;
        }
        Ok(result)
    }

    fn size_builtin(
        &mut self,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let value = arguments.get(0).expect("checked size value");
        let dimensions = self.node(value).value_type().dimensions();
        let dimension = if let Some(dimension) = arguments.get(1) {
            ScalarSelector::from_points(self.view, &self.domain_points).integer(dimension, 0)?
        } else {
            i64::try_from(scalar + 1)
                .map_err(|_| LowerError::contract("size dimension overflow", span))?
        };
        let zero_based = usize::try_from(dimension - 1)
            .map_err(|_| LowerError::non_computable("size dimension must be positive", span))?;
        let extent = dimensions.get(zero_based).copied().ok_or_else(|| {
            LowerError::non_computable(
                format!(
                    "size dimension {dimension} exceeds rank {}",
                    dimensions.len()
                ),
                span,
            )
        })?;
        self.integer_constant(f64::from(extent), span)
    }
}
