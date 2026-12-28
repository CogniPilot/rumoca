//! A state-selection trial evaluates the model at its declared parameters.
//! Its short-lived analysis programs can therefore use the nominal table.
//! Executable rows keep the external handle and read the active table.

use rumoca_core::{
    Span,
    table_runtime::akima::{Column, Interval},
};
use rumoca_ir_dae as dae;
use rumoca_ir_solve::{
    self as solve, ProgramRegister, SolveProgramConstructionError as Error, TypedProgramBuilder,
};

use super::{ExpressionLowerer, LoweredValue, eager_scope::ExpressionProjection};

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    pub(super) fn nominal_lookup(
        &mut self,
        owner: dae::ExprId<'dae>,
        expression: dae::ExprId<'dae>,
        output: u32,
        arguments: dae::ExpressionOperands<'dae>,
        at: Span,
    ) -> Result<LoweredValue<'program, 'dae>, Error> {
        let unknown = || Error::UnknownCallOwner { provenance: at };
        if !matches!(
            self.eager.projection,
            ExpressionProjection::StateSelection | ExpressionProjection::CausalGuess
        ) || output != 0
        {
            return Err(unknown());
        }
        let view = self.view;
        let node = view.expression(owner).ok_or(Error::WireMismatch)?;
        let dae::ExpressionOperation::Call { function, .. } = node.operation() else {
            return Err(unknown());
        };
        let function = view.function(function).ok_or(Error::WireMismatch)?;
        if !dae::NativeTableOperator::is_direct_lookup(view, function) {
            return Err(unknown());
        }
        let operand = |i| arguments.get(i).ok_or(Error::WireMismatch);
        let table = declared_integer(view, operand(0)?).ok_or_else(unknown)?;
        let column = declared_integer(view, operand(1)?).ok_or_else(unknown)?;
        let spline = Column::snapshot(table as f64, column as f64, view.external_tables())
            .ok_or_else(unknown)?;
        let x = self.expression(operand(2)?)?.only_register(at)?;
        let result = interpolate(self.builder, &spline, x, at)?;
        let ty = view
            .expression(expression)
            .ok_or(Error::WireMismatch)?
            .value_type_id();
        Ok(LoweredValue::scalar(ty, result))
    }
}

fn declared_integer<'dae>(view: dae::DaeView<'dae>, id: dae::ExprId<'dae>) -> Option<i64> {
    let value = match view.expression(id)?.operation() {
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
            let variable = view.variable(parameter.into())?;
            if variable.fixed_scalar(0) == Some(false) {
                return None;
            }
            variable.binding()?
        }
        _ => id,
    };
    match view.expression(value)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(n)) => Some(*n),
        _ => None,
    }
}

/// Select the coefficients before doing any arithmetic with the abscissa.
/// Evaluating inactive cubics far outside their intervals can overflow.
pub(super) fn interpolate<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    column: &Column,
    x: ProgramRegister<'program>,
    at: Span,
) -> Result<ProgramRegister<'program>, Error> {
    use solve::SolveBinaryOperator::{Add, Multiply, Subtract};
    use solve::SolveCompareOperator::{Greater, GreaterEqual};
    let mut active = coefficients(builder, column.left(), at)?;
    let cubics = column.intervals().map(|piece| (GreaterEqual, piece));
    for (comparison, piece) in cubics.chain([(Greater, column.right())]) {
        let candidate = coefficients(builder, piece, at)?;
        let take = builder.compare(comparison, x, candidate[0], at)?;
        for (selected, value) in active.iter_mut().zip(candidate) {
            *selected = builder.select(take, value, *selected, at)?;
        }
    }
    let [origin, y, linear, quadratic, mut result] = active;
    let offset = builder.binary(Subtract, x, origin, at)?;
    for coefficient in [quadratic, linear, y] {
        let product = builder.binary(Multiply, result, offset, at)?;
        result = builder.binary(Add, product, coefficient, at)?;
    }
    Ok(result)
}

fn coefficients<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    piece: Interval,
    at: Span,
) -> Result<[ProgramRegister<'program>; 5], Error> {
    let arithmetic = builder.arithmetic();
    let mut constant = |v| builder.constant(solve::SolveValue::real(arithmetic, v), at);
    let [y, linear, quadratic, cubic] = piece.coefficients;
    Ok([
        constant(piece.origin)?,
        constant(y)?,
        constant(linear)?,
        constant(quadratic)?,
        constant(cubic)?,
    ])
}
