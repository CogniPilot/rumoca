//! Native table registers use the operands selected for scalar projection.

use super::*;

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    /// Lower a call to a native `ModelicaStandardTables` interpolation function
    /// (MLS §12.9) onto the solver's native table operators, so the opaque
    /// ExternalObject table handle is never handed to foreign C code.
    ///
    /// The `getValue` family becomes a table lookup and `getDerValue` its slope
    /// times the abscissa derivative (MLS §12.7); the abscissa/time bounds and
    /// the next time event become their dedicated operators. Every other
    /// external function returns `None` and stays on the existing path.
    pub(super) fn try_native_table_call(
        &mut self,
        function: dae::FunctionId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        span: Span,
    ) -> Result<Option<solve::Reg>, LowerError> {
        let Some(table) = dae::NativeTableCall::bind(self.view, function, arguments) else {
            return Ok(None);
        };
        if scalar != 0 {
            return Err(LowerError::non_computable(
                "a native table operator returns a scalar value",
                span,
            ));
        }
        let operands = table.try_map(|operand| self.expression(operand, 0))?;
        let dst = self.register(span)?;
        match operands {
            dae::NativeTableCall::Interpolate {
                table_id,
                column,
                input,
                clock,
                derivative,
            } => {
                use rumoca_core::table_runtime::TableQuantity;
                let (lookup, quantity) = if derivative.is_some() {
                    (self.register(span)?, TableQuantity::Slope)
                } else {
                    (dst, TableQuantity::Value)
                };
                self.emit(solve::LinearOp::TableLookup {
                    quantity,
                    dst: lookup,
                    table_id,
                    column,
                    input,
                    clock,
                })?;
                if let Some(derivative) = derivative {
                    self.emit(solve::LinearOp::Binary {
                        dst,
                        op: solve::BinaryOp::Mul,
                        lhs: lookup,
                        rhs: derivative,
                    })?;
                }
            }
            dae::NativeTableCall::Bounds { table_id, max } => {
                self.emit(solve::LinearOp::TableBounds { dst, table_id, max })?;
            }
            dae::NativeTableCall::NextEvent {
                table_id,
                time,
                clock,
            } => {
                self.emit(solve::LinearOp::TableNextEvent {
                    dst,
                    table_id,
                    time,
                    clock,
                })?;
            }
        }
        Ok(Some(dst))
    }
}
