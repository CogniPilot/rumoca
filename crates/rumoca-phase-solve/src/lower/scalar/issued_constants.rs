//! Row constants issued in the problem's row arithmetic: a Real rounds to the
//! format, an Integer, Boolean, enumeration or index value is exact in it or
//! refused at its source.

use super::*;

impl ScalarCompiler<'_, '_> {
    /// The Real format the problem's rows are issued in.
    pub(super) fn real_format(&self) -> solve::SolveRealFormat {
        self.layout.pure_calls.borrow().arithmetic().real_format()
    }

    /// `value` as the problem's row arithmetic holds it; a finite value beyond
    /// that format's range is refused at its source. A Real is rounded to
    /// nearest, ties to even, even when it is whole (299792458 issues as
    /// 299792448 in binary32). An Integer, Boolean, enumeration or index value
    /// (`exact`) is never rounded: the format holds it exactly or it is refused.
    pub(super) fn issued_constant(
        &self,
        value: f64,
        exact: bool,
        span: Span,
    ) -> Result<f64, LowerError> {
        let format = self.real_format();
        let issued = format.issue(value).map_err(|overflow| {
            LowerError::unsupported(
                format!(
                    "constant {} overflows the {:?} row arithmetic",
                    overflow.value, overflow.format
                ),
                span,
            )
        })?;
        if exact && issued != value {
            return Err(LowerError::unsupported(
                format!("Integer constant {value} is not exactly a {format:?} value"),
                span,
            ));
        }
        Ok(issued)
    }

    /// An Integer, Boolean, enumeration or index constant: exact in the row
    /// format, or refused at its source.
    pub(super) fn integer_constant(
        &mut self,
        value: f64,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let value = self.issued_constant(value, true, span)?;
        self.emit_constant(value, span)
    }

    /// A Real constant, rounded to the row format.
    pub(super) fn constant(&mut self, value: f64, span: Span) -> Result<solve::Reg, LowerError> {
        let value = self.issued_constant(value, false, span)?;
        self.emit_constant(value, span)
    }

    fn emit_constant(&mut self, value: f64, span: Span) -> Result<solve::Reg, LowerError> {
        let dst = self.register(span)?;
        self.emit(solve::LinearOp::Const { dst, value })?;
        self.ledger.set_real(dst, value)?;
        self.set_integer_register(dst, exact_i64(value))?;
        Ok(dst)
    }
}
