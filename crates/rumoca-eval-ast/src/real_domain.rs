//! Real argument contracts in MLS 3.7 §§3.7.1 and 3.7.3.
//! The caller owns name resolution, value demand and diagnostic locations.

use rumoca_core::BuiltinFunction;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RealDomain {
    Nonnegative,
    Positive,
    UnitInterval,
}

impl RealDomain {
    pub fn of(function: BuiltinFunction) -> Option<Self> {
        match function {
            BuiltinFunction::Sqrt => Some(Self::Nonnegative),
            BuiltinFunction::Log | BuiltinFunction::Log10 => Some(Self::Positive),
            BuiltinFunction::Asin | BuiltinFunction::Acos => Some(Self::UnitInterval),
            _ => None,
        }
    }

    pub fn requirement(self) -> &'static str {
        match self {
            Self::Nonnegative => "x >= 0",
            Self::Positive => "x > 0",
            Self::UnitInterval => "-1 <= x <= 1",
        }
    }

    /// Only a known finite operand can prove a source domain violation.
    /// Unresolved values and IEEE extensions are outside this proof.
    pub fn check(self, operand: Option<f64>) -> Result<Option<f64>, f64> {
        let Some(x) = operand.filter(|x| x.is_finite()) else {
            return Ok(None);
        };
        let valid = match self {
            Self::Nonnegative => x >= 0.0,
            Self::Positive => x > 0.0,
            Self::UnitInterval => (-1.0..=1.0).contains(&x),
        };
        if valid { Ok(Some(x)) } else { Err(x) }
    }
}

/// A speculative AST fold must not feed an invalid result into another
/// expression. Active source diagnostics use the same domain check.
pub fn fold_unary(function: BuiltinFunction, x: f64) -> Option<f64> {
    if let Some(domain) = RealDomain::of(function) {
        domain.check(Some(x)).ok()??;
    }
    rumoca_core::apply_scalar_unary_math(function, x)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn closed_boundaries_and_unresolved_values_are_distinct() {
        use BuiltinFunction::{Acos, Asin, Log, Log10, Sqrt};
        for (function, valid, invalid) in [
            (Sqrt, -0.0, -1.0),
            (Log, 1.0, 0.0),
            (Log10, 1.0, -1.0),
            (Asin, -1.0, -1.01),
            (Acos, 1.0, 1.01),
        ] {
            let domain = RealDomain::of(function).unwrap();
            assert_eq!(domain.check(None), Ok(None));
            assert_eq!(domain.check(Some(valid)), Ok(Some(valid)));
            assert_eq!(domain.check(Some(invalid)), Err(invalid));
            assert!(fold_unary(function, invalid).is_none());
            assert!(fold_unary(function, valid).is_some());
        }
    }
}
