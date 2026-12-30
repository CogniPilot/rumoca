//! The one Binary64 math ABI shared by every emitted model module.
//!
//! Emitted modules import `env.<symbol>` for each [`MathImport`]. Guests that
//! carry a model (the fixed FMI-LS core and the browser kernel host) export
//! exactly these symbols, all implemented by the shared Real functions, so the
//! result does not depend on the embedding engine's own math library.

use crate::emit::MathImport;
use rumoca_core::real_math;

/// Evaluate one ABI function; lower arities ignore unused arguments.
pub(crate) fn evaluate(import: MathImport, lhs: f64, rhs: f64, addend: f64) -> f64 {
    match import {
        MathImport::Abs => lhs.abs(),
        MathImport::Sin => real_math::sin(lhs),
        MathImport::Cos => real_math::cos(lhs),
        MathImport::Tan => real_math::tan(lhs),
        MathImport::Asin => real_math::asin(lhs),
        MathImport::Acos => real_math::acos(lhs),
        MathImport::Atan => real_math::atan(lhs),
        MathImport::Sinh => real_math::sinh(lhs),
        MathImport::Cosh => real_math::cosh(lhs),
        MathImport::Tanh => real_math::tanh(lhs),
        MathImport::Exp => real_math::exp(lhs),
        MathImport::Log => real_math::log(lhs),
        MathImport::Log10 => real_math::log10(lhs),
        MathImport::Pow => real_math::pow(lhs, rhs),
        MathImport::Atan2 => real_math::atan2(lhs, rhs),
        // A wasm mul_add libcall could re-enter the guest's exported fma symbol.
        MathImport::Fma => real_math::fma(lhs, rhs, addend),
    }
}

/// Exported ABI symbols, only in guests that provide them to a linked model.
#[cfg(any(
    all(target_arch = "wasm32", target_os = "unknown"),
    all(
        feature = "fixed-native-guest-receiver",
        target_arch = "wasm32",
        target_os = "wasi",
        target_env = "p2"
    )
))]
mod exports {
    #![allow(unsafe_code)]
    use super::{MathImport, evaluate};

    macro_rules! unary {
        ($($name:ident => $import:ident),* $(,)?) => {$(
            #[unsafe(no_mangle)]
            pub(super) extern "C" fn $name(x: f64) -> f64 {
                evaluate(MathImport::$import, x, 0.0, 0.0)
            }
        )*};
    }
    macro_rules! binary {
        ($($name:ident => $import:ident),* $(,)?) => {$(
            #[unsafe(no_mangle)]
            pub(super) extern "C" fn $name(x: f64, y: f64) -> f64 {
                evaluate(MathImport::$import, x, y, 0.0)
            }
        )*};
    }
    unary! {
        abs => Abs, sin => Sin, cos => Cos, tan => Tan, asin => Asin, acos => Acos,
        atan => Atan, sinh => Sinh, cosh => Cosh, tanh => Tanh, exp => Exp,
        log => Log, log10 => Log10,
    }
    binary! { pow => Pow, atan2 => Atan2 }

    #[unsafe(no_mangle)]
    pub(super) extern "C" fn fma(x: f64, y: f64, z: f64) -> f64 {
        evaluate(MathImport::Fma, x, y, z)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn abi_follows_c99_edge_cases_the_reference_interpreter_uses() {
        let pow = |a, b| evaluate(MathImport::Pow, a, b, 0.0);
        assert_eq!(pow(1.0, f64::INFINITY), 1.0);
        assert_eq!(pow(-1.0, f64::NEG_INFINITY), 1.0);
        assert_eq!(pow(1.0, f64::NAN), 1.0);
        assert_eq!(pow(f64::NAN, 0.0), 1.0);
        assert_eq!(
            evaluate(MathImport::Atan2, 0.0, -1.0, 0.0),
            std::f64::consts::PI
        );
        assert_eq!(
            evaluate(MathImport::Abs, -0.0, 0.0, 0.0).to_bits(),
            0.0f64.to_bits()
        );
    }

    #[test]
    fn cancellation_in_a_fused_product_rounds_only_once() {
        let delta = 2.0_f64.powi(-30);
        assert_eq!(
            evaluate(MathImport::Fma, 1.0 + delta, 1.0 - delta, -1.0),
            -delta * delta
        );
    }

    #[test]
    fn every_abi_symbol_is_total_over_special_inputs() {
        for import in MathImport::ALL {
            for value in [0.0, -0.0, 1.0, f64::INFINITY, f64::NEG_INFINITY, f64::NAN] {
                let _ = evaluate(import, value, value, 0.0);
            }
        }
    }
}
