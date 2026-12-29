//! One row for each precision and implementation. All rows receive the same bit fixtures.
use super::Operation;
use rumoca_core::real_math as real;

#[inline]
fn modelica_exp(x: f64) -> f64 {
    super::kernels::array_exponential(x).expect("valid exponential index")
}

#[inline]
fn modelica_hypot(x: f64, y: f64) -> f64 {
    super::kernels::array_hypotenuse(x, y).expect("valid norm operands")
}

macro_rules! operation {
    ($ty:ident, $name:literal, $variant:literal, $function:path, $host:path, $($i:literal),+) => {
        Operation {
            evaluate: |bits| {
                u64::from($function($($ty::from_bits(bits[$i] as _)),+).to_bits())
            },
            #[cfg(not(target_arch = "wasm32"))]
            info: super::native::Info {
                name: $name,
                variant: $variant,
                width: size_of::<$ty>() * 8,
                arity: [$($i),+].len(),
                measure: |inputs, repeats, host| {
                    if host {
                        super::native::time(inputs, repeats, |bits| $host($($ty::from_bits(bits[$i] as _)),+))
                    } else {
                        super::native::time(inputs, repeats, |bits| $function($($ty::from_bits(bits[$i] as _)),+))
                    }
                },
            },
        }
    };
}

pub(super) const OPERATIONS: &[Operation] = &[
    operation!(f64, "exp", "Modelica", modelica_exp, real::exp, 0),
    operation!(f64, "hypot", "Modelica", modelica_hypot, real::hypot, 0, 1),
    operation!(f64, "sin", "libm", real::sin, f64::sin, 0),
    operation!(f32, "sin", "libm", real::sinf, f32::sin, 0),
    operation!(f64, "cos", "libm", real::cos, f64::cos, 0),
    operation!(f32, "cos", "libm", real::cosf, f32::cos, 0),
    operation!(f64, "tan", "libm", real::tan, f64::tan, 0),
    operation!(f32, "tan", "libm", real::tanf, f32::tan, 0),
    operation!(f64, "asin", "libm", real::asin, f64::asin, 0),
    operation!(f32, "asin", "libm", real::asinf, f32::asin, 0),
    operation!(f64, "acos", "libm", real::acos, f64::acos, 0),
    operation!(f32, "acos", "libm", real::acosf, f32::acos, 0),
    operation!(f64, "atan", "libm", real::atan, f64::atan, 0),
    operation!(f32, "atan", "libm", real::atanf, f32::atan, 0),
    operation!(f64, "atan2", "libm", real::atan2, f64::atan2, 0, 1),
    operation!(f32, "atan2", "libm", real::atan2f, f32::atan2, 0, 1),
    operation!(f64, "sinh", "libm", real::sinh, f64::sinh, 0),
    operation!(f32, "sinh", "libm", real::sinhf, f32::sinh, 0),
    operation!(f64, "cosh", "libm", real::cosh, f64::cosh, 0),
    operation!(f32, "cosh", "libm", real::coshf, f32::cosh, 0),
    operation!(f64, "tanh", "libm", real::tanh, f64::tanh, 0),
    operation!(f32, "tanh", "libm", real::tanhf, f32::tanh, 0),
    operation!(f64, "exp", "libm", real::exp, f64::exp, 0),
    operation!(f32, "exp", "libm", real::expf, f32::exp, 0),
    operation!(f64, "log", "libm", real::log, f64::ln, 0),
    operation!(f32, "log", "libm", real::logf, f32::ln, 0),
    operation!(f64, "log10", "libm", real::log10, f64::log10, 0),
    operation!(f32, "log10", "libm", real::log10f, f32::log10, 0),
    operation!(f64, "pow", "libm", real::pow, f64::powf, 0, 1),
    operation!(f32, "pow", "libm", real::powf, f32::powf, 0, 1),
    operation!(f64, "expm1", "libm", real::expm1, f64::exp_m1, 0),
    operation!(f64, "hypot", "libm", real::hypot, f64::hypot, 0, 1),
    operation!(f64, "sqrt", "IEEE", f64::sqrt, f64::sqrt, 0),
    operation!(f32, "sqrt", "IEEE", f32::sqrt, f32::sqrt, 0),
    operation!(f64, "abs", "IEEE", f64::abs, f64::abs, 0),
    operation!(f32, "abs", "IEEE", f32::abs, f32::abs, 0),
    operation!(f64, "ceil", "IEEE", f64::ceil, f64::ceil, 0),
    operation!(f32, "ceil", "IEEE", f32::ceil, f32::ceil, 0),
    operation!(f64, "floor", "IEEE", f64::floor, f64::floor, 0),
    operation!(f32, "floor", "IEEE", f32::floor, f32::floor, 0),
    operation!(f64, "trunc", "IEEE", f64::trunc, f64::trunc, 0),
    operation!(f32, "trunc", "IEEE", f32::trunc, f32::trunc, 0),
    operation!(f64, "mul_add", "IEEE", f64::mul_add, f64::mul_add, 0, 1, 2),
    operation!(f32, "mul_add", "IEEE", f32::mul_add, f32::mul_add, 0, 1, 2),
];
