//! The elementary Real functions of the simulation.
//!
//! The standard library forwards `sin`, `exp`, `pow` and the others to the C
//! library of the machine, and C libraries round the last digit differently
//! (glibc 2.39 and 2.43 already do). Constant folding, every Solve evaluator
//! and the functions called by compiled code all use these pure-Rust
//! implementations, so one model gives the same bits on every platform and in
//! every execution backend. `sqrt`, `floor`, `ceil`, `trunc` and `mul_add` are
//! exactly specified by IEEE 754 and stay standard-library calls.
//!
//! Names with an `f` suffix take and return binary32.

pub use libm::{
    acos, acosf, asin, asinf, atan, atan2, atan2f, atanf, cos, cosf, cosh, coshf, exp, expf, expm1,
    fma, hypot, log, log10, log10f, logf, pow, powf, sin, sinf, sinh, sinhf, tan, tanf, tanh,
    tanhf,
};

/// The same functions as methods. The solver kernels that `numerics_codegen`
/// generates call these, because a method of `f64` always wins over a trait's
/// method of the same name.
pub trait PortableReal {
    fn portable_ln(self) -> f64;
    fn portable_powf(self, exponent: f64) -> f64;
}

impl PortableReal for f64 {
    fn portable_ln(self) -> f64 {
        log(self)
    }

    fn portable_powf(self, exponent: f64) -> f64 {
        pow(self, exponent)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The expected bits are the same on every platform: a difference means a
    /// platform's own implementation, or another version of `libm`, is in use.
    #[test]
    fn functions_give_the_recorded_bits() {
        let x = 0.737_f64;
        let values = [
            ("sin", sin(x)),
            ("cos", cos(x)),
            ("tan", tan(x)),
            ("asin", asin(x)),
            ("acos", acos(x)),
            ("atan", atan(x)),
            ("sinh", sinh(x)),
            ("cosh", cosh(x)),
            ("tanh", tanh(x)),
            ("exp", exp(x)),
            ("log", log(x)),
            ("log10", log10(x)),
            ("atan2", atan2(x, -1.9)),
            ("pow", pow(x, 2.31)),
            ("hypot", hypot(x, 1.9)),
        ];
        let recorded: [u64; 15] = [
            0x3fe5_8197_d7f5_f765,
            0x3fe7_b214_1799_43fb,
            0x3fed_0b16_2ce3_4388,
            0x3fea_8410_2330_c836,
            0x3fe7_bfe6_8557_91fa,
            0x3fe4_52fa_2e8a_c5db,
            0x3fe9_c71a_fd60_5036,
            0x3ff4_8bae_d1f3_5109,
            0x3fe4_1314_b53e_6d81,
            0x4000_b79e_2851_bc92,
            0xbfd3_87dc_ca85_2cd1,
            0xbfc0_f6d3_4aa6_ab1c,
            0x4006_2c2a_612c_a06a,
            0x3fdf_9ffc_d5b5_eac0,
            0x4000_4daf_9219_2419,
        ];
        for ((name, value), bits) in values.into_iter().zip(recorded) {
            assert_eq!(value.to_bits(), bits, "{name}: {:#018x}", value.to_bits());
        }
    }
}
