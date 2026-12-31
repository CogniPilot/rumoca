// Generated from Rumoca.Tests by numerics_codegen.

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_rk4_interval(
    v0: f64,
    v1: f64,
) -> (f64, f64, f64) {
    let mut v2: f64;
    let mut v3: f64;
    let mut v4: f64;
    v2 = (v1 - v0);
    v3 = (f64::from_bits(4602678819172646912) * v2);
    v4 = (v0 + v3);
    (v2, v3, v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_rk4_endpoint(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
) -> f64 {
    let mut v6: f64;
    v6 = (v0 + ((v1 / f64::from_bits(4618441417868443648)) * (((v2 + (f64::from_bits(4611686018427387904) * v3)) + (f64::from_bits(4611686018427387904) * v4)) + v5)));
    v6
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_sample_position(
    v0: f64,
    v1: f64,
    v2: f64,
) -> f64 {
    let mut v3: f64;
    v3 = ((v1 - v0) / v2);
    v3
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_sample_hermite(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: bool,
) -> f64 {
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: f64;
    v8 = (v0 * v0);
    v9 = (v8 * v0);
    if v6 {
        v7 = (v2 + (v0 * (v4 - v2)));
    } else {
        v7 = (((((((f64::from_bits(4611686018427387904) * v9) - (f64::from_bits(4613937818241073152) * v8)) + f64::from_bits(4607182418800017408)) * v2) + ((((v9 - (f64::from_bits(4611686018427387904) * v8)) + v0) * v1) * v3)) + (((-(f64::from_bits(4611686018427387904) * v9)) + (f64::from_bits(4613937818241073152) * v8)) * v4)) + (((v9 - v8) * v1) * v5));
    }
    v7
}
