// Generated from Rumoca.LinearAlgebra.Transformations by numerics_codegen.

#[inline]
pub(super) fn remainder_floor(y: [f64; 1]) -> [f64; 1] {
    let mut __out = [0.0; 1];
    let __r1: f64 = y[0];
    let __r2: f64 = 0.999999;
    let __r3: f64 = __r1 * __r2;
    __out[0] = __r3;
    [__out[0]]
}
