// Generated from Rumoca.DifferentialEquations.MethodSelection by numerics_codegen.

#[inline]
pub(super) fn initial_margin(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = 0.5;
    let __r3: f64 = __r0 * __r1;
    let __r4: f64 = __r2 - __r3;
    let __r5: f64 = 0.0;
    __out[0] = __r4;
    __out[1] = __r5;
    [__out[0]]
}

#[inline]
pub(super) fn endpoint_distance(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r0 - __r1;
    let __r4: f64 = __r3 / __r2;
    let __r5: f64 = __r4 * __r4;
    let __r6: f64 = 0.0;
    let __r7: f64 = 0.0;
    __out[0] = __r5;
    __out[1] = __r6;
    __out[2] = __r7;
    [__out[0]]
}

#[inline]
pub(super) fn rate_margin(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r0 * __r0;
    let __r4: f64 = __r3 * __r2;
    let __r5: f64 = __r1 - __r4;
    let __r6: f64 = 0.0;
    let __r7: f64 = 0.0;
    __out[0] = __r5;
    __out[1] = __r6;
    __out[2] = __r7;
    [__out[0]]
}
