// Generated from Rumoca.DifferentialEquations.FixedStep by numerics_codegen.

#[inline]
pub(super) fn stage_time(y: [f64; 4]) -> [f64; 1] {
    let mut __out = [0.0; 4];
    let __r3: f64 = y[3];
    let __r4: f64 = 0.0;
    let __r5: f64 = if __r3 == __r4 { 1.0 } else { 0.0 };
    let __r6: f64 = 1.0;
    let __r7: f64 = if __r3 == __r6 { 1.0 } else { 0.0 };
    let __r8: f64 = y[0];
    let __r9: f64 = y[3];
    let __r10: f64 = y[1];
    let __r11: f64 = __r9 * __r10;
    let __r12: f64 = __r8 + __r11;
    let __r13: f64 = y[2];
    let __r14: f64 = if __r7 != 0.0 { __r13 } else { __r12 };
    let __r15: f64 = y[0];
    let __r16: f64 = if __r5 != 0.0 { __r15 } else { __r14 };
    let __r20: f64 = 0.0;
    let __r17: f64 = __r20;
    let __r18: f64 = __r20;
    let __r19: f64 = __r20;
    let __r21: f64 = __r16;
    let __r22: f64 = __r17;
    let __r23: f64 = __r18;
    let __r24: f64 = __r19;
    __out[0] = __r21;
    __out[1] = __r22;
    __out[2] = __r23;
    __out[3] = __r24;
    [__out[0]]
}

#[inline]
pub(super) fn accumulate(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r1 * __r2;
    let __r4: f64 = __r0 + __r3;
    let __r7: f64 = 0.0;
    let __r5: f64 = __r7;
    let __r6: f64 = __r7;
    let __r8: f64 = __r4;
    let __r9: f64 = __r5;
    let __r10: f64 = __r6;
    __out[0] = __r8;
    __out[1] = __r9;
    __out[2] = __r10;
    [__out[0]]
}
