// Generated from Rumoca.DifferentialEquations.BackwardDifferences by numerics_codegen.

#[allow(dead_code, unused_parens)]
#[inline]
fn rumoca_real_min(a: f64, b: f64) -> f64 {
    (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a < b)) { a } else { b }) })
}

#[allow(dead_code, unused_parens)]
#[inline]
fn rumoca_real_max(a: f64, b: f64) -> f64 {
    (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a > b)) { a } else { b }) })
}

#[inline]
pub(crate) fn proposal(y: [f64; 3]) -> [f64; 3] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r6: f64 = __r1 - __r0;
    let __r7: f64 = __r6 - __r2;
    let __r8: f64 = 100.0;
    let __r9: f64 = 0.0000000000000002220446049250313;
    let __r10: f64 = __r8 * __r9;
    let __r11: f64 = __r0.abs();
    let __r12: f64 = __r6.abs();
    let __r13: f64 = __r11 + __r12;
    let __r14: f64 = __r10 * __r13;
    let __r15: f64 = 0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000022250738585072014;
    let __r16: f64 = rumoca_real_max(__r14, __r15);
    let __r17: f64 = if __r7 <= __r16 { 1.0 } else { 0.0 };
    let __r18: f64 = if __r17 != 0.0 { __r6 } else { __r2 };
    let __r19: f64 = __r0 + __r2;
    let __r20: f64 = 100.0;
    let __r21: f64 = 0.0000000000000002220446049250313;
    let __r22: f64 = __r20 * __r21;
    let __r23: f64 = __r0.abs();
    let __r24: f64 = __r6.abs();
    let __r25: f64 = __r23 + __r24;
    let __r26: f64 = __r22 * __r25;
    let __r27: f64 = 0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000022250738585072014;
    let __r28: f64 = rumoca_real_max(__r26, __r27);
    let __r29: f64 = if __r7 <= __r28 { 1.0 } else { 0.0 };
    let __r30: f64 = if __r29 != 0.0 { __r1 } else { __r19 };
    let __r31: f64 = __r30 - __r0;
    let __r3: f64 = __r18;
    let __r4: f64 = __r30;
    let __r5: f64 = __r31;
    __out[0] = __r3;
    __out[1] = __r4;
    __out[2] = __r5;
    [__out[0], __out[1], __out[2]]
}

#[inline]
pub(crate) fn step_floor(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = 0.0000000000000008881784197001252;
    let __r3: f64 = __r1.abs();
    let __r4: f64 = __r2 * __r3;
    let __r5: f64 = 0.0000000000001;
    let __r6: f64 = rumoca_real_min(__r4, __r5);
    let __r7: f64 = 2.0;
    let __r10: f64 = 0.00000000000002220446049250313;
    let __r11: f64 = __r0.abs();
    let __r12: f64 = 0.0;
    let __r13: f64 = __r12.abs();
    let __r14: f64 = __r11 + __r13;
    let __r15: f64 = __r10 * __r14;
    let __r16: f64 = 0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000022250738585072014;
    let __r17: f64 = rumoca_real_max(__r15, __r16);
    let __r18: f64 = __r7 * __r17;
    let __r19: f64 = rumoca_real_max(__r6, __r18);
    let __r21: f64 = 0.0;
    let __r20: f64 = __r21;
    let __r22: f64 = __r19;
    let __r23: f64 = __r20;
    __out[0] = __r22;
    __out[1] = __r23;
    [__out[0]]
}

#[inline]
pub(crate) fn start_limit(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r1 - __r0;
    let __r4: f64 = rumoca_real_min(__r2, __r3);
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

#[inline]
pub(crate) fn midpoint_time(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = 0.5;
    let __r7: f64 = __r2 * __r1;
    let __r8: f64 = __r0 + __r7;
    let __r10: f64 = 0.0;
    let __r9: f64 = __r10;
    let __r11: f64 = __r8;
    let __r12: f64 = __r9;
    __out[0] = __r11;
    __out[1] = __r12;
    [__out[0]]
}

#[inline]
pub(crate) fn shift(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r0 / __r1;
    let __r4: f64 = 0.0;
    let __r3: f64 = __r4;
    let __r5: f64 = __r2;
    let __r6: f64 = __r3;
    __out[0] = __r5;
    __out[1] = __r6;
    [__out[0]]
}

#[inline]
pub(crate) fn retry(y: [f64; 1]) -> [f64; 1] {
    let mut __out = [0.0; 1];
    let __r1: f64 = y[0];
    let __r2: f64 = 0.25;
    let __r3: f64 = __r2 * __r1;
    __out[0] = __r3;
    [__out[0]]
}

#[inline]
pub(crate) fn sample_coordinates(y: [f64; 3]) -> [f64; 2] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r10: f64 = rumoca_real_min(__r1, __r2);
    let __r11: f64 = rumoca_real_max(__r0, __r10);
    let __r12: f64 = __r1 - __r0;
    let __r13: f64 = __r11 - __r0;
    let __r14: f64 = __r13 / __r12;
    let __r15: f64 = __r11 - __r1;
    let __r16: f64 = __r15 / __r12;
    let __r3: f64 = __r14;
    let __r4: f64 = __r16;
    let __r6: f64 = 0.0;
    let __r5: f64 = __r6;
    let __r7: f64 = __r3;
    let __r8: f64 = __r4;
    let __r9: f64 = __r5;
    __out[0] = __r7;
    __out[1] = __r8;
    __out[2] = __r9;
    [__out[0], __out[1]]
}

#[inline]
pub(crate) fn newton_tolerance(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = 0.03;
    let __r3: f64 = __r0.sqrt();
    let __r4: f64 = 10.0;
    let __r5: f64 = __r4 * __r1;
    let __r6: f64 = rumoca_real_max(__r0, __r1);
    let __r7: f64 = __r5 / __r6;
    let __r8: f64 = rumoca_real_max(__r3, __r7);
    let __r9: f64 = rumoca_real_min(__r2, __r8);
    let __r11: f64 = 0.0;
    let __r10: f64 = __r11;
    let __r12: f64 = __r9;
    let __r13: f64 = __r10;
    __out[0] = __r12;
    __out[1] = __r13;
    [__out[0]]
}

#[inline]
pub(crate) fn starter_differences(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r0 / __r1;
    let __r14: f64 = __r13 * __r0;
    let __r15: f64 = __r3 - __r2;
    let __r16: f64 = __r14 * __r15;
    let __r17: f64 = __r0 * __r2;
    let __r18: f64 = 0.5;
    let __r19: f64 = __r18 * __r16;
    let __r20: f64 = __r17 - __r19;
    let __r4: f64 = __r20;
    let __r5: f64 = __r16;
    let __r8: f64 = 0.0;
    let __r6: f64 = __r8;
    let __r7: f64 = __r8;
    let __r9: f64 = __r4;
    let __r10: f64 = __r5;
    let __r11: f64 = __r6;
    let __r12: f64 = __r7;
    __out[0] = __r9;
    __out[1] = __r10;
    __out[2] = __r11;
    __out[3] = __r12;
    [__out[0], __out[1]]
}

#[inline]
pub(crate) const fn order_1() -> [f64; 3] {
    let mut __out = [0.0; 3];
    let __r0: f64 = 1.0;
    let __r1: f64 = 1.185;
    let __r2: f64 = 0.315;
    __out[0] = __r0;
    __out[1] = __r1;
    __out[2] = __r2;
    [__out[0], __out[1], __out[2]]
}

#[inline]
pub(crate) const fn order_2() -> [f64; 3] {
    let mut __out = [0.0; 3];
    let __r0: f64 = 1.5;
    let __r1: f64 = 1.6666666666666667;
    let __r2: f64 = 0.16666666666666666;
    __out[0] = __r0;
    __out[1] = __r1;
    __out[2] = __r2;
    [__out[0], __out[1], __out[2]]
}

#[inline]
pub(crate) const fn order_3() -> [f64; 3] {
    let mut __out = [0.0; 3];
    let __r0: f64 = 1.8333333333333333;
    let __r1: f64 = 1.9842166666666667;
    let __r2: f64 = 0.09911666666666669;
    __out[0] = __r0;
    __out[1] = __r1;
    __out[2] = __r2;
    [__out[0], __out[1], __out[2]]
}

#[inline]
pub(crate) const fn order_4() -> [f64; 3] {
    let mut __out = [0.0; 3];
    let __r0: f64 = 2.0833333333333335;
    let __r1: f64 = 2.1697916666666672;
    let __r2: f64 = 0.11354166666666667;
    __out[0] = __r0;
    __out[1] = __r1;
    __out[2] = __r2;
    [__out[0], __out[1], __out[2]]
}

#[inline]
pub(crate) const fn order_5() -> [f64; 3] {
    let mut __out = [0.0; 3];
    let __r0: f64 = 2.283333333333333;
    let __r1: f64 = 2.283333333333333;
    let __r2: f64 = 0.16666666666666666;
    __out[0] = __r0;
    __out[1] = __r1;
    __out[2] = __r2;
    [__out[0], __out[1], __out[2]]
}
