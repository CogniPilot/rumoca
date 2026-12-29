// Generated from Rumoca.DifferentialEquations.BackwardDifferences by numerics_codegen.

use rumoca_core::real_math::PortableReal;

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
pub(crate) fn rejection_factor(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r5: f64 = 0.0;
    let __r6: f64 = if __r0 <= __r5 { 1.0 } else { 0.0 };
    let __r7: f64 = y[2];
    let __r8: f64 = 0.0;
    let __r9: f64 = if __r7 > __r8 { 1.0 } else { 0.0 };
    let __r10: f64 = 0.9;
    let __r11: f64 = 0.5;
    let __r12: f64 = if __r9 != 0.0 { __r11 } else { __r10 };
    let __r14: f64 = 0.2;
    let __r15: f64 = 0.9;
    let __r16: f64 = y[0];
    let __r17: f64 = 1.0;
    let __r18: f64 = y[1];
    let __r19: f64 = 1.0;
    let __r20: f64 = __r18 + __r19;
    let __r21: f64 = __r17 / __r20;
    let __r22: f64 = -__r21;
    let __r23: f64 = __r16.portable_powf(__r22);
    let __r24: f64 = __r15 * __r23;
    let __r25: f64 = rumoca_real_max(__r14, __r24);
    let __r26: f64 = rumoca_real_min(__r12, __r25);
    let __r27: f64 = if __r6 != 0.0 { __r12 } else { __r26 };
    let __r30: f64 = 0.0;
    let __r28: f64 = __r30;
    let __r29: f64 = __r30;
    let __r31: f64 = __r27;
    let __r32: f64 = __r28;
    let __r33: f64 = __r29;
    __out[0] = __r31;
    __out[1] = __r32;
    __out[2] = __r33;
    [__out[0]]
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
pub(crate) fn growth_boundary(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r4: f64 = 0.00000000000002220446049250313;
    let __r5: f64 = __r0.abs();
    let __r6: f64 = __r1.abs();
    let __r7: f64 = __r5 + __r6;
    let __r8: f64 = __r4 * __r7;
    let __r9: f64 = 0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000022250738585072014;
    let __r10: f64 = rumoca_real_max(__r8, __r9);
    let __r11: f64 = __r1 + __r10;
    let __r13: f64 = 0.0;
    let __r12: f64 = __r13;
    let __r14: f64 = __r11;
    let __r15: f64 = __r12;
    __out[0] = __r14;
    __out[1] = __r15;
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
pub(crate) fn maximum(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = rumoca_real_max(__r0, __r1);
    let __r4: f64 = 0.0;
    let __r3: f64 = __r4;
    let __r5: f64 = __r2;
    let __r6: f64 = __r3;
    __out[0] = __r5;
    __out[1] = __r6;
    [__out[0]]
}

#[inline]
pub(crate) fn minimum(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = rumoca_real_min(__r0, __r1);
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
pub(crate) fn residual(y: [f64; 5]) -> [f64; 1] {
    let mut __out = [0.0; 5];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = __r0 * __r4;
    let __r6: f64 = __r5 - __r2;
    let __r7: f64 = __r6 / __r1;
    let __r8: f64 = __r7 - __r3;
    let __r13: f64 = 0.0;
    let __r9: f64 = __r13;
    let __r10: f64 = __r13;
    let __r11: f64 = __r13;
    let __r12: f64 = __r13;
    let __r14: f64 = __r8;
    let __r15: f64 = __r9;
    let __r16: f64 = __r10;
    let __r17: f64 = __r11;
    let __r18: f64 = __r12;
    __out[0] = __r14;
    __out[1] = __r15;
    __out[2] = __r16;
    __out[3] = __r17;
    __out[4] = __r18;
    [__out[0]]
}

#[inline]
pub(crate) fn correct(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r3 * __r2;
    let __r14: f64 = __r1 + __r13;
    let __r15: f64 = __r0 + __r14;
    let __r4: f64 = __r14;
    let __r5: f64 = __r15;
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
pub(crate) fn start_grid(y: [f64; 4]) -> [f64; 3] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r2.sqrt();
    let __r14: f64 = __r1 * __r13;
    let __r15: f64 = 1.0;
    let __r16: f64 = if __r14 < __r15 { 1.0 } else { 0.0 };
    let __r17: f64 = 0.05;
    let __r18: f64 = 0.5;
    let __r19: f64 = if __r16 != 0.0 { __r17 } else { __r18 };
    let __r20: f64 = rumoca_real_max(__r19, __r1);
    let __r21: f64 = __r19 / __r20;
    let __r22: f64 = __r21.sqrt();
    let __r23: f64 = __r0 * __r22;
    let __r24: f64 = 0.0;
    let __r25: f64 = if __r1 > __r24 { 1.0 } else { 0.0 };
    let __r26: f64 = __r25;
    let __r27: f64 = __r0;
    let __r28: f64 = __r1;
    let __r29: f64 = __r2;
    let __r30: f64 = __r3;
    let __r31: f64 = __r19;
    let __result_32 = {
        let __captures: [f64; 6] = [__r26, __r27, __r28, __r29, __r30, __r31];
        let mut __result = [0.0; 1];
        let mut __taken = false;
        if !__taken {
            let mut __condition = [0.0; 1];
            {
    let __r0: f64 = __captures[0];
    __condition[0] = __r0;
            }

            if __condition[0] != 0.0 {
                __taken = true;
    let __r0: f64 = __captures[1];
    let __r1: f64 = __captures[2];
    let __r2: f64 = __captures[3];
    let __r3: f64 = __captures[4];
    let __r4: f64 = __captures[5];
    let __r5: f64 = 0.3333333333333333;
    let __r6: f64 = __r4.portable_powf(__r5);
    let __r7: f64 = 0.3333333333333333;
    let __r8: f64 = __r2.portable_powf(__r7);
    let __r9: f64 = __r8 * __r1;
    let __r10: f64 = __r9.sqrt();
    let __r11: f64 = __r6 / __r10;
    let __r12: f64 = 25.0;
    let __r13: f64 = rumoca_real_min(__r12, __r11);
    let __r14: f64 = __r0 * __r13;
    let __r15: f64 = rumoca_real_min(__r3, __r14);
    __result[0] = __r15;
            }

        }

        if !__taken {
    let __r0: f64 = __captures[1];
    let __r1: f64 = __captures[2];
    let __r2: f64 = __captures[3];
    let __r3: f64 = __captures[4];
    let __r4: f64 = __captures[5];
    let __r5: f64 = 0.0;
    __result[0] = __r5;
        }

        __result
    };
    let __r32: f64 = __result_32[0];
    let __r33: f64 = 0.5;
    let __r34: f64 = 1.0;
    let __r35: f64 = if __r16 != 0.0 { __r33 } else { __r34 };
    let __r36: f64 = 2.0;
    let __r37: f64 = __r36 * __r23;
    let __r38: f64 = if __r32 >= __r37 { 1.0 } else { 0.0 };
    let __r39: f64 = 0.0;
    let __r40: f64 = if __r16 != 0.0 { __r38 } else { __r39 };
    let __r41: f64 = 0.0;
    let __r42: f64 = if __r40 != 0.0 { __r32 } else { __r41 };
    let __r4: f64 = __r23;
    let __r5: f64 = __r35;
    let __r6: f64 = __r42;
    let __r8: f64 = 0.0;
    let __r7: f64 = __r8;
    let __r9: f64 = __r4;
    let __r10: f64 = __r5;
    let __r11: f64 = __r6;
    let __r12: f64 = __r7;
    __out[0] = __r9;
    __out[1] = __r10;
    __out[2] = __r11;
    __out[3] = __r12;
    [__out[0], __out[1], __out[2]]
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
