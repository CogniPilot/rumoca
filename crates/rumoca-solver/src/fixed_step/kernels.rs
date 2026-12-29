// Generated from Rumoca.DifferentialEquations.FixedStep by numerics_codegen.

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
pub(super) fn grid_count(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r0 / __r1;
    let __r3: f64 = __r2.floor();
    let __r4: f64 = 2.0;
    let __r5: f64 = __r2 - __r3;
    let __r6: f64 = __r4 * __r5;
    let __r7: f64 = __r6.floor();
    let __r8: f64 = __r3 + __r7;
    let __r10: f64 = 0.0;
    let __r9: f64 = __r10;
    let __r11: f64 = __r8;
    let __r12: f64 = __r9;
    __out[0] = __r11;
    __out[1] = __r12;
    [__out[0]]
}

#[inline]
pub(super) fn grid_time(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r0 * __r1;
    let __r4: f64 = 0.0;
    let __r3: f64 = __r4;
    let __r5: f64 = __r2;
    let __r6: f64 = __r3;
    __out[0] = __r5;
    __out[1] = __r6;
    [__out[0]]
}

#[inline]
pub(super) fn duration(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r1 - __r0;
    let __r4: f64 = 0.0;
    let __r3: f64 = __r4;
    let __r5: f64 = __r2;
    let __r6: f64 = __r3;
    __out[0] = __r5;
    __out[1] = __r6;
    [__out[0]]
}

#[inline]
pub(super) fn roundoff(y: [f64; 2]) -> [f64; 1] {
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
    let __r12: f64 = 0.0;
    let __r11: f64 = __r12;
    let __r13: f64 = __r10;
    let __r14: f64 = __r11;
    __out[0] = __r13;
    __out[1] = __r14;
    [__out[0]]
}

#[inline]
pub(super) fn bounds(y: [f64; 2]) -> [f64; 2] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r4: f64 = __r1 - __r0;
    let __r5: f64 = 100.0;
    let __r6: f64 = 0.0000000000000002220446049250313;
    let __r7: f64 = __r5 * __r6;
    let __r8: f64 = __r0.abs();
    let __r9: f64 = __r4.abs();
    let __r10: f64 = __r8 + __r9;
    let __r11: f64 = __r7 * __r10;
    let __r12: f64 = 0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000022250738585072014;
    let __r13: f64 = rumoca_real_max(__r11, __r12);
    let __r14: f64 = __r0 - __r13;
    let __r15: f64 = __r1 + __r13;
    let __r2: f64 = __r14;
    let __r3: f64 = __r15;
    __out[0] = __r2;
    __out[1] = __r3;
    [__out[0], __out[1]]
}

#[inline]
pub(super) fn interval(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r1 - __r0;
    let __r14: f64 = rumoca_real_min(__r2, __r3);
    let __r15: f64 = if __r13 <= __r14 { 1.0 } else { 0.0 };
    let __r16: f64 = __r15;
    let __r17: f64 = __r0;
    let __r18: f64 = __r1;
    let __r19: f64 = __r13;
    let __r20: f64 = __r14;
    let __result_21 = {
        let __captures: [f64; 5] = [__r16, __r17, __r18, __r19, __r20];
        let mut __result = [0.0; 2];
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
    __result[0] = __r2;
    __result[1] = __r1;
            }

        }

        if !__taken {
    let __r0: f64 = __captures[1];
    let __r1: f64 = __captures[2];
    let __r2: f64 = __captures[3];
    let __r3: f64 = __captures[4];
    let __r4: f64 = __r0 + __r3;
    __result[0] = __r3;
    __result[1] = __r4;
        }

        __result
    };
    let __r21: f64 = __result_21[0];
    let __r22: f64 = __result_21[1];
    let __r4: f64 = __r21;
    let __r5: f64 = __r22;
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
pub(super) fn fraction(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r3: f64 = if __r1 > __r0 { 1.0 } else { 0.0 };
    let __r4: f64 = 1.0;
    let __r5: f64 = 1.0;
    let __r6: f64 = 0.0;
    let __r7: f64 = y[2];
    let __r8: f64 = y[0];
    let __r9: f64 = __r7 - __r8;
    let __r10: f64 = y[1];
    let __r11: f64 = __r10 - __r8;
    let __r12: f64 = __r9 / __r11;
    let __r13: f64 = rumoca_real_max(__r6, __r12);
    let __r14: f64 = rumoca_real_min(__r5, __r13);
    let __r15: f64 = if __r3 != 0.0 { __r14 } else { __r4 };
    let __r18: f64 = 0.0;
    let __r16: f64 = __r18;
    let __r17: f64 = __r18;
    let __r19: f64 = __r15;
    let __r20: f64 = __r16;
    let __r21: f64 = __r17;
    __out[0] = __r19;
    __out[1] = __r20;
    __out[2] = __r21;
    [__out[0]]
}

#[inline]
pub(super) fn chord(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = 1.0;
    let __r4: f64 = __r3 - __r2;
    let __r5: f64 = __r4 * __r0;
    let __r6: f64 = __r2 * __r1;
    let __r7: f64 = __r5 + __r6;
    let __r10: f64 = 0.0;
    let __r8: f64 = __r10;
    let __r9: f64 = __r10;
    let __r11: f64 = __r7;
    let __r12: f64 = __r8;
    let __r13: f64 = __r9;
    __out[0] = __r11;
    __out[1] = __r12;
    __out[2] = __r13;
    [__out[0]]
}

#[inline]
pub(super) fn hermite(y: [f64; 6]) -> [f64; 1] {
    let mut __out = [0.0; 6];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = 1.0;
    let __r7: f64 = __r6 - __r5;
    let __r8: f64 = __r7 * __r0;
    let __r9: f64 = __r5 * __r1;
    let __r10: f64 = __r8 + __r9;
    let __r11: f64 = 1.0;
    let __r12: f64 = __r5 - __r11;
    let __r13: f64 = __r5 * __r12;
    let __r14: f64 = 1.0;
    let __r15: f64 = 2.0;
    let __r16: f64 = __r15 * __r5;
    let __r17: f64 = __r14 - __r16;
    let __r18: f64 = __r1 - __r0;
    let __r19: f64 = __r17 * __r18;
    let __r20: f64 = 1.0;
    let __r21: f64 = __r5 - __r20;
    let __r22: f64 = __r21 * __r4;
    let __r23: f64 = __r22 * __r2;
    let __r24: f64 = __r19 + __r23;
    let __r25: f64 = __r5 * __r4;
    let __r26: f64 = __r25 * __r3;
    let __r27: f64 = __r24 + __r26;
    let __r28: f64 = __r13 * __r27;
    let __r29: f64 = __r10 + __r28;
    let __r35: f64 = 0.0;
    let __r30: f64 = __r35;
    let __r31: f64 = __r35;
    let __r32: f64 = __r35;
    let __r33: f64 = __r35;
    let __r34: f64 = __r35;
    let __r36: f64 = __r29;
    let __r37: f64 = __r30;
    let __r38: f64 = __r31;
    let __r39: f64 = __r32;
    let __r40: f64 = __r33;
    let __r41: f64 = __r34;
    __out[0] = __r36;
    __out[1] = __r37;
    __out[2] = __r38;
    __out[3] = __r39;
    __out[4] = __r40;
    __out[5] = __r41;
    [__out[0]]
}

#[inline]
pub(super) fn advance(y: [f64; 3]) -> [f64; 1] {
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

#[inline]
pub(super) fn linear(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r2: f64 = y[2];
    let __r3: f64 = 0.0;
    let __r4: f64 = if __r2 <= __r3 { 1.0 } else { 0.0 };
    let __r5: f64 = 1.0;
    let __r6: f64 = if __r2 >= __r5 { 1.0 } else { 0.0 };
    let __r7: f64 = y[0];
    let __r8: f64 = y[2];
    let __r9: f64 = y[1];
    let __r10: f64 = __r9 - __r7;
    let __r11: f64 = __r8 * __r10;
    let __r12: f64 = __r7 + __r11;
    let __r13: f64 = if __r6 != 0.0 { __r9 } else { __r12 };
    let __r14: f64 = y[0];
    let __r15: f64 = if __r4 != 0.0 { __r14 } else { __r13 };
    let __r18: f64 = 0.0;
    let __r16: f64 = __r18;
    let __r17: f64 = __r18;
    let __r19: f64 = __r15;
    let __r20: f64 = __r16;
    let __r21: f64 = __r17;
    __out[0] = __r19;
    __out[1] = __r20;
    __out[2] = __r21;
    [__out[0]]
}

#[inline]
pub(super) fn cartesian(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r3 * __r2;
    let __r14: f64 = __r1 + __r13;
    let __r15: f64 = __r3 * __r14;
    let __r16: f64 = __r0 + __r15;
    let __r4: f64 = __r16;
    let __r5: f64 = __r14;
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
pub(super) fn right_hand_side(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r1 * __r0;
    let __r4: f64 = 0.0;
    let __r3: f64 = __r4;
    let __r5: f64 = __r2;
    let __r6: f64 = __r3;
    __out[0] = __r5;
    __out[1] = __r6;
    [__out[0]]
}

#[inline]
pub(super) fn endpoint(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r0 + __r1;
    let __r4: f64 = 0.0;
    let __r3: f64 = __r4;
    let __r5: f64 = __r2;
    let __r6: f64 = __r3;
    __out[0] = __r5;
    __out[1] = __r6;
    [__out[0]]
}
