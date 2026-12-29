// Generated from Rumoca.LinearAlgebra.Transformations by numerics_codegen.

#[inline]
pub(super) fn rank_threshold(y: [f64; 4]) -> [f64; 1] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_max(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a > b)) { a } else { b }) })
    }
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = rumoca_real_max(__r0, __r1);
    let __r5: f64 = __r4 * __r2;
    let __r6: f64 = __r5 * __r3;
    let __r10: f64 = 0.0;
    let __r7: f64 = __r10;
    let __r8: f64 = __r10;
    let __r9: f64 = __r10;
    let __r11: f64 = __r6;
    let __r12: f64 = __r7;
    let __r13: f64 = __r8;
    let __r14: f64 = __r9;
    __out[0] = __r11;
    __out[1] = __r12;
    __out[2] = __r13;
    __out[3] = __r14;
    [__out[0]]
}

#[inline]
pub(super) fn low_line(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r2: f64 = 0.0;
    let __r3: f64 = if __r0 > __r2 { 1.0 } else { 0.0 };
    let __r4: f64 = 0.0;
    let __r5: f64 = y[0];
    let __r6: f64 = 0.000000014901161193847656;
    let __r7: f64 = y[1];
    let __r8: f64 = __r6 * __r7;
    let __r9: f64 = if __r5 <= __r8 { 1.0 } else { 0.0 };
    let __r10: f64 = if __r3 != 0.0 { __r9 } else { __r4 };
    let __r11: f64 = 0.0;
    let __r12: f64 = 1.0;
    let __r13: f64 = if __r10 != 0.0 { __r12 } else { __r11 };
    let __r15: f64 = 0.0;
    let __r14: f64 = __r15;
    let __r16: f64 = __r13;
    let __r17: f64 = __r14;
    __out[0] = __r16;
    __out[1] = __r17;
    [__out[0]]
}

#[inline]
pub(super) fn line_scale(y: [f64; 3]) -> [f64; 1] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_min(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a < b)) { a } else { b }) })
    }
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = 0.0;
    let __r4: f64 = if __r2 > __r3 { 1.0 } else { 0.0 };
    let __r12: f64 = __r0 / __r1;
    let __r13: f64 = __r1 / __r0;
    let __r14: f64 = if __r4 != 0.0 { __r13 } else { __r12 };
    let __r15: f64 = __r14.ln();
    let __r16: f64 = 2.0;
    let __r17: f64 = __r16.ln();
    let __r18: f64 = __r15 / __r17;
    let __r19: f64 = __r18.floor();
    let __r20: f64 = 1023.0;
    let __r21: f64 = rumoca_real_min(__r20, __r19);
    let __r22: f64 = 2.0;
    let __r23: f64 = __r22.powf(__r21);
    let __r24: f64 = 2.0;
    let __r25: f64 = __r24 * __r23;
    let __r26: f64 = if __r25 <= __r14 { 1.0 } else { 0.0 };
    let __r27: f64 = if __r26 != 0.0 { __r25 } else { __r23 };
    let __r28: f64 = if __r23 > __r14 { 1.0 } else { 0.0 };
    let __r29: f64 = 2.0;
    let __r30: f64 = __r23 / __r29;
    let __r31: f64 = if __r28 != 0.0 { __r30 } else { __r27 };
    let __r32: f64 = 2.0;
    let __r33: f64 = __r32 * __r31;
    let __r34: f64 = if __r31 == __r14 { 1.0 } else { 0.0 };
    let __r35: f64 = 1.0;
    let __r36: f64 = if __r4 != 0.0 { __r35 } else { __r34 };
    let __r37: f64 = if __r36 != 0.0 { __r31 } else { __r33 };
    let __r5: f64 = __r37;
    let __r8: f64 = 0.0;
    let __r6: f64 = __r8;
    let __r7: f64 = __r8;
    let __r9: f64 = __r5;
    let __r10: f64 = __r6;
    let __r11: f64 = __r7;
    __out[0] = __r9;
    __out[1] = __r10;
    __out[2] = __r11;
    [__out[0]]
}

#[inline]
pub(super) fn remainder_floor(y: [f64; 1]) -> [f64; 1] {
    let mut __out = [0.0; 1];
    let __r1: f64 = y[0];
    let __r2: f64 = 0.999999;
    let __r3: f64 = __r1 * __r2;
    __out[0] = __r3;
    [__out[0]]
}

#[inline]
pub(super) fn scale_entry(y: [f64; 2]) -> [f64; 1] {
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
pub(super) fn prefer_pivot(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r5: f64 = __r0.abs();
    let __r6: f64 = __r1.abs();
    let __r7: f64 = if __r5 > __r6 { 1.0 } else { 0.0 };
    let __r8: f64 = y[2];
    let __r9: f64 = 0.0;
    let __r10: f64 = if __r8 > __r9 { 1.0 } else { 0.0 };
    let __r11: f64 = 0.0;
    let __r12: f64 = y[0];
    let __r13: f64 = 0.0;
    let __r14: f64 = if __r12 != __r13 { 1.0 } else { 0.0 };
    let __r15: f64 = if __r10 != 0.0 { __r14 } else { __r11 };
    let __r16: f64 = 0.0;
    let __r17: f64 = __r12.abs();
    let __r18: f64 = y[1];
    let __r19: f64 = __r18.abs();
    let __r20: f64 = if __r17 == __r19 { 1.0 } else { 0.0 };
    let __r21: f64 = if __r15 != 0.0 { __r20 } else { __r16 };
    let __r22: f64 = 1.0;
    let __r23: f64 = if __r7 != 0.0 { __r22 } else { __r21 };
    let __r24: f64 = 0.0;
    let __r25: f64 = 1.0;
    let __r26: f64 = if __r23 != 0.0 { __r25 } else { __r24 };
    let __r29: f64 = 0.0;
    let __r27: f64 = __r29;
    let __r28: f64 = __r29;
    let __r30: f64 = __r26;
    let __r31: f64 = __r27;
    let __r32: f64 = __r28;
    __out[0] = __r30;
    __out[1] = __r31;
    __out[2] = __r32;
    [__out[0]]
}

#[inline]
pub(super) fn normalize(y: [f64; 2]) -> [f64; 1] {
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
pub(super) fn multiplier(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r1: f64 = y[1];
    let __r2: f64 = __r1.abs();
    let __r3: f64 = 0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000022250738585072014;
    let __r4: f64 = if __r2 < __r3 { 1.0 } else { 0.0 };
    let __r5: f64 = y[0];
    let __r6: f64 = 1.0;
    let __r7: f64 = y[1];
    let __r8: f64 = __r6 / __r7;
    let __r9: f64 = __r5 * __r8;
    let __r10: f64 = __r5 / __r7;
    let __r11: f64 = if __r4 != 0.0 { __r10 } else { __r9 };
    let __r13: f64 = 0.0;
    let __r12: f64 = __r13;
    let __r14: f64 = __r11;
    let __r15: f64 = __r12;
    __out[0] = __r14;
    __out[1] = __r15;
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

#[inline]
pub(super) fn finish_dot(y: [f64; 8]) -> [f64; 1] {
    let mut __out = [0.0; 8];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r7: f64 = y[7];
    let __r25: f64 = __r0 + __r4;
    let __r26: f64 = 0.0;
    let __r27: f64 = __r26 + __r25;
    let __r28: f64 = __r1 + __r5;
    let __r29: f64 = __r27 + __r28;
    let __r30: f64 = __r2 + __r6;
    let __r31: f64 = __r29 + __r30;
    let __r32: f64 = __r3 + __r7;
    let __r33: f64 = __r31 + __r32;
    let __r8: f64 = __r33;
    let __r16: f64 = 0.0;
    let __r9: f64 = __r16;
    let __r10: f64 = __r16;
    let __r11: f64 = __r16;
    let __r12: f64 = __r16;
    let __r13: f64 = __r16;
    let __r14: f64 = __r16;
    let __r15: f64 = __r16;
    let __r17: f64 = __r8;
    let __r18: f64 = __r9;
    let __r19: f64 = __r10;
    let __r20: f64 = __r11;
    let __r21: f64 = __r12;
    let __r22: f64 = __r13;
    let __r23: f64 = __r14;
    let __r24: f64 = __r15;
    __out[0] = __r17;
    __out[1] = __r18;
    __out[2] = __r19;
    __out[3] = __r20;
    __out[4] = __r21;
    __out[5] = __r22;
    __out[6] = __r23;
    __out[7] = __r24;
    [__out[0]]
}

#[inline]
pub(super) fn extend_norm(y: [f64; 2]) -> [f64; 1] {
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
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r7: f64 = __r1.abs();
    let __r8: f64 = rumoca_real_max(__r7, __r0);
    let __r9: f64 = rumoca_real_min(__r7, __r0);
    let __r10: f64 = 0.0;
    let __r11: f64 = if __r8 > __r10 { 1.0 } else { 0.0 };
    let __r12: f64 = __r9 / __r8;
    let __r13: f64 = 0.0;
    let __r14: f64 = if __r11 != 0.0 { __r12 } else { __r13 };
    let __r15: f64 = __r14 * __r14;
    let __r16: f64 = 1.0;
    let __r17: f64 = __r16 + __r15;
    let __r18: f64 = __r17.sqrt();
    let __r19: f64 = __r8 * __r18;
    let __r2: f64 = __r19;
    let __r4: f64 = 0.0;
    let __r3: f64 = __r4;
    let __r5: f64 = __r2;
    let __r6: f64 = __r3;
    __out[0] = __r5;
    __out[1] = __r6;
    [__out[0]]
}

#[inline]
pub(super) fn gram_step(y: [f64; 6]) -> [f64; 3] {
    let mut __out = [0.0; 6];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r19: f64 = __r3 / __r5;
    let __r20: f64 = __r4 / __r5;
    let __r21: f64 = __r19 * __r19;
    let __r22: f64 = __r0 + __r21;
    let __r23: f64 = __r20 * __r20;
    let __r24: f64 = __r1 + __r23;
    let __r25: f64 = __r19 * __r20;
    let __r26: f64 = __r2 + __r25;
    let __r6: f64 = __r22;
    let __r7: f64 = __r24;
    let __r8: f64 = __r26;
    let __r12: f64 = 0.0;
    let __r9: f64 = __r12;
    let __r10: f64 = __r12;
    let __r11: f64 = __r12;
    let __r13: f64 = __r6;
    let __r14: f64 = __r7;
    let __r15: f64 = __r8;
    let __r16: f64 = __r9;
    let __r17: f64 = __r10;
    let __r18: f64 = __r11;
    __out[0] = __r13;
    __out[1] = __r14;
    __out[2] = __r15;
    __out[3] = __r16;
    __out[4] = __r17;
    __out[5] = __r18;
    [__out[0], __out[1], __out[2]]
}

#[inline]
pub(super) fn sweep_parameters(y: [f64; 2]) -> [f64; 2] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r4: f64 = __r0.sqrt();
    let __r5: f64 = __r1 * __r4;
    let __r6: f64 = 64.0;
    let __r2: f64 = __r6;
    let __r3: f64 = __r5;
    __out[0] = __r2;
    __out[1] = __r3;
    [__out[0], __out[1]]
}

#[inline]
pub(super) fn jacobi_rotation(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r1 - __r0;
    let __r14: f64 = __r2.abs();
    let __r15: f64 = __r13.abs();
    let __r16: f64 = if __r15 > __r14 { 1.0 } else { 0.0 };
    let __r17: f64 = if __r16 != 0.0 { __r15 } else { __r14 };
    let __r18: f64 = 0.0;
    let __r19: f64 = if __r17 > __r18 { 1.0 } else { 0.0 };
    let __r20: f64 = 1.0;
    let __r21: f64 = if __r19 != 0.0 { __r17 } else { __r20 };
    let __r22: f64 = __r13 / __r21;
    let __r23: f64 = __r2 / __r21;
    let __r24: f64 = 2.0;
    let __r25: f64 = __r24 * __r23;
    let __r26: f64 = __r22 * __r22;
    let __r27: f64 = __r25 * __r25;
    let __r28: f64 = __r26 + __r27;
    let __r29: f64 = __r28.sqrt();
    let __r30: f64 = __r22 + __r29;
    let __r31: f64 = 0.0;
    let __r32: f64 = if __r22 < __r31 { 1.0 } else { 0.0 };
    let __r33: f64 = __r22 - __r29;
    let __r34: f64 = if __r32 != 0.0 { __r33 } else { __r30 };
    let __r35: f64 = __r25 / __r34;
    let __r36: f64 = 0.0;
    let __r37: f64 = if __r13 == __r36 { 1.0 } else { 0.0 };
    let __r38: f64 = 1.0;
    let __r39: f64 = if __r37 != 0.0 { __r38 } else { __r35 };
    let __r40: f64 = __r0.sqrt();
    let __r41: f64 = __r3 * __r40;
    let __r42: f64 = __r1.sqrt();
    let __r43: f64 = __r41 * __r42;
    let __r44: f64 = if __r14 <= __r43 { 1.0 } else { 0.0 };
    let __r45: f64 = 0.0;
    let __r46: f64 = if __r44 != 0.0 { __r45 } else { __r39 };
    let __r47: f64 = __r46 * __r46;
    let __r48: f64 = 1.0;
    let __r49: f64 = __r48 + __r47;
    let __r50: f64 = __r49.sqrt();
    let __r51: f64 = 1.0;
    let __r52: f64 = __r51 / __r50;
    let __r53: f64 = __r52 * __r46;
    let __r54: f64 = __r53.abs();
    let __r55: f64 = 0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000022250738585072014;
    let __r56: f64 = if __r54 < __r55 { 1.0 } else { 0.0 };
    let __r57: f64 = __r56;
    let __r58: f64 = __r46;
    let __r59: f64 = __r52;
    let __result_60 = {
        let __captures: [f64; 3] = [__r57, __r58, __r59];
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
    let __r2: f64 = 1.0;
    __result[0] = __r2;
    let __r3: f64 = 0.0;
    __result[1] = __r3;
            }
        }
        if !__taken {
    let __r0: f64 = __captures[1];
    let __r1: f64 = __captures[2];
    let __r2: f64 = __r1 * __r0;
    __result[0] = __r1;
    __result[1] = __r2;
        }
        __result
    };
    let __r60: f64 = __result_60[0];
    let __r61: f64 = __result_60[1];
    let __r4: f64 = __r60;
    let __r5: f64 = __r61;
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
pub(super) fn rotate_pair(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r2 * __r0;
    let __r14: f64 = __r3 * __r1;
    let __r15: f64 = __r13 - __r14;
    let __r16: f64 = __r3 * __r0;
    let __r17: f64 = __r2 * __r1;
    let __r18: f64 = __r16 + __r17;
    let __r4: f64 = __r15;
    let __r5: f64 = __r18;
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
pub(super) fn householder(y: [f64; 2]) -> [f64; 2] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r4: f64 = __r1.sqrt();
    let __r5: f64 = -__r4;
    let __r6: f64 = 0.0;
    let __r7: f64 = if __r0 >= __r6 { 1.0 } else { 0.0 };
    let __r8: f64 = if __r7 != 0.0 { __r4 } else { __r5 };
    let __r9: f64 = __r0.abs();
    let __r10: f64 = __r9 * __r4;
    let __r11: f64 = __r1 + __r10;
    let __r12: f64 = 2.0;
    let __r13: f64 = __r12 * __r11;
    let __r14: f64 = __r13.sqrt();
    let __r2: f64 = __r8;
    let __r3: f64 = __r14;
    __out[0] = __r2;
    __out[1] = __r3;
    [__out[0], __out[1]]
}

#[inline]
pub(super) fn reflector(y: [f64; 2]) -> [f64; 2] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r4: f64 = 0.0;
    let __r5: f64 = if __r0 > __r4 { 1.0 } else { 0.0 };
    let __r6: f64 = -1.0;
    let __r7: f64 = 1.0;
    let __r8: f64 = if __r5 != 0.0 { __r6 } else { __r7 };
    let __r9: f64 = -2.0;
    let __r10: f64 = __r8 * __r9;
    let __r11: f64 = __r1 * __r10;
    let __r2: f64 = __r11;
    let __r3: f64 = __r8;
    __out[0] = __r2;
    __out[1] = __r3;
    [__out[0], __out[1]]
}

#[inline]
pub(super) fn reflect(y: [f64; 4]) -> [f64; 1] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r2 * __r1;
    let __r14: f64 = __r3 * __r0;
    let __r15: f64 = __r13 + __r14;
    let __r4: f64 = __r15;
    let __r8: f64 = 0.0;
    let __r5: f64 = __r8;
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
    [__out[0]]
}

#[inline]
pub(super) fn inverse_weight(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = if __r1 > __r2 { 1.0 } else { 0.0 };
    let __r4: f64 = 0.0;
    let __r5: f64 = y[0];
    let __r6: f64 = y[1];
    let __r7: f64 = __r5 / __r6;
    let __r8: f64 = if __r3 != 0.0 { __r7 } else { __r4 };
    let __r11: f64 = 0.0;
    let __r9: f64 = __r11;
    let __r10: f64 = __r11;
    let __r12: f64 = __r8;
    let __r13: f64 = __r9;
    let __r14: f64 = __r10;
    __out[0] = __r12;
    __out[1] = __r13;
    __out[2] = __r14;
    [__out[0]]
}

#[inline]
pub(super) fn eliminate(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r1 * __r2;
    let __r4: f64 = __r0 - __r3;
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
