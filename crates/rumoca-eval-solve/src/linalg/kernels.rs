// Generated from Rumoca.LinearAlgebra.Transformations by numerics_codegen.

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
pub(super) fn rank_threshold(y: [f64; 4]) -> [f64; 1] {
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
