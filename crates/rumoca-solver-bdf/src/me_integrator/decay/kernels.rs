// Generated from Rumoca.DifferentialEquations.ExponentialStart by numerics_codegen.

#[inline]
pub(super) fn decay_margin(y: [f64; 5]) -> [f64; 1] {
    let mut __out = [0.0; 5];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = __r0 / __r2;
    let __r6: f64 = __r0 - __r1;
    let __r7: f64 = __r6 / __r2;
    let __r8: f64 = __r4 * __r7;
    let __r9: f64 = __r3 * __r5;
    let __r10: f64 = __r8 - __r9;
    let __r11: f64 = __r5 * __r10;
    let __r16: f64 = 0.0;
    let __r12: f64 = __r16;
    let __r13: f64 = __r16;
    let __r14: f64 = __r16;
    let __r15: f64 = __r16;
    let __r17: f64 = __r11;
    let __r18: f64 = __r12;
    let __r19: f64 = __r13;
    let __r20: f64 = __r14;
    let __r21: f64 = __r15;
    __out[0] = __r17;
    __out[1] = __r18;
    __out[2] = __r19;
    __out[3] = __r20;
    __out[4] = __r21;
    [__out[0]]
}

#[inline]
pub(super) fn row_norm(y: [f64; 4]) -> [f64; 1] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = __r1.abs();
    let __r5: f64 = __r2 / __r3;
    let __r6: f64 = __r4 * __r5;
    let __r7: f64 = __r0 + __r6;
    let __r11: f64 = 0.0;
    let __r8: f64 = __r11;
    let __r9: f64 = __r11;
    let __r10: f64 = __r11;
    let __r12: f64 = __r7;
    let __r13: f64 = __r8;
    let __r14: f64 = __r9;
    let __r15: f64 = __r10;
    __out[0] = __r12;
    __out[1] = __r13;
    __out[2] = __r14;
    __out[3] = __r15;
    [__out[0]]
}

#[inline]
pub(super) fn spacing(y: [f64; 2]) -> [f64; 1] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_min(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a < b)) { a } else { b }) })
    }
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r2: f64 = 0.0;
    let __r3: f64 = if __r0 > __r2 { 1.0 } else { 0.0 };
    let __r4: f64 = 0.0;
    let __r5: f64 = y[1];
    let __r6: f64 = 6.0;
    let __r7: f64 = y[0];
    let __r8: f64 = __r6 / __r7;
    let __r9: f64 = rumoca_real_min(__r5, __r8);
    let __r10: f64 = if __r3 != 0.0 { __r9 } else { __r4 };
    let __r12: f64 = 0.0;
    let __r11: f64 = __r12;
    let __r13: f64 = __r10;
    let __r14: f64 = __r11;
    __out[0] = __r13;
    __out[1] = __r14;
    [__out[0]]
}

#[inline]
pub(super) fn tangent(y: [f64; 4]) -> [f64; 1] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = __r2 - __r3;
    let __r5: f64 = __r1 * __r4;
    let __r6: f64 = __r0 + __r5;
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
pub(super) fn probe_error(y: [f64; 6]) -> [f64; 1] {
    let mut __out = [0.0; 6];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = __r1 - __r2;
    let __r7: f64 = __r0 * __r6;
    let __r8: f64 = __r3.abs();
    let __r9: f64 = __r5 * __r8;
    let __r10: f64 = __r4 + __r9;
    let __r11: f64 = __r7 / __r10;
    let __r12: f64 = __r11.abs();
    let __r18: f64 = 0.0;
    let __r13: f64 = __r18;
    let __r14: f64 = __r18;
    let __r15: f64 = __r18;
    let __r16: f64 = __r18;
    let __r17: f64 = __r18;
    let __r19: f64 = __r12;
    let __r20: f64 = __r13;
    let __r21: f64 = __r14;
    let __r22: f64 = __r15;
    let __r23: f64 = __r16;
    let __r24: f64 = __r17;
    __out[0] = __r19;
    __out[1] = __r20;
    __out[2] = __r21;
    __out[3] = __r22;
    __out[4] = __r23;
    __out[5] = __r24;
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
pub(super) fn coefficient(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r1 / __r2;
    let __r4: f64 = __r0 * __r3;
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
pub(super) fn horner(y: [f64; 5]) -> [f64; 2] {
    let mut __out = [0.0; 5];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r16: f64 = __r3 * __r0;
    let __r17: f64 = __r2 + __r16;
    let __r18: f64 = __r4 * __r2;
    let __r19: f64 = __r3 * __r1;
    let __r20: f64 = __r18 + __r19;
    let __r5: f64 = __r17;
    let __r6: f64 = __r20;
    let __r10: f64 = 0.0;
    let __r7: f64 = __r10;
    let __r8: f64 = __r10;
    let __r9: f64 = __r10;
    let __r11: f64 = __r5;
    let __r12: f64 = __r6;
    let __r13: f64 = __r7;
    let __r14: f64 = __r8;
    let __r15: f64 = __r9;
    __out[0] = __r11;
    __out[1] = __r12;
    __out[2] = __r13;
    __out[3] = __r14;
    __out[4] = __r15;
    [__out[0], __out[1]]
}

#[inline]
pub(super) fn tail_weight(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r0 * __r1;
    let __r4: f64 = 1.0;
    let __r5: f64 = __r2 + __r4;
    let __r6: f64 = if __r3 < __r5 { 1.0 } else { 0.0 };
    let __r7: f64 = -1.0;
    let __r8: f64 = y[0];
    let __r9: f64 = y[1];
    let __r10: f64 = __r8 * __r9;
    let __r11: f64 = y[2];
    let __r12: f64 = 1.0;
    let __r13: f64 = __r11 + __r12;
    let __r14: f64 = __r8 * __r9;
    let __r15: f64 = __r13 - __r14;
    let __r16: f64 = __r10 / __r15;
    let __r17: f64 = if __r6 != 0.0 { __r16 } else { __r7 };
    let __r20: f64 = 0.0;
    let __r18: f64 = __r20;
    let __r19: f64 = __r20;
    let __r21: f64 = __r17;
    let __r22: f64 = __r18;
    let __r23: f64 = __r19;
    __out[0] = __r21;
    __out[1] = __r22;
    __out[2] = __r23;
    [__out[0]]
}

#[inline]
pub(super) fn tail_bound(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r0 / __r1;
    let __r4: f64 = __r3.abs();
    let __r5: f64 = __r4 * __r2;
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
pub(super) fn endpoint(y: [f64; 7]) -> [f64; 4] {
    let mut __out = [0.0; 7];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r22: f64 = __r0 * __r3;
    let __r23: f64 = __r1 - __r22;
    let __r24: f64 = __r4.abs();
    let __r25: f64 = __r6 * __r24;
    let __r26: f64 = __r5 + __r25;
    let __r27: f64 = __r23 / __r26;
    let __r28: f64 = __r27.abs();
    let __r29: f64 = __r2 / __r5;
    let __r30: f64 = __r29.abs();
    let __r31: f64 = __r3 / __r5;
    let __r32: f64 = __r31.abs();
    let __r33: f64 = __r4.abs();
    let __r34: f64 = __r6 * __r33;
    let __r35: f64 = __r5 + __r34;
    let __r36: f64 = __r22 / __r35;
    let __r37: f64 = __r36.abs();
    let __r7: f64 = __r28;
    let __r8: f64 = __r30;
    let __r9: f64 = __r32;
    let __r10: f64 = __r37;
    let __r14: f64 = 0.0;
    let __r11: f64 = __r14;
    let __r12: f64 = __r14;
    let __r13: f64 = __r14;
    let __r15: f64 = __r7;
    let __r16: f64 = __r8;
    let __r17: f64 = __r9;
    let __r18: f64 = __r10;
    let __r19: f64 = __r11;
    let __r20: f64 = __r12;
    let __r21: f64 = __r13;
    __out[0] = __r15;
    __out[1] = __r16;
    __out[2] = __r17;
    __out[3] = __r18;
    __out[4] = __r19;
    __out[5] = __r20;
    __out[6] = __r21;
    [__out[0], __out[1], __out[2], __out[3]]
}

#[inline]
pub(super) fn handoff(y: [f64; 6]) -> [f64; 1] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_min(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a < b)) { a } else { b }) })
    }
    let mut __out = [0.0; 6];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r6: f64 = 2.0;
    let __r7: f64 = __r1 / __r6;
    let __r8: f64 = if __r2 > __r7 { 1.0 } else { 0.0 };
    let __r9: f64 = y[1];
    let __r10: f64 = 0.0;
    let __r11: f64 = if __r9 <= __r10 { 1.0 } else { 0.0 };
    let __r12: f64 = 1.0;
    let __r13: f64 = if __r8 != 0.0 { __r12 } else { __r11 };
    let __r14: f64 = if __r3 > __r4 { 1.0 } else { 0.0 };
    let __r15: f64 = 0.0;
    let __r16: f64 = if __r3 > __r15 { 1.0 } else { 0.0 };
    let __r17: f64 = y[5];
    let __r18: f64 = y[0];
    let __r19: f64 = y[3];
    let __r20: f64 = __r18 / __r19;
    let __r21: f64 = rumoca_real_min(__r17, __r20);
    let __r22: f64 = if __r16 != 0.0 { __r21 } else { __r17 };
    let __r23: f64 = 0.0;
    let __r24: f64 = if __r14 != 0.0 { __r23 } else { __r22 };
    let __r25: f64 = -1.0;
    let __r26: f64 = if __r13 != 0.0 { __r25 } else { __r24 };
    let __r32: f64 = 0.0;
    let __r27: f64 = __r32;
    let __r28: f64 = __r32;
    let __r29: f64 = __r32;
    let __r30: f64 = __r32;
    let __r31: f64 = __r32;
    let __r33: f64 = __r26;
    let __r34: f64 = __r27;
    let __r35: f64 = __r28;
    let __r36: f64 = __r29;
    let __r37: f64 = __r30;
    let __r38: f64 = __r31;
    __out[0] = __r33;
    __out[1] = __r34;
    __out[2] = __r35;
    __out[3] = __r36;
    __out[4] = __r37;
    __out[5] = __r38;
    [__out[0]]
}
