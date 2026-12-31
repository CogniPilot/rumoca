// Generated from Rumoca.DifferentialEquations.DenseOutput by numerics_codegen.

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
pub(super) fn fraction(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = 1.0;
    let __r4: f64 = 0.0;
    let __r5: f64 = __r2 - __r0;
    let __r6: f64 = __r5 / __r1;
    let __r7: f64 = rumoca_real_max(__r4, __r6);
    let __r8: f64 = rumoca_real_min(__r3, __r7);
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
pub(super) fn endpoint(y: [f64; 3]) -> [f64; 1] {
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
pub(super) fn mean_rate(y: [f64; 5]) -> [f64; 1] {
    let mut __out = [0.0; 5];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = f64::from_bits(4591232170119746901);
    let __r6: f64 = __r5 * __r0;
    let __r7: f64 = f64::from_bits(4601764341620278779);
    let __r8: f64 = __r7 * __r1;
    let __r9: f64 = __r6 + __r8;
    let __r10: f64 = f64::from_bits(4604039281560081749);
    let __r11: f64 = __r10 * __r2;
    let __r12: f64 = __r9 + __r11;
    let __r13: f64 = f64::from_bits(13822851069735570451);
    let __r14: f64 = __r13 * __r3;
    let __r15: f64 = __r12 + __r14;
    let __r16: f64 = f64::from_bits(4593886077043018801);
    let __r17: f64 = __r16 * __r4;
    let __r18: f64 = __r15 + __r17;
    let __r23: f64 = 0.0;
    let __r19: f64 = __r23;
    let __r20: f64 = __r23;
    let __r21: f64 = __r23;
    let __r22: f64 = __r23;
    let __r24: f64 = __r18;
    let __r25: f64 = __r19;
    let __r26: f64 = __r20;
    let __r27: f64 = __r21;
    let __r28: f64 = __r22;
    __out[0] = __r24;
    __out[1] = __r25;
    __out[2] = __r26;
    __out[3] = __r27;
    __out[4] = __r28;
    [__out[0]]
}

#[inline]
pub(super) fn shampine(y: [f64; 7]) -> [f64; 4] {
    let mut __out = [0.0; 7];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r22: f64 = __r1 - __r0;
    let __r23: f64 = __r0 - __r6;
    let __r24: f64 = __r23 - __r22;
    let __r25: f64 = f64::from_bits(4607754455060160582);
    let __r26: f64 = __r25 * __r1;
    let __r27: f64 = -__r26;
    let __r28: f64 = f64::from_bits(4613206939155409287);
    let __r29: f64 = __r28 * __r2;
    let __r30: f64 = __r27 + __r29;
    let __r31: f64 = f64::from_bits(4618087352703791628);
    let __r32: f64 = __r31 * __r3;
    let __r33: f64 = __r30 - __r32;
    let __r34: f64 = f64::from_bits(4615113105449913490);
    let __r35: f64 = __r34 * __r4;
    let __r36: f64 = __r33 + __r35;
    let __r37: f64 = f64::from_bits(4610637946383472101);
    let __r38: f64 = __r37 * __r5;
    let __r39: f64 = __r36 - __r38;
    let __r40: f64 = f64::from_bits(4612547261896706324);
    let __r41: f64 = __r40 * __r6;
    let __r42: f64 = __r39 + __r41;
    let __r7: f64 = __r0;
    let __r8: f64 = __r22;
    let __r9: f64 = __r24;
    let __r10: f64 = __r42;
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
pub(super) fn history_ratio(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r2: f64 = 0.0;
    let __r3: f64 = if __r0 > __r2 { 1.0 } else { 0.0 };
    let __r4: f64 = 0.0;
    let __r5: f64 = y[1];
    let __r6: f64 = 0.0;
    let __r7: f64 = if __r5 > __r6 { 1.0 } else { 0.0 };
    let __r8: f64 = if __r3 != 0.0 { __r7 } else { __r4 };
    let __r9: f64 = 0.0;
    let __r10: f64 = y[0];
    let __r11: f64 = 2.0;
    let __r12: f64 = __r11 * __r5;
    let __r13: f64 = if __r10 <= __r12 { 1.0 } else { 0.0 };
    let __r14: f64 = if __r8 != 0.0 { __r13 } else { __r9 };
    let __r15: f64 = 0.0;
    let __r16: f64 = 2.0;
    let __r17: f64 = __r16 * __r10;
    let __r18: f64 = if __r5 <= __r17 { 1.0 } else { 0.0 };
    let __r19: f64 = if __r14 != 0.0 { __r18 } else { __r15 };
    let __r20: f64 = 0.0;
    let __r21: f64 = __r10 / __r5;
    let __r22: f64 = if __r19 != 0.0 { __r21 } else { __r20 };
    let __r24: f64 = 0.0;
    let __r23: f64 = __r24;
    let __r25: f64 = __r22;
    let __r26: f64 = __r23;
    __out[0] = __r25;
    __out[1] = __r26;
    [__out[0]]
}

#[inline]
pub(super) fn hermite_tail(y: [f64; 6]) -> [f64; 2] {
    let mut __out = [0.0; 6];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r19: f64 = __r3 - __r1;
    let __r20: f64 = 1.0;
    let __r21: f64 = __r20 + __r0;
    let __r22: f64 = __r0 * __r21;
    let __r23: f64 = __r0 * __r5;
    let __r24: f64 = __r4 - __r23;
    let __r25: f64 = __r21 * __r24;
    let __r26: f64 = __r19 + __r25;
    let __r27: f64 = __r2 - __r4;
    let __r28: f64 = __r27 - __r19;
    let __r29: f64 = __r5 - __r4;
    let __r30: f64 = 2.0;
    let __r31: f64 = __r30 * __r29;
    let __r32: f64 = 3.0;
    let __r33: f64 = __r32 * __r0;
    let __r34: f64 = __r33 * __r5;
    let __r35: f64 = __r31 + __r34;
    let __r36: f64 = __r0 * __r35;
    let __r37: f64 = __r28 + __r36;
    let __r38: f64 = __r22 * __r21;
    let __r39: f64 = __r26 / __r38;
    let __r40: f64 = 2.0;
    let __r41: f64 = __r40 * __r22;
    let __r42: f64 = 2.0;
    let __r43: f64 = __r42 * __r0;
    let __r44: f64 = 1.0;
    let __r45: f64 = __r44 + __r43;
    let __r46: f64 = __r41 * __r45;
    let __r47: f64 = __r46 * __r39;
    let __r48: f64 = __r37 + __r47;
    let __r49: f64 = __r22 * __r22;
    let __r50: f64 = __r48 / __r49;
    let __r51: f64 = __r0 * __r50;
    let __r52: f64 = __r39 + __r51;
    let __r6: f64 = __r52;
    let __r7: f64 = __r50;
    let __r12: f64 = 0.0;
    let __r8: f64 = __r12;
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
    [__out[0], __out[1]]
}

#[inline]
pub(super) fn evaluate(y: [f64; 8]) -> [f64; 1] {
    let mut __out = [0.0; 8];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r7: f64 = y[7];
    let __r8: f64 = __r1 * __r2;
    let __r9: f64 = 1.0;
    let __r10: f64 = __r9 - __r2;
    let __r11: f64 = 1.0;
    let __r12: f64 = __r11 - __r2;
    let __r13: f64 = __r2 * __r7;
    let __r14: f64 = __r6 + __r13;
    let __r15: f64 = __r12 * __r14;
    let __r16: f64 = __r5 + __r15;
    let __r17: f64 = __r2 * __r16;
    let __r18: f64 = __r4 + __r17;
    let __r19: f64 = __r10 * __r18;
    let __r20: f64 = __r3 + __r19;
    let __r21: f64 = __r8 * __r20;
    let __r22: f64 = __r0 + __r21;
    let __r30: f64 = 0.0;
    let __r23: f64 = __r30;
    let __r24: f64 = __r30;
    let __r25: f64 = __r30;
    let __r26: f64 = __r30;
    let __r27: f64 = __r30;
    let __r28: f64 = __r30;
    let __r29: f64 = __r30;
    let __r31: f64 = __r22;
    let __r32: f64 = __r23;
    let __r33: f64 = __r24;
    let __r34: f64 = __r25;
    let __r35: f64 = __r26;
    let __r36: f64 = __r27;
    let __r37: f64 = __r28;
    let __r38: f64 = __r29;
    __out[0] = __r31;
    __out[1] = __r32;
    __out[2] = __r33;
    __out[3] = __r34;
    __out[4] = __r35;
    __out[5] = __r36;
    __out[6] = __r37;
    __out[7] = __r38;
    [__out[0]]
}
