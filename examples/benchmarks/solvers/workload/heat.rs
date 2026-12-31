// Generated from HeatBench by numerics_codegen.

#[inline]
pub(super) fn row(y: [f64; 4]) -> [f64; 1] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = f64::from_bits(4591870180066957722);
    let __r5: f64 = 1.0;
    let __r6: f64 = __r0 + __r5;
    let __r8: f64 = __r6 * __r6;
    let __r9: f64 = __r4 * __r8;
    let __r10: f64 = 2.0;
    let __r11: f64 = __r10 * __r2;
    let __r12: f64 = __r1 - __r11;
    let __r13: f64 = __r12 + __r3;
    let __r14: f64 = __r9 * __r13;
    let __r18: f64 = 0.0;
    let __r15: f64 = __r18;
    let __r16: f64 = __r18;
    let __r17: f64 = __r18;
    let __r19: f64 = __r14;
    let __r20: f64 = __r15;
    let __r21: f64 = __r16;
    let __r22: f64 = __r17;
    __out[0] = __r19;
    __out[1] = __r20;
    __out[2] = __r21;
    __out[3] = __r22;
    [__out[0]]
}

#[inline]
pub(super) fn solution(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r4: f64 = f64::from_bits(4614256656552045848);
    let __r5: f64 = 1.0;
    let __r6: f64 = __r0 + __r5;
    let __r7: f64 = __r4 / __r6;
    let __r8: f64 = __r1 * __r7;
    let __r9: f64 = __r8.sin();
    let __r10: f64 = f64::from_bits(4600877379321698714);
    let __r11: f64 = 1.0;
    let __r12: f64 = __r0 + __r11;
    let __r14: f64 = __r12 * __r12;
    let __r15: f64 = __r10 * __r14;
    let __r16: f64 = __r15 * __r2;
    let __r17: f64 = -__r16;
    let __r18: f64 = 2.0;
    let __r19: f64 = __r7 / __r18;
    let __r20: f64 = __r19.sin();
    let __r22: f64 = __r20 * __r20;
    let __r23: f64 = __r17 * __r22;
    let __r24: f64 = __r23.exp();
    let __r25: f64 = __r9 * __r24;
    let __r26: f64 = f64::from_bits(4591870180066957722);
    let __r27: f64 = __r1 * __r0;
    let __r28: f64 = __r27 * __r7;
    let __r29: f64 = __r28.sin();
    let __r30: f64 = __r26 * __r29;
    let __r31: f64 = __r0 * __r7;
    let __r32: f64 = 2.0;
    let __r33: f64 = __r31 / __r32;
    let __r34: f64 = __r33.sin();
    let __r36: f64 = __r34 * __r34;
    let __r37: f64 = __r17 * __r36;
    let __r38: f64 = __r37.exp();
    let __r39: f64 = __r30 * __r38;
    let __r40: f64 = __r25 + __r39;
    let __r43: f64 = 0.0;
    let __r41: f64 = __r43;
    let __r42: f64 = __r43;
    let __r44: f64 = __r40;
    let __r45: f64 = __r41;
    let __r46: f64 = __r42;
    __out[0] = __r44;
    __out[1] = __r45;
    __out[2] = __r46;
    [__out[0]]
}
