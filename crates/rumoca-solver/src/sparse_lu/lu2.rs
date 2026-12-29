// Generated from Rumoca.LinearAlgebra.LU2 by numerics_codegen.

#[inline]
pub(super) fn factor(y: [f64; 4]) -> [f64; 5] {
    let mut __out = [0.0; 5];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r0;
    let __r3: f64 = __r1;
    let __r4: f64 = y[2];
    let __r5: f64 = y[3];
    let __r6: f64 = __r4;
    let __r7: f64 = __r5;
    let __r8: f64 = __r2;
    let __r9: f64 = __r3;
    let __r10: f64 = __r6;
    let __r11: f64 = __r7;
    let __r17: f64 = __r10.abs();
    let __r18: f64 = __r8.abs();
    let __r19: f64 = if __r17 > __r18 { 1.0 } else { 0.0 };
    let __r20: f64 = if __r19 != 0.0 { __r10 } else { __r8 };
    let __r21: f64 = if __r19 != 0.0 { __r11 } else { __r9 };
    let __r22: f64 = if __r19 != 0.0 { __r8 } else { __r10 };
    let __r23: f64 = if __r19 != 0.0 { __r9 } else { __r11 };
    let __r24: f64 = __r22 / __r20;
    let __r25: f64 = 0.0;
    let __r26: f64 = if __r20 == __r25 { 1.0 } else { 0.0 };
    let __r27: f64 = 0.0;
    let __r28: f64 = if __r26 != 0.0 { __r27 } else { __r24 };
    let __r29: f64 = __r28 * __r21;
    let __r30: f64 = __r23 - __r29;
    let __r31: f64 = 1.0;
    let __r32: f64 = 0.0;
    let __r33: f64 = if __r19 != 0.0 { __r31 } else { __r32 };
    let __r12: f64 = __r20;
    let __r13: f64 = __r21;
    let __r14: f64 = __r28;
    let __r15: f64 = __r30;
    let __r16: f64 = __r33;
    __out[0] = __r12;
    __out[1] = __r13;
    __out[2] = __r14;
    __out[3] = __r15;
    __out[4] = __r16;
    [__out[0], __out[1], __out[2], __out[3], __out[4]]
}

#[inline]
pub(super) fn nonsingular(y: [f64; 5]) -> [f64; 1] {
    let mut __out = [0.0; 5];
    let __r0: f64 = y[0];
    let __r3: f64 = y[3];
    let __r19: f64 = __r0.abs();
    let __r20: f64 = 0.0;
    let __r21: f64 = if __r19 > __r20 { 1.0 } else { 0.0 };
    let __r22: f64 = __r3.abs();
    let __r23: f64 = 0.0;
    let __r24: f64 = if __r22 > __r23 { 1.0 } else { 0.0 };
    let __r25: f64 = 0.0;
    let __r26: f64 = if __r21 != 0.0 { __r24 } else { __r25 };
    let __r5: f64 = __r26;
    let __r6: f64 = 0.0;
    let __r7: f64 = 1.0;
    let __r8: f64 = if __r5 != 0.0 { __r7 } else { __r6 };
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
pub(super) fn solve(y: [f64; 7]) -> [f64; 2] {
    let mut __out = [0.0; 7];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r22: f64 = 0.0;
    let __r23: f64 = if __r4 == __r22 { 1.0 } else { 0.0 };
    let __r24: f64 = if __r23 != 0.0 { __r5 } else { __r6 };
    let __r25: f64 = if __r23 != 0.0 { __r6 } else { __r5 };
    let __r26: f64 = __r2 * __r24;
    let __r27: f64 = __r25 - __r26;
    let __r28: f64 = __r27 / __r3;
    let __r29: f64 = __r1 * __r28;
    let __r30: f64 = __r24 - __r29;
    let __r31: f64 = __r30 / __r0;
    let __r7: f64 = __r31;
    let __r8: f64 = __r28;
    let __r14: f64 = 0.0;
    let __r9: f64 = __r14;
    let __r10: f64 = __r14;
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
    [__out[0], __out[1]]
}
