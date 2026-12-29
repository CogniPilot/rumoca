// Generated from Rumoca.LinearAlgebra.Transformations by numerics_codegen.

#[inline]
pub(super) fn jacobi_rotation(y: [f64; 3]) -> [f64; 2] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r10: f64 = __r1 - __r0;
    let __r11: f64 = __r2.abs();
    let __r12: f64 = __r10.abs();
    let __r13: f64 = if __r12 > __r11 { 1.0 } else { 0.0 };
    let __r14: f64 = if __r13 != 0.0 { __r12 } else { __r11 };
    let __r15: f64 = 0.0;
    let __r16: f64 = if __r14 > __r15 { 1.0 } else { 0.0 };
    let __r17: f64 = 1.0;
    let __r18: f64 = if __r16 != 0.0 { __r14 } else { __r17 };
    let __r19: f64 = __r10 / __r18;
    let __r20: f64 = __r2 / __r18;
    let __r21: f64 = 2.0;
    let __r22: f64 = __r21 * __r20;
    let __r23: f64 = __r19 * __r19;
    let __r24: f64 = __r22 * __r22;
    let __r25: f64 = __r23 + __r24;
    let __r26: f64 = __r25.sqrt();
    let __r27: f64 = __r19 + __r26;
    let __r28: f64 = 0.0;
    let __r29: f64 = if __r19 < __r28 { 1.0 } else { 0.0 };
    let __r30: f64 = __r19 - __r26;
    let __r31: f64 = if __r29 != 0.0 { __r30 } else { __r27 };
    let __r32: f64 = __r22 / __r31;
    let __r33: f64 = 0.0;
    let __r34: f64 = if __r10 == __r33 { 1.0 } else { 0.0 };
    let __r35: f64 = 1.0;
    let __r36: f64 = if __r34 != 0.0 { __r35 } else { __r32 };
    let __r37: f64 = 0.0;
    let __r38: f64 = if __r2 == __r37 { 1.0 } else { 0.0 };
    let __r39: f64 = 0.0;
    let __r40: f64 = if __r38 != 0.0 { __r39 } else { __r36 };
    let __r41: f64 = __r40 * __r40;
    let __r42: f64 = 1.0;
    let __r43: f64 = __r42 + __r41;
    let __r44: f64 = __r43.sqrt();
    let __r45: f64 = 1.0;
    let __r46: f64 = __r45 / __r44;
    let __r47: f64 = __r46 * __r40;
    let __r3: f64 = __r46;
    let __r4: f64 = __r47;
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
