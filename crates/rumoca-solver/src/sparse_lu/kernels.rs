// Generated from Rumoca.LinearAlgebra.Sparse.LU by numerics_codegen.

#[inline]
pub(super) fn shifted_entry(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = 0.0;
    let __r2: f64 = if __r0 > __r1 { 1.0 } else { 0.0 };
    let __r3: f64 = y[1];
    let __r4: f64 = y[2];
    let __r5: f64 = 0.0;
    let __r6: f64 = 1.0;
    let __r7: f64 = if __r2 != 0.0 { __r6 } else { __r5 };
    let __r8: f64 = __r3 * __r4;
    let __r9: f64 = __r7 - __r8;
    let __r12: f64 = 0.0;
    let __r10: f64 = __r12;
    let __r11: f64 = __r12;
    let __r13: f64 = __r9;
    let __r14: f64 = __r10;
    let __r15: f64 = __r11;
    __out[0] = __r13;
    __out[1] = __r14;
    __out[2] = __r15;
    [__out[0]]
}

#[inline]
pub(super) fn update_panel(y: [f64; 9]) -> [f64; 4] {
    let mut __out = [0.0; 9];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r7: f64 = y[7];
    let __r8: f64 = y[8];
    let __r28: f64 = __r4 * __r8;
    let __r29: f64 = __r0 - __r28;
    let __r30: f64 = __r5 * __r8;
    let __r31: f64 = __r1 - __r30;
    let __r32: f64 = __r6 * __r8;
    let __r33: f64 = __r2 - __r32;
    let __r34: f64 = __r7 * __r8;
    let __r35: f64 = __r3 - __r34;
    let __r9: f64 = __r29;
    let __r10: f64 = __r31;
    let __r11: f64 = __r33;
    let __r12: f64 = __r35;
    let __r18: f64 = 0.0;
    let __r13: f64 = __r18;
    let __r14: f64 = __r18;
    let __r15: f64 = __r18;
    let __r16: f64 = __r18;
    let __r17: f64 = __r18;
    let __r19: f64 = __r9;
    let __r20: f64 = __r10;
    let __r21: f64 = __r11;
    let __r22: f64 = __r12;
    let __r23: f64 = __r13;
    let __r24: f64 = __r14;
    let __r25: f64 = __r15;
    let __r26: f64 = __r16;
    let __r27: f64 = __r17;
    __out[0] = __r19;
    __out[1] = __r20;
    __out[2] = __r21;
    __out[3] = __r22;
    __out[4] = __r23;
    __out[5] = __r24;
    __out[6] = __r25;
    __out[7] = __r26;
    __out[8] = __r27;
    [__out[0], __out[1], __out[2], __out[3]]
}
