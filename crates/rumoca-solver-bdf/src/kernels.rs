// Generated from Rumoca.DifferentialEquations by numerics_codegen.

#[inline]
pub(super) fn order_threshold(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r1: f64 = y[1];
    let __r2: f64 = 1.0;
    let __r3: f64 = if __r1 < __r2 { 1.0 } else { 0.0 };
    let __r4: f64 = 1.15;
    let __r5: f64 = y[0];
    let __r6: f64 = __r4 * __r5;
    let __r7: f64 = if __r3 != 0.0 { __r5 } else { __r6 };
    let __r9: f64 = 0.0;
    let __r8: f64 = __r9;
    let __r10: f64 = __r7;
    let __r11: f64 = __r8;
    __out[0] = __r10;
    __out[1] = __r11;
    [__out[0]]
}

#[inline]
pub(super) fn grid_step(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = 1.25;
    let __r3: f64 = if __r1 >= __r2 { 1.0 } else { 0.0 };
    let __r4: f64 = 1.0;
    let __r5: f64 = y[1];
    let __r6: f64 = if __r3 != 0.0 { __r5 } else { __r4 };
    let __r7: f64 = __r0 * __r6;
    let __r9: f64 = 0.0;
    let __r8: f64 = __r9;
    let __r10: f64 = __r7;
    let __r11: f64 = __r8;
    __out[0] = __r10;
    __out[1] = __r11;
    [__out[0]]
}

#[inline]
pub(super) fn supported_growth(y: [f64; 5]) -> [f64; 1] {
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
    let mut __out = [0.0; 5];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = 1.0;
    let __r6: f64 = __r0 - __r1;
    let __r7: f64 = __r4 * __r2;
    let __r8: f64 = __r6 / __r7;
    let __r9: f64 = rumoca_real_max(__r5, __r8);
    let __r10: f64 = rumoca_real_min(__r3, __r9);
    let __r15: f64 = 0.0;
    let __r11: f64 = __r15;
    let __r12: f64 = __r15;
    let __r13: f64 = __r15;
    let __r14: f64 = __r15;
    let __r16: f64 = __r10;
    let __r17: f64 = __r11;
    let __r18: f64 = __r12;
    let __r19: f64 = __r13;
    let __r20: f64 = __r14;
    __out[0] = __r16;
    __out[1] = __r17;
    __out[2] = __r18;
    __out[3] = __r19;
    __out[4] = __r20;
    [__out[0]]
}

#[inline]
pub(super) fn step_factor(y: [f64; 4]) -> [f64; 1] {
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
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r4: f64 = 0.0;
    let __r5: f64 = if __r0 <= __r4 { 1.0 } else { 0.0 };
    let __r6: f64 = y[2];
    let __r7: f64 = y[3];
    let __r8: f64 = 0.2;
    let __r9: f64 = 0.9;
    let __r10: f64 = y[0];
    let __r11: f64 = 1.0;
    let __r12: f64 = y[1];
    let __r13: f64 = 1.0;
    let __r14: f64 = __r12 + __r13;
    let __r15: f64 = __r11 / __r14;
    let __r16: f64 = -__r15;
    let __r17: f64 = __r10.powf(__r16);
    let __r18: f64 = __r9 * __r17;
    let __r19: f64 = rumoca_real_max(__r8, __r18);
    let __r20: f64 = __r7 * __r19;
    let __r21: f64 = rumoca_real_min(__r6, __r20);
    let __r22: f64 = if __r5 != 0.0 { __r6 } else { __r21 };
    let __r26: f64 = 0.0;
    let __r23: f64 = __r26;
    let __r24: f64 = __r26;
    let __r25: f64 = __r26;
    let __r27: f64 = __r22;
    let __r28: f64 = __r23;
    let __r29: f64 = __r24;
    let __r30: f64 = __r25;
    __out[0] = __r27;
    __out[1] = __r28;
    __out[2] = __r29;
    __out[3] = __r30;
    [__out[0]]
}

#[inline]
pub(super) fn growth_error(y: [f64; 2]) -> [f64; 1] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_max(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a > b)) { a } else { b }) })
    }
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r0 * __r0;
    let __r3: f64 = __r1 * __r1;
    let __r4: f64 = __r2 + __r3;
    let __r5: f64 = 2.0;
    let __r6: f64 = __r4 / __r5;
    let __r7: f64 = __r6.sqrt();
    let __r8: f64 = rumoca_real_max(__r1, __r7);
    let __r10: f64 = 0.0;
    let __r9: f64 = __r10;
    let __r11: f64 = __r8;
    let __r12: f64 = __r9;
    __out[0] = __r11;
    __out[1] = __r12;
    [__out[0]]
}

#[inline]
pub(super) fn error_margin_factor(y: [f64; 4]) -> [f64; 1] {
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
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r3: f64 = y[3];
    let __r4: f64 = __r3 * __r3;
    let __r5: f64 = __r0 / __r4;
    let __r6: f64 = 0.0;
    let __r7: f64 = if __r5 <= __r6 { 1.0 } else { 0.0 };
    let __r8: f64 = y[2];
    let __r10: f64 = 0.2;
    let __r11: f64 = 0.9;
    let __r12: f64 = y[0];
    let __r13: f64 = y[3];
    let __r14: f64 = __r13 * __r13;
    let __r15: f64 = __r12 / __r14;
    let __r16: f64 = 1.0;
    let __r17: f64 = y[1];
    let __r18: f64 = 1.0;
    let __r19: f64 = __r17 + __r18;
    let __r20: f64 = __r16 / __r19;
    let __r21: f64 = -__r20;
    let __r22: f64 = __r15.powf(__r21);
    let __r23: f64 = __r11 * __r22;
    let __r24: f64 = rumoca_real_max(__r10, __r23);
    let __r25: f64 = rumoca_real_min(__r8, __r24);
    let __r26: f64 = if __r7 != 0.0 { __r8 } else { __r25 };
    let __r30: f64 = 0.0;
    let __r27: f64 = __r30;
    let __r28: f64 = __r30;
    let __r29: f64 = __r30;
    let __r31: f64 = __r26;
    let __r32: f64 = __r27;
    let __r33: f64 = __r28;
    let __r34: f64 = __r29;
    __out[0] = __r31;
    __out[1] = __r32;
    __out[2] = __r33;
    __out[3] = __r34;
    [__out[0]]
}

#[inline]
pub(super) fn rejection_factor(y: [f64; 3]) -> [f64; 1] {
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
    let __r23: f64 = __r16.powf(__r22);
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
pub(super) fn basis(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = 1.0;
    let __r14: f64 = __r1 - __r13;
    let __r15: f64 = __r0 + __r14;
    let __r16: f64 = __r15 * __r2;
    let __r17: f64 = __r16 / __r1;
    let __r18: f64 = __r15 * __r3;
    let __r19: f64 = __r2 + __r18;
    let __r20: f64 = __r19 / __r1;
    let __r4: f64 = __r17;
    let __r5: f64 = __r20;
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
pub(super) fn predict(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r0 + __r2;
    let __r14: f64 = __r3 * __r2;
    let __r15: f64 = __r1 + __r14;
    let __r4: f64 = __r13;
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
pub(super) fn residual(y: [f64; 5]) -> [f64; 1] {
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
pub(super) fn correct(y: [f64; 4]) -> [f64; 2] {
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
pub(super) fn scaled_square(y: [f64; 4]) -> [f64; 1] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = __r1.abs();
    let __r5: f64 = __r3 * __r4;
    let __r6: f64 = __r2 + __r5;
    let __r7: f64 = __r0 / __r6;
    let __r8: f64 = __r7 * __r7;
    let __r12: f64 = 0.0;
    let __r9: f64 = __r12;
    let __r10: f64 = __r12;
    let __r11: f64 = __r12;
    let __r13: f64 = __r8;
    let __r14: f64 = __r9;
    let __r15: f64 = __r10;
    let __r16: f64 = __r11;
    __out[0] = __r13;
    __out[1] = __r14;
    __out[2] = __r15;
    __out[3] = __r16;
    [__out[0]]
}

#[inline]
pub(super) fn secant_weight(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = 1.0;
    let __r4: f64 = __r0.abs();
    let __r5: f64 = __r2 * __r4;
    let __r6: f64 = __r1 + __r5;
    let __r7: f64 = __r3 / __r6;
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
pub(super) fn inner_product_term(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r0 * __r1;
    let __r4: f64 = __r0 * __r2;
    let __r5: f64 = __r3 * __r4;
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
pub(super) fn secant_pair(y: [f64; 4]) -> [f64; 2] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r0 - __r2;
    let __r14: f64 = __r3 - __r1;
    let __r4: f64 = __r13;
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
pub(super) fn orthogonalize(y: [f64; 5]) -> [f64; 2] {
    let mut __out = [0.0; 5];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r16: f64 = __r2 * __r4;
    let __r17: f64 = __r3 * __r4;
    let __r18: f64 = __r0 - __r16;
    let __r19: f64 = __r1 - __r17;
    let __r5: f64 = __r18;
    let __r6: f64 = __r19;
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
pub(super) fn independent_scale(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r10: f64 = 64.0;
    let __r11: f64 = __r10 * __r2;
    let __r12: f64 = __r11 * __r1;
    let __r13: f64 = if __r0 > __r12 { 1.0 } else { 0.0 };
    let __r14: f64 = __r13;
    let __r15: f64 = __r0;
    let __result_16 = {
        let __captures: [f64; 2] = [__r14, __r15];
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
    let __r1: f64 = __r0.sqrt();
    let __r2: f64 = 1.0;
    let __r3: f64 = __r2 / __r1;
    __result[0] = __r3;
            }
        }
        if !__taken {
    let __r0: f64 = __captures[1];
    let __r1: f64 = 0.0;
    __result[0] = __r1;
        }
        __result
    };
    let __r16: f64 = __result_16[0];
    let __r3: f64 = __r16;
    let __r6: f64 = 0.0;
    let __r4: f64 = __r6;
    let __r5: f64 = __r6;
    let __r7: f64 = __r3;
    let __r8: f64 = __r4;
    let __r9: f64 = __r5;
    __out[0] = __r7;
    __out[1] = __r8;
    __out[2] = __r9;
    [__out[0]]
}

#[inline]
pub(super) fn normalize_pair(y: [f64; 3]) -> [f64; 2] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r10: f64 = __r0 * __r2;
    let __r11: f64 = __r1 * __r2;
    let __r3: f64 = __r10;
    let __r4: f64 = __r11;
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
pub(super) fn accelerated_step(y: [f64; 4]) -> [f64; 1] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r2 - __r1;
    let __r14: f64 = __r3 * __r13;
    let __r15: f64 = __r0 + __r14;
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
pub(super) fn midpoint_defect(y: [f64; 8]) -> [f64; 2] {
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
    let mut __out = [0.0; 8];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r7: f64 = y[7];
    let __r25: f64 = __r0 * __r2;
    let __r26: f64 = __r1 - __r25;
    let __r27: f64 = __r3 - __r4;
    let __r28: f64 = __r27.abs();
    let __r29: f64 = __r25.abs();
    let __r30: f64 = __r6.sqrt();
    let __r31: f64 = __r29 / __r30;
    let __r32: f64 = rumoca_real_max(__r28, __r31);
    let __r33: f64 = __r3.abs();
    let __r34: f64 = __r7 * __r33;
    let __r35: f64 = rumoca_real_max(__r32, __r34);
    let __r36: f64 = rumoca_real_min(__r33, __r35);
    let __r37: f64 = __r4.abs();
    let __r38: f64 = __r6 * __r37;
    let __r39: f64 = __r5 - __r38;
    let __r40: f64 = __r39.abs();
    let __r41: f64 = __r7.sqrt();
    let __r42: f64 = __r41 * __r5;
    let __r43: f64 = __r28 / __r41;
    let __r44: f64 = rumoca_real_max(__r43, __r31);
    let __r45: f64 = __r6 * __r44;
    let __r46: f64 = __r40 + __r45;
    let __r47: f64 = rumoca_real_max(__r42, __r46);
    let __r48: f64 = __r6 * __r36;
    let __r49: f64 = __r5 + __r48;
    let __r50: f64 = rumoca_real_min(__r49, __r47);
    let __r51: f64 = __r26 / __r50;
    let __r52: f64 = __r3.abs();
    let __r53: f64 = __r6 * __r52;
    let __r54: f64 = __r5 + __r53;
    let __r55: f64 = __r26 / __r54;
    let __r56: f64 = __r55.abs();
    let __r57: f64 = __r51 * __r51;
    let __r8: f64 = __r56;
    let __r9: f64 = __r57;
    let __r16: f64 = 0.0;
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
    [__out[0], __out[1]]
}

#[inline]
pub(super) fn correction_uncertainty(y: [f64; 7]) -> [f64; 3] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_min(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a < b)) { a } else { b }) })
    }
    let mut __out = [0.0; 7];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r22: f64 = __r1.abs();
    let __r23: f64 = __r3 * __r22;
    let __r24: f64 = __r2 + __r23;
    let __r25: f64 = __r4 * __r24;
    let __r26: f64 = __r5 * __r0;
    let __r27: f64 = __r1 - __r6;
    let __r28: f64 = __r26.abs();
    let __r29: f64 = rumoca_real_min(__r28, __r25);
    let __r30: f64 = __r26 / __r27;
    let __r31: f64 = 0.0;
    let __r32: f64 = if __r27 == __r31 { 1.0 } else { 0.0 };
    let __r33: f64 = 0.0;
    let __r34: f64 = if __r32 != 0.0 { __r33 } else { __r30 };
    let __r7: f64 = __r29;
    let __r8: f64 = __r27;
    let __r9: f64 = __r34;
    let __r14: f64 = 0.0;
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
    [__out[0], __out[1], __out[2]]
}

#[inline]
pub(super) fn coupled_rate(y: [f64; 7]) -> [f64; 1] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_min(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a < b)) { a } else { b }) })
    }
    let mut __out = [0.0; 7];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r7: f64 = __r1.abs();
    let __r8: f64 = __r4 * __r3;
    let __r9: f64 = __r6 * __r5;
    let __r10: f64 = __r8 - __r9;
    let __r11: f64 = __r10.abs();
    let __r12: f64 = rumoca_real_min(__r2, __r11);
    let __r13: f64 = __r7 * __r12;
    let __r14: f64 = __r0 + __r13;
    let __r21: f64 = 0.0;
    let __r15: f64 = __r21;
    let __r16: f64 = __r21;
    let __r17: f64 = __r21;
    let __r18: f64 = __r21;
    let __r19: f64 = __r21;
    let __r20: f64 = __r21;
    let __r22: f64 = __r14;
    let __r23: f64 = __r15;
    let __r24: f64 = __r16;
    let __r25: f64 = __r17;
    let __r26: f64 = __r18;
    let __r27: f64 = __r19;
    let __r28: f64 = __r20;
    __out[0] = __r22;
    __out[1] = __r23;
    __out[2] = __r24;
    __out[3] = __r25;
    __out[4] = __r26;
    __out[5] = __r27;
    __out[6] = __r28;
    [__out[0]]
}

#[inline]
pub(super) fn coupled_square(y: [f64; 8]) -> [f64; 1] {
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
    let mut __out = [0.0; 8];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r7: f64 = y[7];
    let __r8: f64 = __r1 * __r0;
    let __r9: f64 = __r3 - __r2;
    let __r10: f64 = __r9.abs();
    let __r11: f64 = rumoca_real_min(__r8, __r10);
    let __r12: f64 = __r3.abs();
    let __r13: f64 = __r6 * __r12;
    let __r14: f64 = __r5 + __r13;
    let __r15: f64 = __r1 * __r4;
    let __r16: f64 = __r15.abs();
    let __r17: f64 = rumoca_real_max(__r10, __r16);
    let __r18: f64 = __r7 * __r17;
    let __r19: f64 = rumoca_real_max(__r14, __r18);
    let __r20: f64 = __r11 / __r19;
    let __r21: f64 = __r20 * __r20;
    let __r29: f64 = 0.0;
    let __r22: f64 = __r29;
    let __r23: f64 = __r29;
    let __r24: f64 = __r29;
    let __r25: f64 = __r29;
    let __r26: f64 = __r29;
    let __r27: f64 = __r29;
    let __r28: f64 = __r29;
    let __r30: f64 = __r21;
    let __r31: f64 = __r22;
    let __r32: f64 = __r23;
    let __r33: f64 = __r24;
    let __r34: f64 = __r25;
    let __r35: f64 = __r26;
    let __r36: f64 = __r27;
    let __r37: f64 = __r28;
    __out[0] = __r30;
    __out[1] = __r31;
    __out[2] = __r32;
    __out[3] = __r33;
    __out[4] = __r34;
    __out[5] = __r35;
    __out[6] = __r36;
    __out[7] = __r37;
    [__out[0]]
}

#[inline]
pub(super) fn newton_tolerance(y: [f64; 2]) -> [f64; 1] {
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
pub(super) fn probe_limit(y: [f64; 4]) -> [f64; 1] {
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
    let mut __out = [0.0; 4];
    let __r2: f64 = y[2];
    let __r4: f64 = __r2.abs();
    let __r5: f64 = 0.0;
    let __r6: f64 = if __r4 > __r5 { 1.0 } else { 0.0 };
    let __r7: f64 = y[0];
    let __r8: f64 = 0.01;
    let __r9: f64 = y[1];
    let __r10: f64 = __r9.abs();
    let __r11: f64 = y[3];
    let __r12: f64 = rumoca_real_max(__r10, __r11);
    let __r13: f64 = __r8 * __r12;
    let __r14: f64 = y[2];
    let __r15: f64 = __r14.abs();
    let __r16: f64 = __r13 / __r15;
    let __r17: f64 = rumoca_real_min(__r7, __r16);
    let __r18: f64 = if __r6 != 0.0 { __r17 } else { __r7 };
    let __r22: f64 = 0.0;
    let __r19: f64 = __r22;
    let __r20: f64 = __r22;
    let __r21: f64 = __r22;
    let __r23: f64 = __r18;
    let __r24: f64 = __r19;
    let __r25: f64 = __r20;
    let __r26: f64 = __r21;
    __out[0] = __r23;
    __out[1] = __r24;
    __out[2] = __r25;
    __out[3] = __r26;
    [__out[0]]
}

#[inline]
pub(super) fn start_grid(y: [f64; 4]) -> [f64; 3] {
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
    let __r6: f64 = __r4.powf(__r5);
    let __r7: f64 = 0.3333333333333333;
    let __r8: f64 = __r2.powf(__r7);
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
pub(super) fn tangent_probe(y: [f64; 5]) -> [f64; 1] {
    let mut __out = [0.0; 5];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r5: f64 = __r2.sqrt();
    let __r6: f64 = __r1 * __r5;
    let __r7: f64 = 1.0;
    let __r8: f64 = if __r6 < __r7 { 1.0 } else { 0.0 };
    let __r9: f64 = if __r8 == 0.0 { 1.0 } else { 0.0 };
    let __r10: f64 = 0.0;
    let __r11: f64 = y[0];
    let __r12: f64 = y[4];
    let __r13: f64 = __r11 * __r12;
    let __r14: f64 = y[3];
    let __r15: f64 = __r13 * __r14;
    let __r16: f64 = 1.0;
    let __r17: f64 = if __r15 > __r16 { 1.0 } else { 0.0 };
    let __r18: f64 = if __r9 != 0.0 { __r17 } else { __r10 };
    let __r19: f64 = 0.0;
    let __r20: f64 = __r11 * __r12;
    let __r21: f64 = if __r18 != 0.0 { __r20 } else { __r19 };
    let __r26: f64 = 0.0;
    let __r22: f64 = __r26;
    let __r23: f64 = __r26;
    let __r24: f64 = __r26;
    let __r25: f64 = __r26;
    let __r27: f64 = __r21;
    let __r28: f64 = __r22;
    let __r29: f64 = __r23;
    let __r30: f64 = __r24;
    let __r31: f64 = __r25;
    __out[0] = __r27;
    __out[1] = __r28;
    __out[2] = __r29;
    __out[3] = __r30;
    __out[4] = __r31;
    [__out[0]]
}

#[inline]
pub(super) fn curvature_grid(y: [f64; 4]) -> [f64; 1] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_min(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a < b)) { a } else { b }) })
    }
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r13: f64 = __r2 * __r3;
    let __r14: f64 = 1.0;
    let __r15: f64 = if __r13 > __r14 { 1.0 } else { 0.0 };
    let __r16: f64 = 0.0;
    let __r17: f64 = if __r1 > __r16 { 1.0 } else { 0.0 };
    let __r18: f64 = 0.0;
    let __r19: f64 = if __r15 != 0.0 { __r17 } else { __r18 };
    let __r20: f64 = __r19;
    let __r21: f64 = __r0;
    let __r22: f64 = __r1;
    let __r23: f64 = __r2;
    let __result_24 = {
        let __captures: [f64; 4] = [__r20, __r21, __r22, __r23];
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
    let __r3: f64 = 2.0;
    let __r4: f64 = __r3 / __r1;
    let __r5: f64 = __r4.sqrt();
    let __r6: f64 = __r0 * __r5;
    let __r7: f64 = rumoca_real_min(__r2, __r6);
    __result[0] = __r7;
            }
        }
        if !__taken {
    let __r0: f64 = __captures[1];
    let __r1: f64 = __captures[2];
    let __r2: f64 = __captures[3];
    __result[0] = __r2;
        }
        __result
    };
    let __r24: f64 = __result_24[0];
    let __r4: f64 = __r24;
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
pub(super) fn forecast_defect(y: [f64; 8]) -> [f64; 2] {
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
    let mut __out = [0.0; 8];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = y[6];
    let __r7: f64 = y[7];
    let __r25: f64 = __r0 / __r1;
    let __r26: f64 = __r0 * __r0;
    let __r27: f64 = 8.0;
    let __r28: f64 = __r26 / __r27;
    let __r29: f64 = __r25 * __r28;
    let __r30: f64 = __r29 * __r2;
    let __r31: f64 = __r0 * __r4;
    let __r32: f64 = __r31.abs();
    let __r33: f64 = __r6.sqrt();
    let __r34: f64 = __r32 / __r33;
    let __r35: f64 = 0.0;
    let __r36: f64 = rumoca_real_max(__r35, __r34);
    let __r37: f64 = __r3.abs();
    let __r38: f64 = __r7 * __r37;
    let __r39: f64 = rumoca_real_max(__r36, __r38);
    let __r40: f64 = rumoca_real_min(__r37, __r39);
    let __r41: f64 = __r3.abs();
    let __r42: f64 = __r6 * __r41;
    let __r43: f64 = __r5 - __r42;
    let __r44: f64 = __r43.abs();
    let __r45: f64 = __r7.sqrt();
    let __r46: f64 = __r45 * __r5;
    let __r47: f64 = 0.0;
    let __r48: f64 = __r47 / __r45;
    let __r49: f64 = rumoca_real_max(__r48, __r34);
    let __r50: f64 = __r6 * __r49;
    let __r51: f64 = __r44 + __r50;
    let __r52: f64 = rumoca_real_max(__r46, __r51);
    let __r53: f64 = __r6 * __r40;
    let __r54: f64 = __r5 + __r53;
    let __r55: f64 = rumoca_real_min(__r54, __r52);
    let __r56: f64 = __r30 / __r55;
    let __r57: f64 = __r3.abs();
    let __r58: f64 = __r6 * __r57;
    let __r59: f64 = __r5 + __r58;
    let __r60: f64 = __r30 / __r59;
    let __r61: f64 = __r60.abs();
    let __r62: f64 = __r56 * __r56;
    let __r8: f64 = __r61;
    let __r9: f64 = __r62;
    let __r16: f64 = 0.0;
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
    [__out[0], __out[1]]
}

#[inline]
pub(super) fn forecast_grid(y: [f64; 4]) -> [f64; 1] {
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
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r5: f64 = 1.0;
    let __r6: f64 = 1.0;
    let __r7: f64 = rumoca_real_max(__r6, __r1);
    let __r8: f64 = __r5 / __r7;
    let __r9: f64 = 0.3333333333333333;
    let __r10: f64 = __r8.powf(__r9);
    let __r11: f64 = 1.0;
    let __r12: f64 = 1.0;
    let __r13: f64 = rumoca_real_max(__r12, __r2);
    let __r14: f64 = __r11 / __r13;
    let __r15: f64 = __r14.sqrt();
    let __r16: f64 = rumoca_real_min(__r10, __r15);
    let __r17: f64 = __r0 * __r16;
    let __r18: f64 = 2.0;
    let __r19: f64 = __r18 * __r3;
    let __r20: f64 = if __r17 >= __r19 { 1.0 } else { 0.0 };
    let __r21: f64 = 0.0;
    let __r22: f64 = y[0];
    let __r23: f64 = __r22 * __r16;
    let __r24: f64 = if __r20 != 0.0 { __r23 } else { __r21 };
    let __r28: f64 = 0.0;
    let __r25: f64 = __r28;
    let __r26: f64 = __r28;
    let __r27: f64 = __r28;
    let __r29: f64 = __r24;
    let __r30: f64 = __r25;
    let __r31: f64 = __r26;
    let __r32: f64 = __r27;
    __out[0] = __r29;
    __out[1] = __r30;
    __out[2] = __r31;
    __out[3] = __r32;
    [__out[0]]
}

#[inline]
pub(super) fn starter_differences(y: [f64; 4]) -> [f64; 2] {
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
pub(super) fn anchored_curvature(y: [f64; 2]) -> [f64; 1] {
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

#[inline]
pub(super) fn growth_limit(y: [f64; 4]) -> [f64; 1] {
    let mut __out = [0.0; 4];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = __r1 * __r2;
    let __r5: f64 = 0.5;
    let __r6: f64 = __r5 * __r0;
    let __r7: f64 = __r6 - __r3;
    let __r8: f64 = __r6 * __r7;
    let __r9: f64 = if __r4 < __r8 { 1.0 } else { 0.0 };
    let __r10: f64 = 0.0;
    let __r11: f64 = 0.5;
    let __r12: f64 = y[0];
    let __r13: f64 = __r11 / __r12;
    let __r14: f64 = if __r9 != 0.0 { __r13 } else { __r10 };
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
pub(super) fn chord_tail_limit(y: [f64; 1]) -> [f64; 1] {
    let mut __out = [0.0; 1];
    let __r1: f64 = y[0];
    let __r2: f64 = 0.5;
    let __r3: f64 = __r2 * __r1;
    __out[0] = __r3;
    [__out[0]]
}

#[inline]
pub(super) fn contraction(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = 1.0;
    let __r3: f64 = 0.0001;
    let __r4: f64 = __r3 * __r1;
    let __r5: f64 = __r2 - __r4;
    let __r6: f64 = __r5 * __r0;
    let __r8: f64 = 0.0;
    let __r7: f64 = __r8;
    let __r9: f64 = __r6;
    let __r10: f64 = __r7;
    __out[0] = __r9;
    __out[1] = __r10;
    [__out[0]]
}

#[inline]
pub(super) fn root_mean_square(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = __r0 / __r1;
    let __r3: f64 = __r2.sqrt();
    let __r5: f64 = 0.0;
    let __r4: f64 = __r5;
    let __r6: f64 = __r3;
    let __r7: f64 = __r4;
    __out[0] = __r6;
    __out[1] = __r7;
    [__out[0]]
}

#[inline]
pub(super) const fn order_1() -> [f64; 3] {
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
pub(super) const fn order_2() -> [f64; 3] {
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
pub(super) const fn order_3() -> [f64; 3] {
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
pub(super) const fn order_4() -> [f64; 3] {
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
pub(super) const fn order_5() -> [f64; 3] {
    let mut __out = [0.0; 3];
    let __r0: f64 = 2.283333333333333;
    let __r1: f64 = 2.283333333333333;
    let __r2: f64 = 0.16666666666666666;
    __out[0] = __r0;
    __out[1] = __r1;
    __out[2] = __r2;
    [__out[0], __out[1], __out[2]]
}
