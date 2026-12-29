// Generated from Rumoca.DifferentialEquations by numerics_codegen.

#[inline]
pub(super) fn start_defect(y: [f64; 6]) -> [f64; 1] {
    #[allow(dead_code, unused_parens)]
    #[inline]
    fn rumoca_real_max(a: f64, b: f64) -> f64 {
        (if (a.is_nan() && b.is_nan()) { (a + b) } else { (if (b.is_nan() || (a > b)) { a } else { b }) })
    }
    let mut __out = [0.0; 6];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = y[3];
    let __r4: f64 = y[4];
    let __r5: f64 = y[5];
    let __r6: f64 = 0.09114583333333333;
    let __r7: f64 = 0.0;
    let __r8: f64 = __r1 - __r2;
    let __r9: f64 = __r8.abs();
    let __r10: f64 = __r3 - __r2;
    let __r11: f64 = __r10.abs();
    let __r12: f64 = __r4 - __r3;
    let __r13: f64 = __r12.abs();
    let __r14: f64 = __r11 + __r13;
    let __r15: f64 = __r5 - __r4;
    let __r16: f64 = __r15.abs();
    let __r17: f64 = __r14 + __r16;
    let __r18: f64 = __r9 - __r17;
    let __r19: f64 = rumoca_real_max(__r7, __r18);
    let __r20: f64 = __r6 * __r19;
    let __r23: f64 = 0.0;
    let __r24: f64 = __r20 + __r23;
    let __r27: f64 = 0.0;
    let __r28: f64 = __r24 + __r27;
    let __r34: f64 = 0.0;
    let __r35: f64 = __r28 + __r34;
    let __r36: f64 = __r0 * __r35;
    let __r42: f64 = 0.0;
    let __r37: f64 = __r42;
    let __r38: f64 = __r42;
    let __r39: f64 = __r42;
    let __r40: f64 = __r42;
    let __r41: f64 = __r42;
    let __r43: f64 = __r36;
    let __r44: f64 = __r37;
    let __r45: f64 = __r38;
    let __r46: f64 = __r39;
    let __r47: f64 = __r40;
    let __r48: f64 = __r41;
    __out[0] = __r43;
    __out[1] = __r44;
    __out[2] = __r45;
    __out[3] = __r46;
    __out[4] = __r47;
    __out[5] = __r48;
    [__out[0]]
}

#[inline]
pub(super) fn embedded_factor(y: [f64; 1]) -> [f64; 1] {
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
    let mut __out = [0.0; 1];
    let __r1: f64 = y[0];
    let __r3: f64 = 0.0;
    let __r4: f64 = if __r1 == __r3 { 1.0 } else { 0.0 };
    let __r5: f64 = 5.0;
    let __r6: f64 = 0.2;
    let __r7: f64 = 0.9;
    let __r8: f64 = y[0];
    let __r12: f64 = -0.2;
    let __r13: f64 = __r8.powf(__r12);
    let __r14: f64 = __r7 * __r13;
    let __r15: f64 = rumoca_real_max(__r6, __r14);
    let __r16: f64 = rumoca_real_min(__r5, __r15);
    let __r17: f64 = 5.0;
    let __r18: f64 = if __r4 != 0.0 { __r17 } else { __r16 };
    __out[0] = __r18;
    [__out[0]]
}

#[inline]
pub(super) fn start_factor(y: [f64; 1]) -> [f64; 1] {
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
    let mut __out = [0.0; 1];
    let __r1: f64 = y[0];
    let __r3: f64 = 0.0;
    let __r4: f64 = if __r1 == __r3 { 1.0 } else { 0.0 };
    let __r5: f64 = 5.0;
    let __r6: f64 = 0.2;
    let __r7: f64 = 0.9;
    let __r8: f64 = y[0];
    let __r12: f64 = -1.0;
    let __r13: f64 = __r8.powf(__r12);
    let __r14: f64 = __r7 * __r13;
    let __r15: f64 = rumoca_real_max(__r6, __r14);
    let __r16: f64 = rumoca_real_min(__r5, __r15);
    let __r17: f64 = 5.0;
    let __r18: f64 = if __r4 != 0.0 { __r17 } else { __r16 };
    __out[0] = __r18;
    [__out[0]]
}
