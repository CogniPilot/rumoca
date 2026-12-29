// Generated from Rumoca.DifferentialEquations.MethodSelection by numerics_codegen.

#[inline]
pub(super) fn initial_margin(y: [f64; 2]) -> [f64; 1] {
    let mut __out = [0.0; 2];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = 0.5;
    let __r3: f64 = __r0 * __r1;
    let __r4: f64 = __r2 - __r3;
    let __r6: f64 = 0.0;
    let __r5: f64 = __r6;
    let __r7: f64 = __r4;
    let __r8: f64 = __r5;
    __out[0] = __r7;
    __out[1] = __r8;
    [__out[0]]
}

#[inline]
pub(super) fn restart_step(y: [f64; 3]) -> [f64; 1] {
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
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = 0.5;
    let __r4: f64 = 2.0;
    let __r5: f64 = __r4 * __r0;
    let __r6: f64 = rumoca_real_max(__r0, __r2);
    let __r7: f64 = rumoca_real_min(__r5, __r6);
    let __r8: f64 = __r7 * __r1;
    let __r9: f64 = __r3 - __r8;
    let __r10: f64 = 0.0;
    let __r11: f64 = if __r9 > __r10 { 1.0 } else { 0.0 };
    let __r12: f64 = __r11;
    let __r13: f64 = __r7;
    let __result_14 = {
        let __captures: [f64; 2] = [__r12, __r13];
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
    __result[0] = __r0;
            }
        }
        if !__taken {
    let __r0: f64 = y[0];
    __result[0] = __r0;
        }
        __result
    };
    let __r14: f64 = __result_14[0];
    let __r17: f64 = 0.0;
    let __r15: f64 = __r17;
    let __r16: f64 = __r17;
    let __r18: f64 = __r14;
    let __r19: f64 = __r15;
    let __r20: f64 = __r16;
    __out[0] = __r18;
    __out[1] = __r19;
    __out[2] = __r20;
    [__out[0]]
}

#[inline]
pub(super) fn endpoint_distance(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r0 - __r1;
    let __r4: f64 = __r3 / __r2;
    let __r5: f64 = __r4 * __r4;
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
pub(super) fn rate_margin(y: [f64; 3]) -> [f64; 1] {
    let mut __out = [0.0; 3];
    let __r0: f64 = y[0];
    let __r1: f64 = y[1];
    let __r2: f64 = y[2];
    let __r3: f64 = __r0 * __r0;
    let __r4: f64 = __r3 * __r2;
    let __r5: f64 = __r1 - __r4;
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
