// Generated from Rumoca.Simulation by numerics_codegen.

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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_iteration_limit(
) -> Option<i64> {
    let mut v0: i64;
    v0 = 256i64;
    Some(v0)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_event_iteration(
    v0: bool,
    v1: bool,
    v2: bool,
    v3: bool,
    v4: bool,
    v5: bool,
) -> (bool, bool, bool) {
    let mut v6: bool;
    let mut v7: bool;
    let mut v8: bool;
    v6 = (v2 && (!v3));
    v7 = (v0 || v4);
    v8 = (v1 || v5);
    (v6, v7, v8)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
    v0: f64,
    v1: f64,
    v2: f64,
) -> f64 {
    let mut v3: f64;
    v3 = rumoca_real_max(((v2 * f64::from_bits(4372995238176751616)) * (v0.abs() + v1.abs())), f64::from_bits(4503599627370496));
    v3
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_3(
    v0: f64,
    v1: f64,
) -> f64 {
    let mut v2: f64;
    v2 = operation_2(v0, v1, f64::from_bits(4636737291354636288));
    v2
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    v0: f64,
    v1: f64,
) -> f64 {
    let mut v2: f64;
    v2 = (v1 - v0);
    v2
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_next_stop(
    v0: f64,
    v1: bool,
    v2: f64,
    v3: bool,
    v4: f64,
) -> (bool, f64) {
    let mut v5: bool;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: bool;
    let mut v9: bool;
    v7 = operation_3(v0, f64::from_bits(0));
    v8 = (v1 && (operation_4(v0, v2) > v7));
    v9 = (v3 && (operation_4(v0, v4) > v7));
    v5 = (v8 || v9);
    v6 = (if (v9 && ((!v8) || (v4 < v2))) { v4 } else { v2 });
    (v5, v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_event_horizon(
    v0: f64,
    v1: f64,
) -> f64 {
    let mut v2: f64;
    v2 = rumoca_real_min(v0, v1);
    v2
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_7(
    v0: f64,
    v1: f64,
) -> f64 {
    let mut v2: f64;
    v2 = (v0 + v1);
    v2
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_reachable_bound(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: bool,
    v4: f64,
) -> f64 {
    let mut v5: f64;
    v5 = array_event_horizon(v2, v1);
    if v3 {
        v5 = array_event_horizon(v5, operation_7(v0, v4));
    }
    v5
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_9(
    v0: f64,
    v1: f64,
    v2: f64,
) -> bool {
    let mut v3: bool;
    v3 = ((v1 - v0).abs() <= v2);
    v3
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_binding_coordinate(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: bool,
    v6: f64,
) -> (bool, f64) {
    let mut v7: bool;
    let mut v8: f64;
    let mut v9: f64;
    v7 = operation_9(v3, v0, v1);
    v8 = v3;
    if (operation_9(v4, v0, v1) && ((!v7) || (v4 < v8))) {
        v7 = true;
        v8 = v4;
    }
    if v5 {
        v9 = operation_7(v2, v6);
        if (operation_9(v9, v0, v1) && ((!v7) || (v9 < v8))) {
            v7 = true;
            v8 = v9;
        }
    }
    (v7, v8)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_live_bound(
    v0: f64,
    v1: f64,
    v2: bool,
) -> (f64, bool) {
    let mut v3: f64;
    let mut v4: bool;
    let mut v5: f64;
    let mut v6: f64;
    v5 = f64::from_bits(4696837146684686336);
    v6 = (if v2 { rumoca_real_min(v1, v5) } else { v5 });
    v3 = operation_7(v0, v6);
    v4 = ((!v2) || (operation_4(v0, v3) > operation_3(v0, v6)));
    (v3, v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_holds_yield(
    v0: f64,
    v1: f64,
    v2: f64,
) -> bool {
    let mut v3: bool;
    let mut v4: f64;
    v4 = operation_3(v1, operation_4(v0, v1));
    v3 = ((operation_4(v2, v0) < v4) && (operation_4(v2, v1) > v4));
    v3
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_root_at_yield(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> (bool, bool) {
    let mut v5: bool;
    let mut v6: bool;
    let mut v7: f64;
    let mut v8: f64;
    v7 = operation_3(v1, operation_4(v0, v1));
    v8 = operation_4(v2, v4);
    v5 = (((v8 >= f64::from_bits(0)) && (v8 <= v7)) || ((v3 < v2) && (v2 <= v4)));
    v6 = (v8 > v7);
    (v5, v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_trace_intervals(
    v0: f64,
    v1: f64,
    v2: f64,
) -> f64 {
    let mut v3: f64;
    v3 = (operation_4(v0, v1).abs() / v2).ceil();
    v3
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_prior_nonpositive(
    v0: f64,
) -> bool {
    let mut v1: bool;
    v1 = (v0 > f64::from_bits(4602678819172646912));
    v1
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_merged_event_time(
    v0: f64,
    v1: f64,
) -> f64 {
    let mut v2: f64;
    v2 = rumoca_real_max(v0, v1);
    v2
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_17(
    v0: f64,
    v1: f64,
) -> f64 {
    let mut v2: f64;
    v2 = (v1 * v0);
    v2
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_far_from_fold(
    v0: f64,
    v1: f64,
) -> bool {
    let mut v2: bool;
    v2 = (v0 > operation_17(v1, f64::from_bits(4591870180066957722)));
    v2
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_step_event_possible(
    v0: bool,
    v1: bool,
) -> bool {
    let mut v2: bool;
    v2 = (v0 || v1);
    v2
}
