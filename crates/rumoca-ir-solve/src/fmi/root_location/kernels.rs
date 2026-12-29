// Generated from Rumoca.DifferentialEquations by numerics_codegen.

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
pub(crate) fn array_roundoff(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = rumoca_real_max(((v2 * f64::from_bits(4372995238176751616)) * ((v0).abs() + (v1).abs())), f64::from_bits(4503599627370496));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_resolution(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = (if (operation_1(v0)? && ((v0).abs() > f64::from_bits(0))) { rumoca_real_min(rumoca_real_max(((v0).abs() * v1), f64::from_bits(4503599627370496)), v2) } else { v3 });
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_tolerance(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = rumoca_real_min(v0, v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_coincides(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    v3 = (((v1 - v0)).abs() <= v2);
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_sliding_gap(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 * v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_bracket(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: i64,
) -> Option<(f64, i64)> {
    let mut v4: f64;
    let mut v5: i64;
    let mut v6: f64;
    v6 = (v1 - v0);
    v4 = v2;
    v5 = v3;
    for offset in 0i64..2100i64 {
        let v7 = offset + 1i64;
        if (v4 < v6) {
            v4 = (f64::from_bits(4611686018427387904) * v4);
            v5 = (v5).checked_add(1i64)?;
        } else {
            break;
        }
    }
    for offset in 0i64..v3 {
        let v8 = offset + 1i64;
        v4 = (f64::from_bits(4611686018427387904) * v4);
    }
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_located(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    v3 = ((v1 - v0) <= v2);
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_crossing(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    let mut v5: f64;
    let mut v6: f64;
    v5 = (v2 * (v0).abs());
    v6 = (v5 + (v3 * (v1).abs()));
    v4 = (if ((v6 > f64::from_bits(0)) && operation_1(v6)?) { (v5 / v6) } else { f64::from_bits(4602678819172646912) });
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_follows_chord(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
) -> Option<bool> {
    let mut v6: bool;
    let mut v7: f64;
    let mut v8: f64;
    v7 = ((v2 - v0) / (v1 - v0));
    v8 = (v4 - v3);
    v6 = ((((v5 - v3)).abs() >= (f64::from_bits(4598175219545276416) * ((v7 * v8)).abs())) && (((v5 - v4)).abs() >= (f64::from_bits(4598175219545276416) * (((f64::from_bits(4607182418800017408) - v7) * v8)).abs())));
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_earlier(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: bool,
) -> Option<(f64, f64)> {
    let mut v4: f64;
    let mut v5: f64;
    v4 = rumoca_real_min(v0, v2);
    v5 = (if v3 { rumoca_real_min(v1, v2) } else { v1 });
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_preferred(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (if (v1 <= f64::from_bits(4607182418800017408)) { v1 } else { v0 });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_trial(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<(f64, bool)> {
    let mut v5: f64;
    let mut v6: bool;
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: f64;
    let mut v10: f64;
    v7 = (v1 - v0);
    v8 = (v0 + (f64::from_bits(4602678819172646912) * v7));
    v9 = rumoca_real_min(rumoca_real_max((v0 + (v7 * v4)), (v0 + (f64::from_bits(4602678819172646912) * v2))), (v1 - (f64::from_bits(4602678819172646912) * v2)));
    v10 = rumoca_real_max(((f64::from_bits(4602678819172646912) * v3) - (f64::from_bits(4602678819172646912) * v7)), f64::from_bits(0));
    v5 = (if ((v9 - v8) > v10) { (v8 + v10) } else { (if ((v8 - v9) > v10) { (v8 - v10) } else { v9 }) });
    if (!((v0 < v5) && (v5 < v1))) {
        v5 = v8;
    }
    v6 = ((v0 < v5) && (v5 < v1));
    Some((v5, v6))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_narrow(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: bool,
    v4: bool,
) -> Option<(f64, f64, f64)> {
    let mut v5: f64;
    let mut v6: f64;
    let mut v7: f64;
    v5 = (if (!v3) { f64::from_bits(4607182418800017408) } else { (if v4 { (f64::from_bits(4602678819172646912) * v0) } else { v0 }) });
    v6 = (if v3 { f64::from_bits(4607182418800017408) } else { (if v4 { (f64::from_bits(4602678819172646912) * v1) } else { v1 }) });
    v7 = (f64::from_bits(4602678819172646912) * v2);
    Some((v5, v6, v7))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_window(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = rumoca_real_min((v0 + v1), v2);
    Some(v3)
}
