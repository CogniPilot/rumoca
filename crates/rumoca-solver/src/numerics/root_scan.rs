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
pub(crate) fn array_initial_tolerance(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = rumoca_real_max(v0, f64::from_bits(4427486594234968593));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_zero_side(
    v0: bool,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (if v0 { f64::from_bits(4372995238176751616) } else { (-f64::from_bits(4372995238176751616)) });
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_delay_distance(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v2 * rumoca_real_min(v0, v1));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_3(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_event_order(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    let mut v4: f64;
    v4 = rumoca_real_max(v2, (f64::from_bits(4427486594234968593) * (f64::from_bits(4607182418800017408) + rumoca_real_max((v0).abs(), (v1).abs()))));
    v3 = ((operation_3(v0)? && operation_3(v1)?) && ((v0 <= v1) || ((v0 - v1) <= v4)));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_changed(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    v3 = (((v0 - v1)).abs() > ((v2).abs() * rumoca_real_max(f64::from_bits(4607182418800017408), rumoca_real_max((v0).abs(), (v1).abs()))));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_transition(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: bool,
) -> Option<(bool, f64)> {
    let mut v4: bool;
    let mut v5: f64;
    v4 = (if ((v0).abs() > v2) { (((v1).abs() <= v2) || v3) } else { (((v1).abs() > v2) && v3) });
    v5 = (if ((v1).abs() > v2) { v1 } else { (-v0) });
    Some((v4, v5))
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
fn operation_8(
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
fn operation_9(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_8(v0, v1, f64::from_bits(4636737291354636288))?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_grid(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<(f64, bool, bool)> {
    let mut v3: f64;
    let mut v4: bool;
    let mut v5: bool;
    let mut v6: f64;
    let mut v7: f64;
    v6 = (v1 - v0);
    v4 = ((v6 > f64::from_bits(0)) && operation_3(v6)?);
    v3 = (if (v4 && (v2 > f64::from_bits(0))) { ((v6 / v2)).ceil() } else { f64::from_bits(0) });
    v5 = ((v3 >= f64::from_bits(4607182418800017408)) && (v3 <= f64::from_bits(4845873199050653696)));
    if v5 {
        v7 = (v6 / v3);
        v5 = ((((v7 > f64::from_bits(0)) && (v7 <= (v2 + operation_9(v0, v7)?))) && ((v0 + v7) > v0)) && ((v1 - v7) < v1));
    }
    Some((v3, v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_sample_point(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
) -> Option<(f64, bool)> {
    let mut v6: f64;
    let mut v7: bool;
    let mut v8: f64;
    v6 = (v0 + ((v1 - v0) * (v3 / v4)));
    v8 = (v6 - v5);
    v7 = (((v6 > v5) && (v6 < v1)) && (v8 <= (v2 + operation_9(v5, v8)?)));
    Some((v6, v7))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_agreement(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<(f64, bool)> {
    let mut v5: f64;
    let mut v6: bool;
    v5 = rumoca_real_max(v3, (v4 * rumoca_real_max(rumoca_real_max(v0, (v1).abs()), (v2).abs())));
    v6 = (((v1 - v2)).abs() <= v5);
    Some((v5, v6))
}
