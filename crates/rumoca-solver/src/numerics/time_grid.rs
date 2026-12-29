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
pub(crate) fn array_defaults(
) -> Option<(f64, i64, i64)> {
    let mut v0: f64;
    let mut v1: i64;
    let mut v2: i64;
    v0 = f64::from_bits(4562254508917369340);
    v1 = 4i64;
    v2 = 200i64;
    Some((v0, v1, v2))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_sample_tolerance(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    let mut v4: f64;
    v4 = rumoca_real_max((v0).abs(), (v1).abs());
    v3 = rumoca_real_min((v2 * (f64::from_bits(4607182418800017408) + v4)), ((f64::from_bits(4372995238176751616)).sqrt() * v4));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_matches(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    v3 = ((v0 == v1) || ((operation_2(v0)? && operation_2(v1)?) && (((v0 - v1)).abs() <= array_sample_tolerance(v0, v1, v2)?)));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v1 - v0);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_local_spacing(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = rumoca_real_max((if operation_2(v0)? { operation_4(v0, v1)? } else { f64::from_bits(0) }), (if operation_2(v2)? { operation_4(v1, v2)? } else { f64::from_bits(0) }));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_within_ulps(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<bool> {
    let mut v5: bool;
    let mut v6: f64;
    v6 = rumoca_real_max(v1, v3);
    v5 = ((v0 == v2) || (((operation_2(v0)? && operation_2(v2)?) && (v6 > f64::from_bits(0))) && (((v2 - v0)).abs() <= (v4 * v6))));
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_preceding_tick(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = rumoca_real_max(f64::from_bits(0), ((operation_4(v1, v0)? / v2)).floor());
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_next_tick(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    v5 = rumoca_real_max(rumoca_real_max((((((v0 + v4) - v1) / v2)).floor() + f64::from_bits(4607182418800017408)), (v3 + f64::from_bits(4607182418800017408))), f64::from_bits(0));
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_9(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    let mut v3: f64;
    let mut v4: f64;
    v3 = (v0 / v1);
    v4 = (v3).floor();
    v2 = (v4 + ((f64::from_bits(4611686018427387904) * (v3 - v4))).floor());
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_nearest_tick(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    let mut v4: f64;
    let mut v5: f64;
    v4 = operation_4(v1, v0)?;
    v5 = operation_9((v4).abs(), v2)?;
    v3 = (if (v4 < f64::from_bits(0)) { (-v5) } else { v5 });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_probe_resolution(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    let mut v4: f64;
    v4 = (v2 * (f64::from_bits(4607182418800017408) + (v0).abs()));
    v3 = (if (operation_2(v1)? && operation_2(v4)?) { rumoca_real_max((v1).abs(), v4) } else { f64::from_bits(0) });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_left_probe(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    let mut v4: f64;
    v4 = (v0 - (f64::from_bits(4611686018427387904) * v2));
    v3 = (if (operation_2(v4)? && (v4 < v0)) { rumoca_real_min(v1, v4) } else { v1 });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_event_step_cap(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (if operation_2(v0)? { rumoca_real_min(f64::from_bits(4562254508917369340), rumoca_real_max(f64::from_bits(4472406533629990549), (v0).abs())) } else { f64::from_bits(4562254508917369340) });
    Some(v1)
}
