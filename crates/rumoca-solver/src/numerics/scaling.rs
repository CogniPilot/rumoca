// Generated from Rumoca.LinearAlgebra by numerics_codegen.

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

#[inline]
fn element(index: i64, extent: usize) -> Option<usize> {
    let offset = usize::try_from(index).ok()?.checked_sub(1)?;
    (offset < extent).then_some(offset)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_0(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_infinity_norm(
    d0: usize,
    v0: &[f64],
) -> Option<(f64, bool)> {
    if v0.len() != d0 { return None; }
    let mut v1: f64;
    let mut v2: bool;
    v1 = f64::from_bits(0);
    v2 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v3 = offset + 1i64;
        if (!operation_0(v0[element(v3, d0)?])?) {
            v2 = false;
            break;
        }
        v1 = rumoca_real_max(v1, (v0[element(v3, d0)?]).abs());
    }
    Some((v1, v2))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_classify_entry(
    v0: f64,
) -> Option<(bool, bool)> {
    let mut v1: bool;
    let mut v2: bool;
    let mut v3: f64;
    v3 = f64::from_bits(4427486594234968593);
    v1 = ((v0).abs() <= v3);
    v2 = ((v0).abs() > v3);
    Some((v1, v2))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_diagnostic_rank(
    d0: usize,
    v0: &[f64],
    v1: f64,
    v2: f64,
) -> Option<(f64, i64)> {
    if v0.len() != d0 { return None; }
    let mut v3: f64;
    let mut v4: i64;
    let mut v5: f64;
    v5 = f64::from_bits(0);
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v6 = offset + 1i64;
        v5 = rumoca_real_max(v5, v0[element(v6, d0)?]);
    }
    v3 = rumoca_real_max(v2, ((f64::from_bits(4372995238176751616) * v5) * v1));
    v4 = 0i64;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        if (operation_0(v0[element(v7, d0)?])? && (v0[element(v7, d0)?] > v3)) {
            v4 = (v4).checked_add(1i64)?;
        }
    }
    Some((v3, v4))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_probe_point(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (v0 + f64::from_bits(4607182418800017408));
    if (v1 == v0) {
        v1 = (v0 - (v0 * f64::from_bits(4372995238176751616)));
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_5(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 / v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_5((-v0), v1)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_solve_probed_row(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<(f64, bool)> {
    let mut v4: f64;
    let mut v5: bool;
    let mut v6: f64;
    let mut v7: f64;
    v6 = (v2 - v0);
    v5 = (operation_0(v6)? && (v6 != f64::from_bits(0)));
    v7 = (if v5 { ((v3 - v1) / v6) } else { f64::from_bits(0) });
    v5 = (operation_0(v7)? && ((v7).abs() > f64::from_bits(4427486594234968593)));
    v4 = (if v5 { (v0 + operation_6(v1, v7)?) } else { v0 });
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_effective(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (if ((v0 > f64::from_bits(0)) && operation_0(v0)?) { v0 } else { f64::from_bits(4607182418800017408) });
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_9(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = array_effective(v0)?;
    if operation_0(v1)? {
        v2 = rumoca_real_max(v2, (v1).abs());
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_10(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = ((v0).abs() * v1);
    v2 = (if operation_0(v2)? { rumoca_real_max(v2, f64::from_bits(4503599627370496)) } else { f64::from_bits(9218868437227405311) });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_assignment_limits(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
) -> Option<(f64, f64)> {
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: f64;
    let mut v10: f64;
    let mut v11: f64;
    v8 = operation_9(v0, rumoca_real_max((v1).abs(), (v2).abs()))?;
    v9 = ((v1 - v2)).abs();
    v10 = ((v3 - v4)).abs();
    v7 = operation_10(v5, v8)?;
    v6 = v7;
    if (((v9 > f64::from_bits(0)) && operation_0(v9)?) && operation_0(v10)?) {
        v11 = ((v10 / v9) * v8);
        if ((v11 > f64::from_bits(0)) && operation_0(v11)?) {
            v6 = operation_10(v5, v11)?;
        }
    }
    Some((v6, v7))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_within_limit(
    v0: f64,
    v1: f64,
) -> Option<bool> {
    let mut v2: bool;
    v2 = ((v0).abs() <= v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_decreases(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    v3 = (operation_0(v1)? && (((v1).abs() + v2) < (v0).abs()));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_assignment(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: bool,
) -> Option<(bool, bool, bool)> {
    let mut v7: bool;
    let mut v8: bool;
    let mut v9: bool;
    let mut v10: f64;
    v10 = (v2 - v3);
    v8 = ((v10).abs() > v5);
    v9 = (operation_0(v1)? && array_within_limit(v1, v4)?);
    v7 = (array_decreases(v0, v1, v4)? || (((v6 && v9) && ((v1).abs() < (v0).abs())) && array_within_limit(v10, v5)?));
    Some((v7, v8, v9))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_tolerance(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_10(v0, array_effective(v1)?)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_target_correction(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<(f64, bool)> {
    let mut v4: f64;
    let mut v5: bool;
    v5 = (operation_0(v1)? && ((v1).abs() > f64::from_bits(4382569440205035030)));
    v4 = (if v5 { operation_6(v0, v1)? } else { f64::from_bits(0) });
    v5 = ((v5 && operation_0(v4)?) && ((v4).abs() > array_tolerance(v3, v2)?));
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_progress(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: bool,
) -> Option<(bool, bool)> {
    let mut v4: bool;
    let mut v5: bool;
    v5 = (operation_0(v1)? && (v1 <= (v2).abs()));
    v4 = (v5 || ((operation_0(v1)? && (!v3)) && (v1 < v0)));
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_coordinate(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = rumoca_real_max(v2, operation_9(v0, v1)?);
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_accepts(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    v3 = array_within_limit(v0, array_tolerance(v2, v1)?)?;
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_20(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    v3 = ((v0).abs() > (v2 * v1));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_assess(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: f64,
) -> Option<(bool, bool)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    let mut v4: bool;
    let mut v5: bool;
    let mut v6: f64;
    v4 = true;
    v5 = false;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        v6 = array_tolerance(v2, v1[element(v7, d0)?])?;
        if (!array_within_limit(v0[element(v7, d0)?], v6)?) {
            v4 = false;
            v5 = false;
            break;
        }
        v5 = (v5 || operation_20(v0[element(v7, d0)?], v6, v3)?);
    }
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_22(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_5((v0).abs(), array_effective(v1)?)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_residual_norm(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
) -> Option<(f64, bool)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    let mut v2: f64;
    let mut v3: bool;
    let mut v4: f64;
    v2 = f64::from_bits(0);
    v3 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v5 = offset + 1i64;
        v4 = operation_22(v0[element(v5, d0)?], v1[element(v5, d0)?])?;
        if (!operation_0(v4)?) {
            v3 = false;
            break;
        }
        v2 = rumoca_real_max(v2, v4);
    }
    Some((v2, v3))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_24(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 * v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_condition(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = operation_5(operation_24(v0, array_effective(v1)?)?, array_effective(v2)?)?;
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_scale_residual(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: &mut [f64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v2.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v3 = offset + 1i64;
        v2[element(v3, d0)?] = operation_6(v0[element(v3, d0)?], array_effective(v1[element(v3, d0)?])?)?;
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_27(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_24(v0, v1)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_unscale(
    d0: usize,
    v0: &mut [f64],
    v1: &[f64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v3 = offset + 1i64;
        v0[element(v3, d0)?] = operation_27(v0[element(v3, d0)?], array_effective(v1[element(v3, d0)?])?)?;
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_measure(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<(f64, f64, bool)> {
    let mut v4: f64;
    let mut v5: f64;
    let mut v6: bool;
    let mut v7: f64;
    let mut v8: f64;
    v7 = (v2).abs();
    v8 = operation_24(v7, array_effective(v3)?)?;
    v4 = (if operation_0(v7)? { rumoca_real_max(v0, v7) } else { v0 });
    v5 = (if operation_0(v8)? { rumoca_real_max(v1, v8) } else { v1 });
    v6 = (v5 > f64::from_bits(0));
    Some((v4, v5, v6))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_rounding_error(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    let mut v4: f64;
    v4 = (((v1 * v2)).abs() * f64::from_bits(4372995238176751616));
    v3 = (if operation_0(v4)? { (v0 + v4) } else { v0 });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_certification_cap(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = v0;
    if ((v2 == f64::from_bits(0)) && (v1 > f64::from_bits(0))) {
        v4 = v3;
    } else if ((v2 != f64::from_bits(0)) && operation_0(v2)?) {
        v4 = rumoca_real_max(v0, operation_5(v1, (v2).abs())?);
    }
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_origin_accepted(
    v0: f64,
    v1: f64,
    v2: bool,
    v3: f64,
    v4: f64,
    v5: f64,
) -> Option<bool> {
    let mut v6: bool;
    v6 = ((operation_0((v0 * v1))? && (v2 || (v0 == f64::from_bits(0)))) && array_accepts(v3, v4, v5)?);
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_33(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    v6 = rumoca_real_max((v1).abs(), (v3).abs());
    v7 = (v4 * rumoca_real_max(v6, f64::from_bits(4503599627370496)));
    v8 = (v2).abs();
    v5 = (if ((v4 > f64::from_bits(0)) && (v8 > v7)) { rumoca_real_min(v0, operation_5(v7, v8)?) } else { v0 });
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_34(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (if (operation_0(v0)? && (v0 > f64::from_bits(0))) { rumoca_real_min(v0, f64::from_bits(4607182418800017408)) } else { f64::from_bits(4607182418800017408) });
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_initial_fraction(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: f64,
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    let mut v4: f64;
    v4 = f64::from_bits(4607182418800017408);
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v5 = offset + 1i64;
        v4 = operation_33(v4, v0[element(v5, d0)?], v1[element(v5, d0)?], v2[element(v5, d0)?], v3)?;
    }
    v4 = operation_34(v4)?;
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_36(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 + (v1 * v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_trial(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<(f64, bool, bool)> {
    let mut v3: f64;
    let mut v4: bool;
    let mut v5: bool;
    v3 = operation_36(v0, v1, v2)?;
    v4 = operation_0(v3)?;
    v5 = (v3 != v0);
    Some((v3, v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_halve(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (f64::from_bits(4602678819172646912) * v0);
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_backtrack(
    d0: usize,
    v0: f64,
    v1: &[f64],
    v2: &[f64],
    v3: f64,
) -> Option<(f64, bool)> {
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    let mut v4: f64;
    let mut v5: bool;
    v4 = array_halve(v0)?;
    v5 = false;
    if ((v4 > f64::from_bits(0)) && (v4 < v0)) {
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v6 = offset + 1i64;
            if (((v4 * v1[element(v6, d0)?])).abs() > array_tolerance(v3, v2[element(v6, d0)?])?) {
                v5 = true;
                break;
            }
        }
    }
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_40(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 - (v1 * v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_sufficient_decrease(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<bool> {
    let mut v4: bool;
    v4 = (operation_0(v0)? && (v1 <= (operation_40(f64::from_bits(4607182418800017408), v3, v2)? * v0)));
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_accepts_correction(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<bool> {
    let mut v4: bool;
    v4 = array_within_limit(v0, operation_10(v3, operation_9(v1, v2)?)?)?;
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_agrees_with_origin(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<bool> {
    let mut v4: bool;
    v4 = array_accepts_correction((v0 - v2), v1, v2, v3)?;
    Some(v4)
}
