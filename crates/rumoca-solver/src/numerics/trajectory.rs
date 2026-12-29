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
fn operation_1(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = ((v0 - v2) / (v1 - v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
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
pub(crate) fn array_history(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: f64,
) -> Option<(f64, bool)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    let mut v4: f64;
    let mut v5: bool;
    let mut v6: f64;
    let mut v7: f64;
    v7 = f64::from_bits(0);
    v5 = (i64::try_from(d0).ok()? >= 3i64);
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v8 = offset + 1i64;
        if (!operation_0(v1[element(v8, d0)?])?) {
            v5 = false;
            break;
        }
        v6 = f64::from_bits(4607182418800017408);
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v9 = offset + 1i64;
            if (v9 != v8) {
                v6 = (v6 * operation_1(v2, v0[element(v8, d0)?], v0[element(v9, d0)?])?);
            }
        }
        v7 = operation_2(v7, v6, (v1[element(v8, d0)?] - v3))?;
    }
    v4 = (v3 + v7);
    v5 = (v5 && operation_0(v4)?);
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 / v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_checkpoint_weight(
    v0: i64,
    v1: i64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    let mut v4: f64;
    v4 = operation_4((v0 as f64), (v1 as f64))?;
    v3 = f64::from_bits(4607182418800017408);
    for offset in -1i64..v1 {
        let v5 = offset + 1i64;
        if (v5 != v0) {
            v3 = (v3 * operation_1(v2, v4, operation_4((v5 as f64), (v1 as f64))?)?);
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (if (v1 > v0) { rumoca_real_min(f64::from_bits(4607182418800017408), rumoca_real_max(f64::from_bits(0), ((v2 - v0) / (v1 - v0)))) } else { f64::from_bits(4607182418800017408) });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_linear(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    let mut v6: f64;
    v6 = operation_6(v0, v1, v4)?;
    v5 = operation_2(v2, v6, (v3 - v2))?;
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_term(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: bool,
) -> Option<(f64, f64)> {
    let mut v4: f64;
    let mut v5: f64;
    let mut v6: f64;
    if v3 {
        v6 = (v1 - v2);
        v4 = ((v0 * v6) * v6);
        v5 = ((f64::from_bits(4611686018427387904) * v0) * v6);
    } else {
        v4 = (v0 * v1);
        v5 = v0;
    }
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_reverse_time(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = rumoca_real_min(v1, rumoca_real_max(v0, (v1 - v2)));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_dot(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    let mut v2: f64;
    v2 = (-f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v3 = offset + 1i64;
        v2 = operation_2(v2, v0[element(v3, d0)?], v1[element(v3, d0)?])?;
    }
    Some(v2)
}
