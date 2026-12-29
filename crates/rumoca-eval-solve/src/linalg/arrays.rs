// Generated from Rumoca.LinearAlgebra by numerics_codegen.

#[inline]
fn element(index: i64, extent: usize) -> Option<usize> {
    let offset = usize::try_from(index).ok()?.checked_sub(1)?;
    (offset < extent).then_some(offset)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_0(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_1(
    v0: f64,
    v1: f64,
    v2: bool,
) -> Option<bool> {
    let mut v3: bool;
    v3 = (((v0).abs() > (v1).abs()) || ((v2 && (v0 != (0i64 as f64))) && ((v0).abs() == (v1).abs())));
    Some(v3)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_2(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (if ((v1).abs() < f64::from_bits(4503599627370496)) { (v0 / v1) } else { (v0 * (f64::from_bits(4607182418800017408) / v1)) });
    Some(v2)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_3(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 - (v1 * v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_factor(
    d0: usize,
    v0: &mut [f64],
    v2: &mut [i64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d0)? { return None; }
    if v2.len() != d0 { return None; }
    let mut v3: bool;
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    v4 = i64::try_from(d0).ok()?;
    if usize::try_from(v4).ok()? != d0 { return None; }
    v2.fill(0i64);
    v3 = true;
    for v9 in 1i64..=v4 {
        for v10 in 1i64..=v4 {
            if (!operation_0(v0[element(v10, d0)? + element(v9, d0)? * d0])?) {
                v3 = false;
            }
        }
    }
    for v11 in 1i64..=v4 {
        if v3 {
            v5 = v11;
            for v12 in (v11).checked_add(1i64)?..=v4 {
                if operation_1(v0[element(v12, d0)? + element(v11, d0)? * d0], v0[element(v5, d0)? + element(v11, d0)? * d0], false)? {
                    v5 = v12;
                }
            }
            v6 = v0[element(v5, d0)? + element(v11, d0)? * d0];
            if ((v6 == f64::from_bits(0)) || (!operation_0(v6)?)) {
                v3 = false;
            } else {
                v2[element(v11, d0)?] = v5;
                if (v5 != v11) {
                    for v13 in 1i64..=v4 {
                        v7 = v0[element(v11, d0)? + element(v13, d0)? * d0];
                        v0[element(v11, d0)? + element(v13, d0)? * d0] = v0[element(v5, d0)? + element(v13, d0)? * d0];
                        v0[element(v5, d0)? + element(v13, d0)? * d0] = v7;
                    }
                }
                for v14 in (v11).checked_add(1i64)?..=v4 {
                    v0[element(v14, d0)? + element(v11, d0)? * d0] = operation_2(v0[element(v14, d0)? + element(v11, d0)? * d0], v6)?;
                }
                for v15 in (v11).checked_add(1i64)?..=v4 {
                    v8 = v0[element(v11, d0)? + element(v15, d0)? * d0];
                    if (!operation_0(v8)?) {
                        v3 = false;
                    } else if (v8 != f64::from_bits(0)) {
                        for v16 in (v11).checked_add(1i64)?..=v4 {
                            v0[element(v16, d0)? + element(v15, d0)? * d0] = operation_3(v0[element(v16, d0)? + element(v15, d0)? * d0], v8, v0[element(v16, d0)? + element(v11, d0)? * d0])?;
                        }
                    }
                }
            }
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_5(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 / v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_solve(
    d0: usize,
    v0: &[f64],
    v1: &[i64],
    v2: &mut [f64],
) -> Option<()> {
    if v0.len() != d0.checked_mul(d0)? { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    let mut v4: i64;
    let mut v5: f64;
    v4 = i64::try_from(d0).ok()?;
    for v6 in 1i64..=v4 {
        v5 = v2[element(v6, d0)?];
        v2[element(v6, d0)?] = v2[element(v1[element(v6, d0)?], d0)?];
        v2[element(v1[element(v6, d0)?], d0)?] = v5;
    }
    for v7 in 1i64..=v4 {
        v5 = v2[element(v7, d0)?];
        for v8 in (v7).checked_add(1i64)?..=v4 {
            v2[element(v8, d0)?] = operation_3(v2[element(v8, d0)?], v5, v0[element(v8, d0)? + element(v7, d0)? * d0])?;
        }
    }
    for v9 in (1i64..=v4).rev() {
        v5 = operation_5(v2[element(v9, d0)?], v0[element(v9, d0)? + element(v9, d0)? * d0])?;
        v2[element(v9, d0)?] = v5;
        for v10 in 1i64..=(v9).checked_sub(1i64)? {
            v2[element(v10, d0)?] = operation_3(v2[element(v10, d0)?], v5, v0[element(v10, d0)? + element(v9, d0)? * d0])?;
        }
    }
    Some(())
}
