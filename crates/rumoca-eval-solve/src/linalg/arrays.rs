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

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_7(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 + (v1 * v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_8(
    v0: [f64; 8usize],
) -> Option<f64> {
    let mut v1: f64;
    v1 = f64::from_bits(0);
    for v2 in 1i64..=4i64 {
        v1 = (v1 + (v0[element(v2, 8usize)?] + v0[element((v2).checked_add(4i64)?, 8usize)?]));
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_dot_from(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: i64,
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    let mut v3: f64;
    let mut v4: [f64; 8usize];
    let mut v5: i64;
    let mut v6: i64;
    v3 = f64::from_bits(0);
    if ((v2 >= 1i64) && (v2 <= i64::try_from(d0).ok()?)) {
        if usize::try_from(8i64).ok()? != 8usize { return None; }
        v4 = [f64::from_bits(0); 8usize];
        v6 = (((i64::try_from(d0).ok()?).checked_sub(v2)?).checked_add(1i64)?).checked_div(8i64)?;
        for v7 in 1i64..=v6 {
            v5 = ((v2).checked_sub(1i64)?).checked_add(((v7).checked_sub(1i64)?).checked_mul(8i64)?)?;
            for v8 in 1i64..=8i64 {
                v4[element(v8, 8usize)?] = operation_7(v4[element(v8, 8usize)?], v0[element((v5).checked_add(v8)?, d0)?], v1[element((v5).checked_add(v8)?, d0)?])?;
            }
        }
        v3 = operation_8(v4)?;
        for v9 in (v2).checked_add((v6).checked_mul(8i64)?)?..=i64::try_from(d0).ok()? {
            v3 = operation_7(v3, v0[element(v9, d0)?], v1[element(v9, d0)?])?;
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_norm_from(
    d0: usize,
    v0: &[f64],
    v1: i64,
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    let mut v2: f64;
    v2 = (array_dot_from(d0, v0, v0, v1)?).sqrt();
    Some(v2)
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_multiply(
    d0: usize,
    d1: usize,
    v0: &[f64],
    v1: &[f64],
    v2: &mut [f64],
) -> Option<()> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d0 { return None; }
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v2.fill(f64::from_bits(0));
    for v3 in 1i64..=i64::try_from(d1).ok()? {
        for v4 in 1i64..=i64::try_from(d0).ok()? {
            v2[element(v4, d0)?] = operation_7(v2[element(v4, d0)?], v0[element(v4, d0)? + element(v3, d1)? * d0], v1[element(v3, d1)?])?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_normalized(
    d0: usize,
    v0: &mut [f64],
    v1: f64,
) -> Option<()> {
    if v0.len() != d0 { return None; }
    for v3 in 1i64..=i64::try_from(d0).ok()? {
        v0[element(v3, d0)?] = operation_5(v0[element(v3, d0)?], v1)?;
    }
    Some(())
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_subtract_multiple(
    d0: usize,
    v0: &mut [f64],
    v1: f64,
    v2: &[f64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    for v4 in 1i64..=i64::try_from(d0).ok()? {
        v0[element(v4, d0)?] = operation_3(v0[element(v4, d0)?], v1, v2[element(v4, d0)?])?;
    }
    Some(())
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_14(
    d0: usize,
    d1: usize,
    v0: &[f64],
    v1: i64,
) -> Option<i64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v2: i64;
    let mut v3: f64;
    v2 = 0i64;
    if ((v1 >= 1i64) && (v1 <= (i64::try_from(d0).ok()?).min(i64::try_from(d1).ok()?))) {
        v2 = v1;
        v3 = v0[element(v1, d0)? + element(v1, d1)? * d0];
        for v4 in v1..=i64::try_from(d1).ok()? {
            for v5 in v1..=i64::try_from(d0).ok()? {
                if operation_1(v0[element(v5, d0)? + element(v4, d1)? * d0], v3, false)? {
                    v3 = v0[element(v5, d0)? + element(v4, d1)? * d0];
                    v2 = v4;
                }
            }
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_leading_pivot(
    d0: usize,
    d1: usize,
    v0: &[f64],
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v1: f64;
    v1 = f64::from_bits(0);
    if ((i64::try_from(d0).ok()? > 0i64) && (i64::try_from(d1).ok()? > 0i64)) {
        v1 = array_norm_from(d0, { let first = element(operation_14(d0, d1, v0, 1i64)?, d1)? * d0; &v0[first..first + d0] }, 1i64)?;
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_16(
    v0: f64,
    v1: f64,
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    let mut v3: f64;
    v3 = (v1).sqrt();
    v2 = [(if (v0 >= (0i64 as f64)) { v3 } else { (-v3) }), ((f64::from_bits(4611686018427387904) * (v1 + ((v0).abs() * v3)))).sqrt()];
    Some(v2)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_17(
    v0: f64,
    v1: f64,
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    let mut v3: f64;
    v3 = (if (v0 > (0i64 as f64)) { (-f64::from_bits(4607182418800017408)) } else { f64::from_bits(4607182418800017408) });
    v2 = [(v1 * (v3 * (-f64::from_bits(4611686018427387904)))), v3];
    Some(v2)
}

#[allow(unused_parens, unused_mut)]
#[inline]
fn operation_18(
    v0: f64,
    v1: f64,
    v2: [f64; 2usize],
) -> Option<f64> {
    let mut v3: f64;
    v3 = ((v2[element(1i64, 2usize)?] * v1) + (v2[element(2i64, 2usize)?] * v0));
    Some(v3)
}

#[allow(unused_parens, unused_mut)]
#[inline]
pub(super) fn array_qr_pivots(
    d0: usize,
    d1: usize,
    v0: &mut [f64],
    v1: &mut [f64],
) -> Option<()> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.min(d1) { return None; }
    let mut v3: i64;
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: f64;
    let mut v7: [f64; 2usize];
    let mut v8: f64;
    let mut v9: [f64; 2usize];
    v3 = i64::try_from(d0).ok()?;
    v4 = i64::try_from(d1).ok()?;
    if usize::try_from((v3).min(v4)).ok()? != d0.min(d1) { return None; }
    v1.fill(f64::from_bits(0));
    for v10 in 1i64..=(v3).min(v4) {
        v5 = operation_14(d0, d1, v0, v10)?;
        if (v5 != v10) {
            for v11 in 1i64..=v3 {
                v6 = v0[element(v11, d0)? + element(v10, d1)? * d0];
                v0[element(v11, d0)? + element(v10, d1)? * d0] = v0[element(v11, d0)? + element(v5, d1)? * d0];
                v0[element(v11, d0)? + element(v5, d1)? * d0] = v6;
            }
        }
        v7 = operation_16(v0[element(v10, d0)? + element(v10, d1)? * d0], array_dot_from(d0, { let first = element(v10, d1)? * d0; &v0[first..first + d0] }, { let first = element(v10, d1)? * d0; &v0[first..first + d0] }, v10)?)?;
        v1[element(v10, d0.min(d1))?] = (v7[element(1i64, 2usize)?]).abs();
        if (v7[element(2i64, 2usize)?] != (0i64 as f64)) {
            v0[element(v10, d0)? + element(v10, d1)? * d0] = operation_7(v0[element(v10, d0)? + element(v10, d1)? * d0], f64::from_bits(4607182418800017408), v7[element(1i64, 2usize)?])?;
            for v12 in v10..=v3 {
                v0[element(v12, d0)? + element(v10, d1)? * d0] = operation_5(v0[element(v12, d0)? + element(v10, d1)? * d0], v7[element(2i64, 2usize)?])?;
            }
            v8 = array_norm_from(d0, { let first = element(v10, d1)? * d0; &v0[first..first + d0] }, v10)?;
            for v13 in v10..=v3 {
                v0[element(v13, d0)? + element(v10, d1)? * d0] = operation_5(v0[element(v13, d0)? + element(v10, d1)? * d0], v8)?;
            }
            for v14 in (v10).checked_add(1i64)?..=v4 {
                v9 = operation_17(v7[element(1i64, 2usize)?], array_dot_from(d0, { let first = element(v10, d1)? * d0; &v0[first..first + d0] }, { let first = element(v14, d1)? * d0; &v0[first..first + d0] }, v10)?)?;
                for v15 in v10..=v3 {
                    v0[element(v15, d0)? + element(v14, d1)? * d0] = operation_18(v0[element(v15, d0)? + element(v14, d1)? * d0], v0[element(v15, d0)? + element(v10, d1)? * d0], v9)?;
                }
            }
        }
    }
    Some(())
}
