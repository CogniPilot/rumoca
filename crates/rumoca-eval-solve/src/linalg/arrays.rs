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
pub(crate) fn array_prefer_pivot(
    v0: f64,
    v1: f64,
    v2: bool,
) -> Option<bool> {
    let mut v3: bool;
    v3 = (((v0).abs() > (v1).abs()) || ((v2 && (v0 != f64::from_bits(0))) && ((v0).abs() == (v1).abs())));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (if ((v1).abs() < f64::from_bits(4503599627370496)) { (v0 / v1) } else { (v0 * (f64::from_bits(4607182418800017408) / v1)) });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_eliminate(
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
pub(crate) fn array_factor(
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
                if array_prefer_pivot(v0[element(v12, d0)? + element(v11, d0)? * d0], v0[element(v5, d0)? + element(v11, d0)? * d0], false)? {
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
                            v0[element(v16, d0)? + element(v15, d0)? * d0] = array_eliminate(v0[element(v16, d0)? + element(v15, d0)? * d0], v8, v0[element(v16, d0)? + element(v11, d0)? * d0])?;
                        }
                    }
                }
            }
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_normalize(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 / v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_solve(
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
            v2[element(v8, d0)?] = array_eliminate(v2[element(v8, d0)?], v5, v0[element(v8, d0)? + element(v7, d0)? * d0])?;
        }
    }
    for v9 in (1i64..=v4).rev() {
        v5 = array_normalize(v2[element(v9, d0)?], v0[element(v9, d0)? + element(v9, d0)? * d0])?;
        v2[element(v9, d0)?] = v5;
        for v10 in 1i64..=(v9).checked_sub(1i64)? {
            v2[element(v10, d0)?] = array_eliminate(v2[element(v10, d0)?], v5, v0[element(v10, d0)? + element(v9, d0)? * d0])?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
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

#[allow(unused_parens, unused_mut, unused_variables)]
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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_dot_from(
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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_norm_from(
    d0: usize,
    v0: &[f64],
    v1: i64,
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    let mut v2: f64;
    v2 = (array_dot_from(d0, v0, v0, v1)?).sqrt();
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_multiply(
    (d0, d1): (usize, usize),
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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_normalized(
    d0: usize,
    v0: &mut [f64],
    v1: f64,
) -> Option<()> {
    if v0.len() != d0 { return None; }
    for v3 in 1i64..=i64::try_from(d0).ok()? {
        v0[element(v3, d0)?] = array_normalize(v0[element(v3, d0)?], v1)?;
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_subtract_multiple(
    d0: usize,
    v0: &mut [f64],
    v1: f64,
    v2: &[f64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    for v4 in 1i64..=i64::try_from(d0).ok()? {
        v0[element(v4, d0)?] = array_eliminate(v0[element(v4, d0)?], v1, v2[element(v4, d0)?])?;
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_14(
    (d0, d1): (usize, usize),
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
                if array_prefer_pivot(v0[element(v5, d0)? + element(v4, d1)? * d0], v3, false)? {
                    v3 = v0[element(v5, d0)? + element(v4, d1)? * d0];
                    v2 = v4;
                }
            }
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_leading_pivot(
    (d0, d1): (usize, usize),
    v0: &[f64],
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v1: f64;
    v1 = f64::from_bits(0);
    if ((i64::try_from(d0).ok()? > 0i64) && (i64::try_from(d1).ok()? > 0i64)) {
        v1 = array_norm_from(d0, { let first = element(operation_14((d0, d1), v0, 1i64)?, d1)? * d0; &v0[first..first + d0] }, 1i64)?;
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_16(
    v0: f64,
    v1: f64,
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    let mut v3: f64;
    v3 = (v1).sqrt();
    v2 = [(if (v0 >= f64::from_bits(0)) { v3 } else { (-v3) }), ((f64::from_bits(4611686018427387904) * (v1 + ((v0).abs() * v3)))).sqrt()];
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_17(
    v0: f64,
    v1: f64,
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    let mut v3: f64;
    v3 = (if (v0 > f64::from_bits(0)) { (-f64::from_bits(4607182418800017408)) } else { f64::from_bits(4607182418800017408) });
    v2 = [(v1 * (v3 * (-f64::from_bits(4611686018427387904)))), v3];
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_qr_pivots(
    (d0, d1): (usize, usize),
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
        v5 = operation_14((d0, d1), v0, v10)?;
        if (v5 != v10) {
            for v11 in 1i64..=v3 {
                v6 = v0[element(v11, d0)? + element(v10, d1)? * d0];
                v0[element(v11, d0)? + element(v10, d1)? * d0] = v0[element(v11, d0)? + element(v5, d1)? * d0];
                v0[element(v11, d0)? + element(v5, d1)? * d0] = v6;
            }
        }
        v7 = operation_16(v0[element(v10, d0)? + element(v10, d1)? * d0], array_dot_from(d0, { let first = element(v10, d1)? * d0; &v0[first..first + d0] }, { let first = element(v10, d1)? * d0; &v0[first..first + d0] }, v10)?)?;
        v1[element(v10, d0.min(d1))?] = (v7[element(1i64, 2usize)?]).abs();
        if (v7[element(2i64, 2usize)?] != f64::from_bits(0)) {
            v0[element(v10, d0)? + element(v10, d1)? * d0] = operation_7(v0[element(v10, d0)? + element(v10, d1)? * d0], f64::from_bits(4607182418800017408), v7[element(1i64, 2usize)?])?;
            for v12 in v10..=v3 {
                v0[element(v12, d0)? + element(v10, d1)? * d0] = array_normalize(v0[element(v12, d0)? + element(v10, d1)? * d0], v7[element(2i64, 2usize)?])?;
            }
            v8 = array_norm_from(d0, { let first = element(v10, d1)? * d0; &v0[first..first + d0] }, v10)?;
            for v13 in v10..=v3 {
                v0[element(v13, d0)? + element(v10, d1)? * d0] = array_normalize(v0[element(v13, d0)? + element(v10, d1)? * d0], v8)?;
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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_largest_column(
    (d0, d1): (usize, usize),
    v0: &[f64],
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v1: f64;
    v1 = f64::from_bits(0);
    for v2 in 1i64..=i64::try_from(d1).ok()? {
        v1 = rumoca_real_max(v1, array_norm_from(d0, { let first = element(v2, d1)? * d0; &v0[first..first + d0] }, 1i64)?);
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_low_line(
    v0: f64,
    v1: f64,
) -> Option<bool> {
    let mut v2: bool;
    v2 = ((v0 > f64::from_bits(0)) && (v0 <= (f64::from_bits(4490088828488384512) * v1)));
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_22(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: i64,
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v2: f64;
    v2 = f64::from_bits(0);
    for v3 in 1i64..=i64::try_from(d1).ok()? {
        v2 = rumoca_real_max(v2, (v0[element(v1, d0)? + element(v3, d1)? * d0]).abs());
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_has_low_lines(
    (d0, d1): (usize, usize),
    v0: &[f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v1: bool;
    let mut v2: f64;
    v2 = array_largest_column((d0, d1), v0)?;
    v1 = false;
    for v3 in 1i64..=i64::try_from(d0).ok()? {
        if array_low_line(operation_22((d0, d1), v0, v3)?, v2)? {
            v1 = true;
            break;
        }
    }
    if (!v1) {
        for v4 in 1i64..=i64::try_from(d1).ok()? {
            if array_low_line(array_norm_from(d0, { let first = element(v4, d1)? * d0; &v0[first..first + d0] }, 1i64)?, v2)? {
                v1 = true;
                break;
            }
        }
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_line_scale(
    v0: f64,
    v1: f64,
    v2: bool,
) -> Option<f64> {
    let mut v3: f64;
    let mut v4: f64;
    let mut v5: f64;
    let mut v6: f64;
    v4 = (if v2 { (v1 / v0) } else { (v0 / v1) });
    v5 = (f64::from_bits(4611686018427387904)).powf(rumoca_real_min(f64::from_bits(4652209618980700160), (((v4).ln() / (f64::from_bits(4611686018427387904)).ln())).floor()));
    v6 = (if (v5 > v4) { (v5 / f64::from_bits(4611686018427387904)) } else { (if ((f64::from_bits(4611686018427387904) * v5) <= v4) { (f64::from_bits(4611686018427387904) * v5) } else { v5 }) });
    v3 = (if (v2 || (v6 == v4)) { v6 } else { (f64::from_bits(4611686018427387904) * v6) });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_scale_entry(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 * v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_weights(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &mut [f64],
    v2: f64,
    v3: &mut [f64],
    v4: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d1 { return None; }
    let mut v6: bool;
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: f64;
    let mut v10: f64;
    let mut v11: f64;
    v7 = i64::try_from(d0).ok()?;
    v8 = i64::try_from(d1).ok()?;
    if usize::try_from(v7).ok()? != d0 { return None; }
    v3.fill(f64::from_bits(4607182418800017408));
    if usize::try_from(v8).ok()? != d1 { return None; }
    v4.fill(f64::from_bits(4607182418800017408));
    v6 = false;
    for v12 in 1i64..=v8 {
        for v13 in 1i64..=v7 {
            v1[element(v13, d0)? + element(v12, d1)? * d0] = array_normalize(v1[element(v13, d0)? + element(v12, d1)? * d0], v2)?;
        }
    }
    v9 = array_largest_column((d0, d1), v0)?;
    for v14 in 1i64..=v7 {
        v10 = operation_22((d0, d1), v0, v14)?;
        v11 = rumoca_real_max(v10, operation_22((d0, d1), v1, v14)?);
        if (array_low_line(v10, v9)? && (v11 < v9)) {
            v3[element(v14, d0)?] = array_line_scale(v11, v9, true)?;
            v6 = (v6 || (v3[element(v14, d0)?] != f64::from_bits(4607182418800017408)));
            for v15 in 1i64..=v8 {
                v1[element(v14, d0)? + element(v15, d1)? * d0] = array_scale_entry(v1[element(v14, d0)? + element(v15, d1)? * d0], v3[element(v14, d0)?])?;
            }
        }
    }
    for v16 in 1i64..=v8 {
        v4[element(v16, d1)?] = array_norm_from(d0, { let first = element(v16, d1)? * d0; &v1[first..first + d0] }, 1i64)?;
        for v17 in 1i64..=v7 {
            v1[element(v17, d0)? + element(v16, d1)? * d0] = array_scale_entry(v0[element(v17, d0)? + element(v16, d1)? * d0], v3[element(v17, d0)?])?;
        }
    }
    v9 = array_largest_column((d0, d1), v1)?;
    for v18 in 1i64..=v8 {
        v10 = array_norm_from(d0, { let first = element(v18, d1)? * d0; &v1[first..first + d0] }, 1i64)?;
        v11 = rumoca_real_max(v10, v4[element(v18, d1)?]);
        v4[element(v18, d1)?] = f64::from_bits(4607182418800017408);
        if (array_low_line(v10, v9)? && (v11 < v9)) {
            v4[element(v18, d1)?] = array_line_scale(v11, v9, false)?;
            v6 = (v6 || (v4[element(v18, d1)?] != f64::from_bits(4607182418800017408)));
        }
    }
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_correction_rhs(
    d0: usize,
    v0: &mut [f64],
    v1: &[f64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    for v3 in 1i64..=i64::try_from(d0).ok()? {
        v0[element(v3, d0)?] = array_scale_entry((-v0[element(v3, d0)?]), v1[element(v3, d0)?])?;
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_rank_threshold(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = ((rumoca_real_max(v0, v1) * v2) * v3);
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_correction_cutoff(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: f64,
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.min(d1) { return None; }
    let mut v3: f64;
    let mut v4: f64;
    v4 = f64::from_bits(0);
    for v5 in 1i64..=i64::try_from(d0.min(d1)).ok()? {
        v4 = rumoca_real_max(v4, v1[element(v5, d0.min(d1))?]);
    }
    v3 = array_rank_threshold((i64::try_from(d0).ok()? as f64), (i64::try_from(d1).ok()? as f64), v2, v4)?;
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_conditioning(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: f64,
) -> Option<(f64, f64)> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d2 { return None; }
    let mut v3: f64;
    let mut v4: f64;
    let mut v5: f64;
    let mut v6: f64;
    v5 = array_leading_pivot((d0, d1), v0)?;
    v4 = array_rank_threshold((i64::try_from(d0).ok()? as f64), (i64::try_from(d1).ok()? as f64), v2, f64::from_bits(4607182418800017408))?;
    v3 = f64::from_bits(0);
    if (i64::try_from(d2).ok()? > 0i64) {
        v6 = v1[element(1i64, d2)?];
        for v7 in 2i64..=i64::try_from(d2).ok()? {
            v6 = rumoca_real_min(v6, v1[element(v7, d2)?]);
        }
        if ((v5 > f64::from_bits(0)) && operation_0(v6)?) {
            v3 = array_normalize(v6, v5)?;
        }
    }
    Some((v3, v4))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_31(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0 >= f64::from_bits(4503599627370496)) && operation_0(v0)?);
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_32(
    v0: [f64; 3usize],
    v1: [f64; 2usize],
    v2: f64,
) -> Option<[f64; 3usize]> {
    let mut v3: [f64; 3usize];
    let mut v4: f64;
    let mut v5: f64;
    v4 = (v1[element(1i64, 2usize)?] / v2);
    v5 = (v1[element(2i64, 2usize)?] / v2);
    v3 = [(v0[element(1i64, 3usize)?] + (v4 * v4)), (v0[element(2i64, 3usize)?] + (v5 * v5)), (v0[element(3i64, 3usize)?] + (v4 * v5))];
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_33(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<[f64; 2usize]> {
    let mut v4: [f64; 2usize];
    let mut v5: f64;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: f64;
    let mut v10: f64;
    let mut v11: f64;
    let mut v12: f64;
    v5 = (v1 - v0);
    v6 = (if ((v5).abs() > (v2).abs()) { (v5).abs() } else { (v2).abs() });
    v7 = (if (v6 > f64::from_bits(0)) { v6 } else { f64::from_bits(4607182418800017408) });
    v8 = (v5 / v7);
    v9 = (f64::from_bits(4611686018427387904) * (v2 / v7));
    v10 = (((v8 * v8) + (v9 * v9))).sqrt();
    v11 = (if ((v2).abs() <= ((v3 * (v0).sqrt()) * (v1).sqrt())) { f64::from_bits(0) } else { (if (v5 == f64::from_bits(0)) { f64::from_bits(4607182418800017408) } else { (v9 / (if (v8 < f64::from_bits(0)) { (v8 - v10) } else { (v8 + v10) })) }) });
    v12 = (f64::from_bits(4607182418800017408) / ((f64::from_bits(4607182418800017408) + (v11 * v11))).sqrt());
    v4 = (if (((v12 * v11)).abs() < f64::from_bits(4503599627370496)) { [f64::from_bits(4607182418800017408), f64::from_bits(0)] } else { [v12, (v12 * v11)] });
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_34(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<[f64; 2usize]> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    let mut v5: [f64; 2usize];
    let mut v6: [f64; 3usize];
    let mut v7: f64;
    if (operation_31(v2)? && operation_31(v3)?) {
        v6 = [v2, v3, array_dot_from(d0, v0, v1, 1i64)?];
    } else {
        v7 = f64::from_bits(0);
        for v8 in 1i64..=i64::try_from(d0).ok()? {
            v7 = rumoca_real_max(v7, rumoca_real_max((v0[element(v8, d0)?]).abs(), (v1[element(v8, d0)?]).abs()));
        }
        if usize::try_from(3i64).ok()? != 3usize { return None; }
        v6 = [f64::from_bits(0); 3usize];
        if (v7 > f64::from_bits(0)) {
            for v9 in 1i64..=i64::try_from(d0).ok()? {
                v6 = operation_32(v6, [v0[element(v9, d0)?], v1[element(v9, d0)?]], v7)?;
            }
        }
    }
    v5 = operation_33(v6[element(1i64, 3usize)?], v6[element(2i64, 3usize)?], v6[element(3i64, 3usize)?], v4)?;
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_35(
    v0: [f64; 2usize],
    v1: [f64; 2usize],
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    v2 = [((v1[element(1i64, 2usize)?] * v0[element(1i64, 2usize)?]) - (v1[element(2i64, 2usize)?] * v0[element(2i64, 2usize)?])), ((v1[element(2i64, 2usize)?] * v0[element(1i64, 2usize)?]) + (v1[element(1i64, 2usize)?] * v0[element(2i64, 2usize)?]))];
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_36(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    let mut v3: f64;
    let mut v4: f64;
    let mut v5: f64;
    v3 = rumoca_real_max((v1).abs(), v0);
    v4 = rumoca_real_min((v1).abs(), v0);
    v5 = (if (v3 > f64::from_bits(0)) { (v4 / v3) } else { f64::from_bits(0) });
    v2 = (v3 * ((f64::from_bits(4607182418800017408) + (v5 * v5))).sqrt());
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_37(
    d0: usize,
    v0: &[f64],
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    let mut v1: f64;
    let mut v2: f64;
    v2 = array_dot_from(d0, v0, v0, 1i64)?;
    if operation_31(v2)? {
        v1 = (v2).sqrt();
    } else {
        v1 = f64::from_bits(0);
        for v3 in 1i64..=i64::try_from(d0).ok()? {
            v1 = operation_36(v1, v0[element(v3, d0)?])?;
        }
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_factor_tall(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: f64,
    v3: &mut [f64],
    v4: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v3.len() != d1.checked_mul(d1)? { return None; }
    if v4.len() != d1 { return None; }
    let mut v5: bool;
    let mut v6: i64;
    let mut v7: i64;
    let mut v8: f64;
    let mut v9: [f64; 2usize];
    let mut v10: [f64; 2usize];
    let mut v11: bool;
    v6 = i64::try_from(d0).ok()?;
    v7 = i64::try_from(d1).ok()?;
    v8 = (v1 * ((v6 as f64)).sqrt());
    if usize::try_from(v7).ok()? != d1 { return None; }
    if usize::try_from(v7).ok()? != d1 { return None; }
    v3.fill(f64::from_bits(0));
    if usize::try_from(v7).ok()? != d1 { return None; }
    v4.fill(f64::from_bits(0));
    v5 = (((v6 >= v7) && (v1 > f64::from_bits(0))) && (v1 < f64::from_bits(4607182418800017408)));
    for v12 in 1i64..=v7 {
        v3[element(v12, d1)? + element(v12, d1)? * d1] = f64::from_bits(4607182418800017408);
        for v13 in 1i64..=v6 {
            if (!operation_0(v0[element(v13, d0)? + element(v12, d1)? * d0])?) {
                v5 = false;
            }
        }
    }
    if v5 {
        for v14 in 1i64..=v7 {
            v4[element(v14, d1)?] = array_dot_from(d0, { let first = element(v14, d1)? * d0; &v0[first..first + d0] }, { let first = element(v14, d1)? * d0; &v0[first..first + d0] }, 1i64)?;
        }
        v5 = false;
        for v15 in 1i64..=64i64 {
            v11 = false;
            for v16 in 1i64..=v7 {
                for v17 in (v16).checked_add(1i64)?..=v7 {
                    v9 = operation_34(d0, { let first = element(v16, d1)? * d0; &v0[first..first + d0] }, { let first = element(v17, d1)? * d0; &v0[first..first + d0] }, v4[element(v16, d1)?], v4[element(v17, d1)?], v8)?;
                    if (v9[element(2i64, 2usize)?] != f64::from_bits(0)) {
                        for v18 in 1i64..=v6 {
                            v10 = operation_35([v0[element(v18, d0)? + element(v16, d1)? * d0], v0[element(v18, d0)? + element(v17, d1)? * d0]], v9)?;
                            v0[element(v18, d0)? + element(v16, d1)? * d0] = v10[element(1i64, 2usize)?];
                            v0[element(v18, d0)? + element(v17, d1)? * d0] = v10[element(2i64, 2usize)?];
                        }
                        for v19 in 1i64..=v7 {
                            v10 = operation_35([v3[element(v19, d1)? + element(v16, d1)? * d1], v3[element(v19, d1)? + element(v17, d1)? * d1]], v9)?;
                            v3[element(v19, d1)? + element(v16, d1)? * d1] = v10[element(1i64, 2usize)?];
                            v3[element(v19, d1)? + element(v17, d1)? * d1] = v10[element(2i64, 2usize)?];
                        }
                        v4[element(v16, d1)?] = array_dot_from(d0, { let first = element(v16, d1)? * d0; &v0[first..first + d0] }, { let first = element(v16, d1)? * d0; &v0[first..first + d0] }, 1i64)?;
                        v4[element(v17, d1)?] = array_dot_from(d0, { let first = element(v17, d1)? * d0; &v0[first..first + d0] }, { let first = element(v17, d1)? * d0; &v0[first..first + d0] }, 1i64)?;
                        v11 = true;
                    }
                }
            }
            if (!v11) {
                v5 = true;
                break;
            }
        }
        for v20 in 1i64..=v7 {
            v4[element(v20, d1)?] = operation_37(d0, { let first = element(v20, d1)? * d0; &v0[first..first + d0] })?;
            if (!operation_0(v4[element(v20, d1)?])?) {
                v5 = false;
            } else if (v4[element(v20, d1)?] != f64::from_bits(0)) {
                for v21 in 1i64..=v6 {
                    v0[element(v21, d0)? + element(v20, d1)? * d0] = array_normalize(v0[element(v21, d0)? + element(v20, d1)? * d0], v4[element(v20, d1)?])?;
                }
            }
        }
    }
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_39(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (if (v1 > v2) { (v0 / v1) } else { f64::from_bits(0) });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_solve_svd(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: &[f64],
    v4: f64,
    v5: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d2.checked_mul(d1)? { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d0 { return None; }
    if v5.len() != d2 { return None; }
    let mut v6: bool;
    let mut v7: f64;
    if usize::try_from(i64::try_from(d2).ok()?).ok()? != d2 { return None; }
    v5.fill(f64::from_bits(0));
    v6 = (operation_0(v4)? && (v4 >= f64::from_bits(0)));
    if v6 {
        for v8 in 1i64..=i64::try_from(d1).ok()? {
            v7 = operation_39(array_dot_from(d0, { let first = element(v8, d1)? * d0; &v0[first..first + d0] }, v3, 1i64)?, v2[element(v8, d1)?], v4)?;
            if (v7 != f64::from_bits(0)) {
                for v9 in 1i64..=i64::try_from(d2).ok()? {
                    v5[element(v9, d2)?] = operation_7(v5[element(v9, d2)?], v7, v1[element(v9, d2)? + element(v8, d1)? * d2])?;
                }
            }
        }
    }
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_weakest(
    d0: usize,
    v0: &[f64],
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    let mut v1: i64;
    v1 = 0i64;
    if (i64::try_from(d0).ok()? > 0i64) {
        v1 = 1i64;
        for v2 in 2i64..=i64::try_from(d0).ok()? {
            if (v0[element(v2, d0)?] < v0[element(v1, d0)?]) {
                v1 = v2;
            }
        }
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_direction(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: i64,
    v2: &mut [f64],
) -> Option<()> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v2.len() != d0 { return None; }
    let mut v3: i64;
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: bool;
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: f64;
    let mut v10: f64;
    v3 = i64::try_from(d0).ok()?;
    v4 = i64::try_from(d1).ok()?;
    if usize::try_from(v3).ok()? != d0 { return None; }
    v2.fill(f64::from_bits(0));
    v6 = false;
    for v11 in 1i64..=v3 {
        v2[element(v11, d0)?] = v0[element(v11, d0)? + element(v1, d1)? * d0];
        if (v2[element(v11, d0)?] != f64::from_bits(0)) {
            v6 = true;
        }
    }
    if ((!v6) && (v3 > 0i64)) {
        v8 = f64::from_bits(9218868437227405311);
        v5 = 1i64;
        for v12 in 1i64..=v3 {
            v7 = f64::from_bits(0);
            for v13 in 1i64..=v4 {
                v7 = operation_7(v7, v0[element(v12, d0)? + element(v13, d1)? * d0], v0[element(v12, d0)? + element(v13, d1)? * d0])?;
            }
            if (v7 < v8) {
                v8 = v7;
                v5 = v12;
            }
        }
        if usize::try_from(v3).ok()? != d0 { return None; }
        v2.fill(f64::from_bits(0));
        v2[element(v5, d0)?] = f64::from_bits(4607182418800017408);
        for v14 in 1i64..=2i64 {
            for v15 in 1i64..=v4 {
                v9 = array_dot_from(d0, { let first = element(v15, d1)? * d0; &v0[first..first + d0] }, v2, 1i64)?;
                for v16 in 1i64..=v3 {
                    v2[element(v16, d0)?] = array_eliminate(v2[element(v16, d0)?], v9, v0[element(v16, d0)? + element(v15, d1)? * d0])?;
                }
            }
        }
        v10 = operation_37(d0, v2)?;
        for v17 in 1i64..=v3 {
            v2[element(v17, d0)?] = array_normalize(v2[element(v17, d0)?], v10)?;
        }
    }
    Some(())
}
