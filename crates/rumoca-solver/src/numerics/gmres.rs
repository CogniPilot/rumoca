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

#[inline]
fn column(index: i64, rows: usize, columns: usize) -> Option<std::ops::Range<usize>> {
    let first = element(index, columns)? * rows;
    Some(first..first + rows)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_defaults(
) -> Option<(f64, i64, i64)> {
    let mut v0: f64;
    let mut v1: i64;
    let mut v2: i64;
    v0 = f64::from_bits(4457293557087583675);
    v1 = 400i64;
    v2 = 8i64;
    Some((v0, v1, v2))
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
fn operation_2(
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
pub(crate) fn array_length(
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
        v2 = (v2 && operation_1(v0[element(v3, d0)?])?);
        v1 = operation_2(v1, v0[element(v3, d0)?])?;
    }
    v2 = (v2 && operation_1(v1)?);
    Some((v1, v2))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (if ((v1).abs() < f64::from_bits(4503599627370496)) { (v0 / v1) } else { (v0 * (f64::from_bits(4607182418800017408) / v1)) });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_residual(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: f64,
    v4: bool,
    v5: &mut [f64],
) -> Option<(f64, f64, bool, bool)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v5.len() != d0 { return None; }
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: bool;
    let mut v9: bool;
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v5.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v10 = offset + 1i64;
        v5[element(v10, d0)?] = (v0[element(v10, d0)?] - v1[element(v10, d0)?]);
    }
    let a0: &[f64] = v5;
    (v6, v9) = array_length(d0, a0)?;
    v7 = (if (v2 > f64::from_bits(0)) { (v6 / v2) } else { f64::from_bits(0) });
    v9 = (((v9 && (v2 > f64::from_bits(0))) && operation_1(v2)?) && ((!v4) || operation_1(v7)?));
    v8 = (v9 && (if v4 { (v7 <= rumoca_real_max(v3, f64::from_bits(4487126258331716666))) } else { (v6 <= (v3 * v2)) }));
    if ((v9 && (!v8)) && (!v4)) {
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v11 = offset + 1i64;
            v5[element(v11, d0)?] = operation_4(v5[element(v11, d0)?], v6)?;
        }
    }
    Some((v6, v7, v8, v9))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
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
fn operation_7(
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
fn operation_8(
    v0: [f64; 2usize],
    v1: [f64; 2usize],
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    v2 = [((v1[element(1i64, 2usize)?] * v0[element(1i64, 2usize)?]) - (v1[element(2i64, 2usize)?] * v0[element(2i64, 2usize)?])), ((v1[element(2i64, 2usize)?] * v0[element(1i64, 2usize)?]) + (v1[element(1i64, 2usize)?] * v0[element(2i64, 2usize)?]))];
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_arnoldi(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[f64],
    v1: &mut [f64],
    v2: &mut [f64],
    v3: &mut [f64],
    v4: f64,
    v5: f64,
    v9: &mut [f64],
) -> Option<(bool, bool)> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != 2usize.checked_mul(d2)? { return None; }
    if v3.len() != d2 { return None; }
    if v9.len() != d2 { return None; }
    let mut v10: bool;
    let mut v11: bool;
    let mut v12: i64;
    let mut v13: f64;
    let mut v14: f64;
    let mut v15: f64;
    let mut v16: f64;
    let mut v17: [f64; 2usize];
    let mut v18: [f64; 2usize];
    v12 = i64::try_from(d1).ok()?;
    if usize::try_from(i64::try_from(d2).ok()?).ok()? != d2 { return None; }
    v9.fill(f64::from_bits(0));
    v14 = f64::from_bits(0);
    for offset in 0i64..v12 {
        let v19 = offset + 1i64;
        v13 = (-f64::from_bits(0));
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v20 = offset + 1i64;
            v13 = operation_6(v13, v1[element(v20, d0)?], v0[column(v19, d0, d1)?][element(v20, d0)?])?;
        }
        v9[element(v19, d2)?] = v13;
        v14 = operation_2(v14, v13)?;
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v21 = offset + 1i64;
            v1[element(v21, d0)?] = operation_7(v1[element(v21, d0)?], v13, v0[column(v19, d0, d1)?][element(v21, d0)?])?;
        }
    }
    let a0: &[f64] = v1;
    (v16, v11) = array_length(d0, a0)?;
    for offset in 0i64..(v12).checked_sub(1i64)? {
        let v22 = offset + 1i64;
        v18 = [v9[element(v22, d2)?], v9[element((v22).checked_add(1i64)?, d2)?]];
        v17 = operation_8(v18, [v2[column(v22, 2usize, d2)?][element(1i64, 2usize)?], v2[column(v22, 2usize, d2)?][element(2i64, 2usize)?]])?;
        v9[element(v22, d2)?] = v17[element(1i64, 2usize)?];
        v9[element((v22).checked_add(1i64)?, d2)?] = v17[element(2i64, 2usize)?];
    }
    v15 = operation_2((v9[element(v12, d2)?]).abs(), v16)?;
    v11 = (v11 && operation_1(v15)?);
    v2[column(v12, 2usize, d2)?][element(1i64, 2usize)?] = (if ((v16 == f64::from_bits(0)) || (!v11)) { f64::from_bits(4607182418800017408) } else { (v9[element(v12, d2)?] / v15) });
    v2[column(v12, 2usize, d2)?][element(2i64, 2usize)?] = (if ((v16 == f64::from_bits(0)) || (!v11)) { f64::from_bits(0) } else { (-(v16 / v15)) });
    v18 = [v2[column(v12, 2usize, d2)?][element(1i64, 2usize)?], v2[column(v12, 2usize, d2)?][element(2i64, 2usize)?]];
    v17 = operation_8([v9[element(v12, d2)?], v16], v18)?;
    v9[element(v12, d2)?] = v17[element(1i64, 2usize)?];
    v17 = operation_8([v3[element(v12, d2)?], f64::from_bits(0)], v18)?;
    v3[element(v12, d2)?] = v17[element(1i64, 2usize)?];
    v3[element((v12).checked_add(1i64)?, d2)?] = v17[element(2i64, 2usize)?];
    v10 = ((((v3[element((v12).checked_add(1i64)?, d2)?]).abs() / v4) <= v5) || (v16 <= (f64::from_bits(4372995238176751616) * v14)));
    if (v11 && (!v10)) {
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v23 = offset + 1i64;
            v1[element(v23, d0)?] = operation_4(v1[element(v23, d0)?], v16)?;
        }
    }
    Some((v10, v11))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_correct(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: &mut [f64],
    v5: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d2 { return None; }
    if v2.len() != d2.checked_mul(d1)? { return None; }
    if v3.len() != d0 { return None; }
    if v5.len() != d1 { return None; }
    let mut v6: bool;
    let mut v7: i64;
    let mut v8: f64;
    let mut v9: f64;
    v7 = i64::try_from(d1).ok()?;
    if usize::try_from(v7).ok()? != d1 { return None; }
    v5.fill(f64::from_bits(0));
    v6 = true;
    for offset in (0i64..v7).rev() {
        let v10 = offset + 1i64;
        v9 = v1[element(v10, d2)?];
        for offset in ((v10).checked_add(1i64)?).checked_sub(1i64)?..v7 {
            let v11 = offset + 1i64;
            v9 = operation_7(v9, v2[column(v11, d2, d1)?][element(v10, d2)?], v5[element(v11, d1)?])?;
        }
        v8 = v2[column(v10, d2, d1)?][element(v10, d2)?];
        v6 = ((v6 && operation_1(v8)?) && (v8 != f64::from_bits(0)));
        v5[element(v10, d1)?] = (if v6 { (v9 / v8) } else { f64::from_bits(0) });
        v6 = (v6 && operation_1(v5[element(v10, d1)?])?);
    }
    if v6 {
        for offset in 0i64..v7 {
            let v12 = offset + 1i64;
            for offset in 0i64..i64::try_from(d0).ok()? {
                let v13 = offset + 1i64;
                v3[element(v13, d0)?] = operation_6(v3[element(v13, d0)?], v5[element(v12, d1)?], v0[column(v12, d0, d1)?][element(v13, d0)?])?;
            }
        }
    }
    Some(v6)
}
