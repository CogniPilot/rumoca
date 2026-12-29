// Generated from Rumoca.LinearAlgebra by numerics_codegen.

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
fn operation_0(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 / v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_0((-v0), v1)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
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
pub(crate) fn array_reduce(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &[i64],
    v3: &[i64],
    v4: &[f64],
    v5: &[f64],
    v6: bool,
    v7: &[f64],
    v8: &mut [f64],
    v9: &mut [f64],
) -> Option<()> {
    if v0.len() != 2usize.checked_mul(d0)? { return None; }
    if v1.len() != 2usize.checked_mul(d1)? { return None; }
    if v2.len() != 3usize.checked_mul(usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)? { return None; }
    if v3.len() != d2 { return None; }
    if v4.len() != d2 { return None; }
    if v5.len() != usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()? { return None; }
    if v7.len() != usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()? { return None; }
    if v8.len() != usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()? { return None; }
    if v9.len() != d1 { return None; }
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: i64;
    let mut v13: f64;
    let mut v14: f64;
    if usize::try_from(i64::try_from(usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?).ok()?).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()? { return None; }
    v8.fill(f64::from_bits(0));
    if usize::try_from(i64::try_from(d1).ok()?).ok()? != d1 { return None; }
    v9.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v15 = offset + 1i64;
        v10 = v0[column(v15, 2usize, d0)?][element(1i64, 2usize)?];
        v11 = v0[column(v15, 2usize, d0)?][element(2i64, 2usize)?];
        v13 = (if v6 { operation_1(v5[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?], v7[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?])? } else { v5[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?] });
        v12 = v2[column(v10, 3usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(3i64, 3usize)?];
        v14 = v4[element(v12, d2)?];
        for offset in ((1i64).max(v2[column(v10, 3usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(1i64, 3usize)?])).checked_sub(1i64)?..((v12).checked_sub(1i64)?).min(i64::try_from(d2).ok()?) {
            let v16 = offset + 1i64;
            v13 = operation_2(v13, v4[element(v16, d2)?], v8[element(v3[element(v16, d2)?], usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?])?;
        }
        for offset in ((1i64).max((v12).checked_add(1i64)?)).checked_sub(1i64)?..(v2[column(v10, 3usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(2i64, 3usize)?]).min(i64::try_from(d2).ok()?) {
            let v17 = offset + 1i64;
            v13 = operation_2(v13, v4[element(v17, d2)?], v8[element(v3[element(v17, d2)?], usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?])?;
        }
        v8[element(v11, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?] = operation_0(v13, v14)?;
    }
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v18 = offset + 1i64;
        v10 = v1[column(v18, 2usize, d1)?][element(1i64, 2usize)?];
        v13 = (if v6 { operation_1(v5[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?], v7[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?])? } else { v5[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?] });
        for offset in ((1i64).max(v2[column(v10, 3usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(1i64, 3usize)?])).checked_sub(1i64)?..(v2[column(v10, 3usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(2i64, 3usize)?]).min(i64::try_from(d2).ok()?) {
            let v19 = offset + 1i64;
            v13 = operation_2(v13, v4[element(v19, d2)?], v8[element(v3[element(v19, d2)?], usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?])?;
        }
        v9[element(v18, d1)?] = v13;
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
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
fn operation_5(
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
        v2 = operation_4(v2, v0[element(v3, d0)?], v1[element(v3, d0)?])?;
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_7(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 * v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_8(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_7(v0, v1)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_recover(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &[i64],
    v3: &[i64],
    v4: &[f64],
    v5: &[f64],
    v6: &mut [f64],
    v7: bool,
    v8: &[f64],
) -> Option<bool> {
    if v0.len() != 2usize.checked_mul(d0)? { return None; }
    if v1.len() != 2usize.checked_mul(d1)? { return None; }
    if v2.len() != 2usize.checked_mul(usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)? { return None; }
    if v3.len() != d2 { return None; }
    if v4.len() != d2 { return None; }
    if v5.len() != d1 { return None; }
    if v6.len() != usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()? { return None; }
    if v8.len() != usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()? { return None; }
    let mut v10: bool;
    let mut v11: f64;
    let mut v12: i64;
    let mut v13: i64;
    v10 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v14 = offset + 1i64;
        v12 = v0[column(v14, 2usize, d0)?][element(2i64, 2usize)?];
        if (v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(1i64, 2usize)?] == v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(2i64, 2usize)?]) {
            v11 = (v4[element(v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(1i64, 2usize)?], d2)?] * v5[element(v3[element(v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(1i64, 2usize)?], d2)?], d1)?]);
        } else if (((v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(2i64, 2usize)?]).checked_sub(v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(1i64, 2usize)?])?).checked_add(1i64)? == i64::try_from(d1).ok()?) {
            v13 = (v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(1i64, 2usize)?]).checked_sub(1i64)?;
            v11 = operation_5(d1, v4.get(usize::try_from((v13).checked_add(1i64)?).ok()?.checked_sub(1)?..usize::try_from((v13).checked_add(i64::try_from(d1).ok()?)?).ok()?)?, v5)?;
        } else {
            v11 = (-f64::from_bits(0));
            for offset in ((1i64).max(v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(1i64, 2usize)?])).checked_sub(1i64)?..(v2[column(v12, 2usize, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?][element(2i64, 2usize)?]).min(i64::try_from(d2).ok()?) {
                let v15 = offset + 1i64;
                v11 = operation_4(v11, v4[element(v15, d2)?], v5[element(v3[element(v15, d2)?], d1)?])?;
            }
        }
        v6[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?] = (v6[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?] + v11);
        v10 = (v10 && operation_6(v6[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?])?);
        if v7 {
            v6[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?] = operation_8(v6[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?], v8[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?])?;
        }
    }
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v16 = offset + 1i64;
        v12 = v1[column(v16, 2usize, d1)?][element(2i64, 2usize)?];
        v6[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?] = (if v7 { operation_8(v5[element(v16, d1)?], v8[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_add(i64::try_from(d1).ok()?)?).ok()?)?])? } else { v5[element(v16, d1)?] });
        v10 = (v10 && operation_6(v5[element(v16, d1)?])?);
    }
    Some(v10)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_10(
    v0: f64,
    v1: f64,
) -> Option<bool> {
    let mut v2: bool;
    v2 = ((v0 > f64::from_bits(0)) && (v0 <= (f64::from_bits(4490088828488384512) * v1)));
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_pivot(
    d0: usize,
    v0: &[f64],
    v1: i64,
) -> Option<(f64, bool, bool)> {
    if v0.len() != d0 { return None; }
    let mut v2: f64;
    let mut v3: bool;
    let mut v4: bool;
    let mut v5: f64;
    v2 = v0[element(v1, d0)?];
    v3 = true;
    v5 = f64::from_bits(0);
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v6 = offset + 1i64;
        v3 = (v3 && operation_6(v0[element(v6, d0)?])?);
        v5 = rumoca_real_max(v5, (v0[element(v6, d0)?]).abs());
    }
    v4 = ((v3 && (v2 != f64::from_bits(0))) && (!operation_10((v2).abs(), v5)?));
    Some((v2, v3, v4))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_response(
    (d0, d1, d2, d3): (usize, usize, usize, usize),
    v0: i64,
    v1: f64,
    v2: &[i64],
    v3: &[f64],
    v4: &[i64],
    v5: &[i64],
    v6: &mut [f64],
    v7: &[i64],
    v8: &mut [f64],
) -> Option<(bool, bool)> {
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != 2usize.checked_mul(d1)? { return None; }
    if v5.len() != d2 { return None; }
    if v6.len() != d2 { return None; }
    if v7.len() != 2usize.checked_mul(d3)? { return None; }
    if v8.len() != d3 { return None; }
    let mut v10: bool;
    let mut v11: bool;
    let mut v12: i64;
    let mut v13: i64;
    let mut v14: f64;
    if usize::try_from(i64::try_from(d3).ok()?).ok()? != d3 { return None; }
    v8.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v15 = offset + 1i64;
        v12 = v2[element(v15, d0)?];
        if (v12 != v0) {
            for offset in ((1i64).max(v4[column(v12, 2usize, d1)?][element(1i64, 2usize)?])).checked_sub(1i64)?..(v4[column(v12, 2usize, d1)?][element(2i64, 2usize)?]).min(i64::try_from(d2).ok()?) {
                let v16 = offset + 1i64;
                v13 = v5[element(v16, d2)?];
                v8[element(v13, d3)?] = operation_2(v8[element(v13, d3)?], v3[element(v15, d0)?], v6[element(v16, d2)?])?;
            }
        }
    }
    v10 = true;
    v11 = false;
    for offset in ((1i64).max(v4[column(v0, 2usize, d1)?][element(1i64, 2usize)?])).checked_sub(1i64)?..(v4[column(v0, 2usize, d1)?][element(2i64, 2usize)?]).min(i64::try_from(d2).ok()?) {
        let v17 = offset + 1i64;
        v13 = v5[element(v17, d2)?];
        v14 = operation_0(v8[element(v13, d3)?], v1)?;
        v10 = (v10 && operation_6(v14)?);
        v11 = ((v11 || (v14 != v6[element(v17, d2)?])) || (v14 == f64::from_bits(0)));
        v6[element(v17, d2)?] = v14;
    }
    Some((v10, v11))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_schur(
    (d0, d1, d2, d3): (usize, usize, usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &[i64],
    v3: &[f64],
    v4: &[i64],
    v5: &[i64],
    v6: &[f64],
    v7: &mut [f64],
) -> Option<bool> {
    if v0.len() != 2usize.checked_mul(d0)? { return None; }
    if v1.len() != 3usize.checked_mul(d1)? { return None; }
    if v2.len() != d2 { return None; }
    if v3.len() != d2 { return None; }
    if v4.len() != 2usize.checked_mul(d1)? { return None; }
    if v5.len() != d3 { return None; }
    if v6.len() != d3 { return None; }
    if v7.len() != d0.checked_mul(d0)? { return None; }
    let mut v8: bool;
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v7.fill((-f64::from_bits(0)));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v12 = offset + 1i64;
        v9 = v0[column(v12, 2usize, d0)?][element(1i64, 2usize)?];
        for offset in ((1i64).max(v1[column(v9, 3usize, d1)?][element(1i64, 3usize)?])).checked_sub(1i64)?..(v1[column(v9, 3usize, d1)?][element(2i64, 3usize)?]).min(i64::try_from(d2).ok()?) {
            let v13 = offset + 1i64;
            v10 = v2[element(v13, d2)?];
            for offset in ((1i64).max(v4[column(v10, 2usize, d1)?][element(1i64, 2usize)?])).checked_sub(1i64)?..(v4[column(v10, 2usize, d1)?][element(2i64, 2usize)?]).min(i64::try_from(d3).ok()?) {
                let v14 = offset + 1i64;
                v11 = v5[element(v14, d3)?];
                v7[column(v11, d0, d0)?][element(v12, d0)?] = operation_4(v7[column(v11, d0, d0)?][element(v12, d0)?], v3[element(v13, d2)?], v6[element(v14, d3)?])?;
            }
        }
    }
    v8 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v15 = offset + 1i64;
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v16 = offset + 1i64;
            v8 = (v8 && operation_6(v7[column(v15, d0, d0)?][element(v16, d0)?])?);
        }
    }
    Some(v8)
}
