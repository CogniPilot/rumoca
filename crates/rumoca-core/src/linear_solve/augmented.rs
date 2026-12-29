// Generated from Rumoca.LinearAlgebra by numerics_codegen.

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
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
) -> Option<bool> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    let mut v2: bool;
    let mut v3: i64;
    let mut v4 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v5 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v6 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v7 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v8 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: i64;
    let mut v13: i64;
    let mut v14: bool;
    v3 = (i64::try_from(d0).ok()?).checked_sub(1i64)?;
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v4.fill(0i64);
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v5.fill(0i64);
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v6.fill(0i64);
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v7.fill(0i64);
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v8.fill(0i64);
    v2 = true;
    for offset in 0i64..v3 {
        let v15 = offset + 1i64;
        v8[element(1i64, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v15;
        v11 = 1i64;
        v12 = 0i64;
        for offset in 0i64..v15 {
            let v16 = offset + 1i64;
            if ((v16 > v11) || (v12 != 0i64)) {
                break;
            }
            v9 = v8[element(v16, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?];
            for offset in ((1i64).max(v0[element(v9, d0)?])).checked_sub(1i64)?..((v0[element((v9).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
                let v17 = offset + 1i64;
                v10 = v1[element(v17, d1)?];
                v14 = (if (v10 == 0i64) { false } else { (v6[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] != v15) });
                if v14 {
                    v6[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v15;
                    v7[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v9;
                    if (v4[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] == 0i64) {
                        v12 = v10;
                        break;
                    }
                    v11 = (v11).checked_add(1i64)?;
                    v8[element(v11, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v4[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?];
                }
            }
        }
        if (v12 == 0i64) {
            v2 = false;
            break;
        }
        for offset in 0i64..v15 {
            let v18 = offset + 1i64;
            v9 = v7[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?];
            v13 = v5[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?];
            v4[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v9;
            v5[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v12;
            v12 = v13;
            if (v12 == 0i64) {
                break;
            }
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: i64,
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v2: bool;
    let mut v3: i64;
    let mut v4: i64;
    let mut v5 = vec![0i64; usize::try_from((i64::try_from(d1).ok()?).checked_add(1i64)?).ok()?];
    let mut v6 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_mul(i64::try_from(d1).ok()?)?).ok()?];
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: i64;
    v3 = i64::try_from(d1).ok()?;
    v4 = i64::try_from(d0).ok()?;
    if usize::try_from((v3).checked_add(1i64)?).ok()? != usize::try_from((i64::try_from(d1).ok()?).checked_add(1i64)?).ok()? { return None; }
    v5.fill(1i64);
    if usize::try_from((v4).checked_mul(v3)?).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_mul(i64::try_from(d1).ok()?)?).ok()? { return None; }
    v6.fill(0i64);
    v10 = 1i64;
    v7 = (if (v1 == 0i64) { 1i64 } else { ((v4).checked_sub(v1)?).checked_add(1i64)? });
    v8 = (if (v1 == 0i64) { v3 } else { v4 });
    for offset in 0i64..v3 {
        let v11 = offset + 1i64;
        for offset in ((1i64).max(v7)).checked_sub(1i64)?..(v4).min(v8) {
            let v12 = offset + 1i64;
            v9 = (if (v1 == 0i64) { v12 } else { ((v11).checked_add(v12)?).checked_sub(v1)? });
            if (((v9 >= 1i64) && (v9 <= v3)) && (v0[column(v11, d0, d1)?][element(v12, d0)?] != f64::from_bits(0))) {
                v6[element(v10, usize::try_from((i64::try_from(d0).ok()?).checked_mul(i64::try_from(d1).ok()?)?).ok()?)?] = v9;
                v10 = (v10).checked_add(1i64)?;
            }
        }
        v5[element((v11).checked_add(1i64)?, usize::try_from((i64::try_from(d1).ok()?).checked_add(1i64)?).ok()?)?] = v10;
    }
    v2 = operation_0((usize::try_from((i64::try_from(d1).ok()?).checked_add(1i64)?).ok()?, usize::try_from((i64::try_from(d0).ok()?).checked_mul(i64::try_from(d1).ok()?)?).ok()?), v5.as_slice(), v6.as_slice())?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: i64,
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v2: bool;
    v2 = (if (v1 == 0i64) { (i64::try_from(d0).ok()? >= i64::try_from(d1).ok()?) } else { (((v1 > 0i64) && (v1 <= i64::try_from(d0).ok()?)) && ((i64::try_from(d0).ok()?).checked_sub(v1)? < v1)) });
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v3 = offset + 1i64;
        if (!v2) {
            break;
        }
        if (v0[column(v3, d0, d1)?][element((if (v1 == 0i64) { v3 } else { v1 }), d0)?] == f64::from_bits(0)) {
            v2 = operation_1((d0, d1), v0, v1)?;
            break;
        }
    }
    Some(v2)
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
fn operation_4(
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
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 - (v1 * v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_reduce_augmented(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v2: bool;
    let mut v3: i64;
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    v3 = i64::try_from(d0).ok()?;
    v4 = i64::try_from(d1).ok()?;
    v2 = (v3 > v4);
    if v2 {
        v2 = operation_2((d0, d1), v0, 0i64)?;
    }
    if v2 {
        for offset in 0i64..v4 {
            let v9 = offset + 1i64;
            v5 = v9;
            v6 = v0[column(v9, d0, d1)?][element(v9, d0)?];
            for v10 in v9..=v4 {
                if (!operation_3(v0[column(v10, d0, d1)?][element(v9, d0)?])?) {
                    v2 = false;
                } else if operation_4(v0[column(v10, d0, d1)?][element(v9, d0)?], v6, true)? {
                    v5 = v10;
                    v6 = v0[column(v10, d0, d1)?][element(v9, d0)?];
                }
            }
            if ((!v2) || (v6 == f64::from_bits(0))) {
                v2 = false;
                break;
            }
            if (v5 != v9) {
                for offset in 0i64..v3 {
                    let v11 = offset + 1i64;
                    v7 = v0[column(v9, d0, d1)?][element(v11, d0)?];
                    v0[column(v9, d0, d1)?][element(v11, d0)?] = v0[column(v5, d0, d1)?][element(v11, d0)?];
                    v0[column(v5, d0, d1)?][element(v11, d0)?] = v7;
                }
            }
            for v12 in v9..=v3 {
                v0[column(v9, d0, d1)?][element(v12, d0)?] = operation_5(v0[column(v9, d0, d1)?][element(v12, d0)?], v6)?;
            }
            for offset in 0i64..v4 {
                let v13 = offset + 1i64;
                if (v13 != v9) {
                    v8 = v0[column(v13, d0, d1)?][element(v9, d0)?];
                    for v14 in v9..=v3 {
                        v0[column(v13, d0, d1)?][element(v14, d0)?] = operation_6(v0[column(v13, d0, d1)?][element(v14, d0)?], v8, v0[column(v9, d0, d1)?][element(v14, d0)?])?;
                    }
                }
            }
        }
        for offset in 0i64..v4 {
            let v15 = offset + 1i64;
            for offset in ((v4).checked_add(1i64)?).checked_sub(1i64)?..v3 {
                let v16 = offset + 1i64;
                if (!operation_3(v0[column(v15, d0, d1)?][element(v16, d0)?])?) {
                    v2 = false;
                }
            }
        }
    }
    Some(v2)
}
