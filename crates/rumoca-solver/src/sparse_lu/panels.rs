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
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: i64;
    let mut v7: i64;
    v2 = true;
    v7 = 0i64;
    for offset in 0i64..(i64::try_from(d0).ok()?).checked_sub(1i64)? {
        let v8 = offset + 1i64;
        v3 = v0[element(v8, d0)?];
        v4 = v0[element((v8).checked_add(1i64)?, d0)?];
        if (v3 == v4) {
            v2 = false;
            break;
        }
        v5 = v1[element(v3, d1)?];
        v6 = v1[element((v4).checked_sub(1i64)?, d1)?];
        if ((((v5 > v8) || (v6 < v8)) || (v6 < v7)) || (((v6).checked_sub(v5)?).checked_add(1i64)? != (v4).checked_sub(v3)?)) {
            v2 = false;
            break;
        }
        v7 = v6;
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
    v0: i64,
    v1: i64,
) -> Option<i64> {
    let mut v2: i64;
    v2 = (((v0).checked_add(v1)?).checked_add((v0).min(v1))?).checked_add(1i64)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: i64,
) -> Option<bool> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    let mut v3: bool;
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: i64;
    let mut v7: i64;
    let mut v8: i64;
    v4 = (i64::try_from(d0).ok()?).checked_sub(1i64)?;
    v8 = ((v2).checked_sub(1i64)?).checked_div(6i64)?;
    v3 = (v8 > 0i64);
    v6 = 0i64;
    v7 = 0i64;
    for offset in 0i64..v4 {
        let v9 = offset + 1i64;
        if (!v3) {
            break;
        }
        for offset in ((1i64).max(v0[element(v9, d0)?])).checked_sub(1i64)?..((v0[element((v9).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v10 = offset + 1i64;
            v5 = (v1[element(v10, d1)?]).checked_sub(v9)?;
            if (((v5).checked_abs()?).min((v4).checked_sub((v5).checked_abs()?)?) > v8) {
                v3 = false;
                break;
            }
            v6 = (v6).max(v5);
            v7 = (v7).max((v5).checked_neg()?);
        }
    }
    v3 = (v3 && (operation_1(v6, v7)? > v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_3(
    v0: i64,
    v1: i64,
) -> Option<i64> {
    let mut v2: i64;
    v2 = (if ((2i64).checked_mul((v0).checked_div(2i64)?)? == v0) { ((v1).checked_add(1i64)?).checked_sub((v0).checked_div(2i64)?)? } else { ((v0).checked_div(2i64)?).checked_add(1i64)? });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &mut [i64],
    v3: &mut [i64],
    v4: &mut [i64],
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()? { return None; }
    if v4.len() != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    let mut v5: i64;
    let mut v6: i64;
    let mut v7 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v8 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v9: i64;
    let mut v10: i64;
    v6 = (i64::try_from(d0).ok()?).checked_sub(1i64)?;
    if usize::try_from((v6).checked_add(1i64)?).ok()? != d0 { return None; }
    v2.fill(0i64);
    if usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()? != usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()? { return None; }
    v3.fill(0i64);
    if usize::try_from(v6).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v4.fill(0i64);
    if usize::try_from(v6).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v7.fill(0i64);
    if usize::try_from(v6).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v8.fill(0i64);
    v5 = 0i64;
    for offset in 0i64..v6 {
        let v11 = offset + 1i64;
        for offset in ((1i64).max(v0[element(v11, d0)?])).checked_sub(1i64)?..((v0[element((v11).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v12 = offset + 1i64;
            v9 = v1[element(v12, d1)?];
            if (v9 != v11) {
                v2[element((v11).checked_add(1i64)?, d0)?] = (v2[element((v11).checked_add(1i64)?, d0)?]).checked_add(1i64)?;
                v2[element((v9).checked_add(1i64)?, d0)?] = (v2[element((v9).checked_add(1i64)?, d0)?]).checked_add(1i64)?;
            }
        }
    }
    v2[element(1i64, d0)?] = 1i64;
    for offset in 0i64..v6 {
        let v13 = offset + 1i64;
        v2[element((v13).checked_add(1i64)?, d0)?] = (v2[element((v13).checked_add(1i64)?, d0)?]).checked_add(v2[element(v13, d0)?])?;
        v7[element(v13, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v2[element(v13, d0)?];
    }
    for offset in 0i64..v6 {
        let v14 = offset + 1i64;
        for offset in ((1i64).max(v0[element(v14, d0)?])).checked_sub(1i64)?..((v0[element((v14).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v15 = offset + 1i64;
            v9 = v1[element(v15, d1)?];
            if (v9 != v14) {
                v3[element(v7[element(v14, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?], usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?)?] = v9;
                v3[element(v7[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?], usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?)?] = v14;
                v7[element(v14, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v7[element(v14, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?]).checked_add(1i64)?;
                v7[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v7[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?]).checked_add(1i64)?;
            }
        }
    }
    for offset in 0i64..v6 {
        let v16 = offset + 1i64;
        v10 = v16;
        for offset in ((1i64).max(v2[element(v16, d0)?])).checked_sub(1i64)?..((v2[element((v16).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?).ok()?) {
            let v17 = offset + 1i64;
            v9 = v3[element(v17, usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?)?];
            if (v8[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] != v16) {
                v8[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v16;
                v10 = (v10).min(v9);
                v3[element((v2[element(v16, d0)?]).checked_add(v4[element(v16, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?])?, usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?)?] = v9;
                v4[element(v16, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v4[element(v16, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?]).checked_add(1i64)?;
            }
        }
        v5 = ((v5).checked_add(v16)?).checked_sub(v10)?;
    }
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_5(
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &mut [i64],
    v3: &mut [i64],
    v4: &mut [i64],
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()? { return None; }
    if v4.len() != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    let mut v5: i64;
    let mut v6: i64;
    let mut v7 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: bool;
    v6 = (i64::try_from(d0).ok()?).checked_sub(1i64)?;
    if usize::try_from((v6).checked_add(1i64)?).ok()? != d0 { return None; }
    v2.fill(0i64);
    if usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()? != usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()? { return None; }
    v3.fill(0i64);
    if usize::try_from(v6).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v4.fill(0i64);
    if usize::try_from(v6).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v7.fill(0i64);
    v5 = 0i64;
    v12 = true;
    for offset in 0i64..v6 {
        let v13 = offset + 1i64;
        v2[element(v13, d0)?] = v0[element(v13, d0)?];
        v7[element(v13, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v0[element(v13, d0)?];
    }
    v2[element((v6).checked_add(1i64)?, d0)?] = v0[element((v6).checked_add(1i64)?, d0)?];
    for offset in 0i64..v6 {
        let v14 = offset + 1i64;
        if (!v12) {
            break;
        }
        v10 = 0i64;
        v9 = v14;
        for offset in ((1i64).max(v0[element(v14, d0)?])).checked_sub(1i64)?..((v0[element((v14).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v15 = offset + 1i64;
            v8 = v1[element(v15, d1)?];
            v11 = v7[element(v8, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?];
            if ((v8 <= v10) || (v11 >= v0[element((v8).checked_add(1i64)?, d0)?])) {
                v12 = false;
                break;
            }
            if (v1[element(v11, d1)?] != v14) {
                v12 = false;
                break;
            }
            v7[element(v8, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v11).checked_add(1i64)?;
            v10 = v8;
            if (v8 != v14) {
                v3[element((v2[element(v14, d0)?]).checked_add(v4[element(v14, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?])?, usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?)?] = v8;
                v4[element(v14, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v4[element(v14, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?]).checked_add(1i64)?;
                v9 = (v9).min(v8);
            }
        }
        v5 = ((v5).checked_add(v14)?).checked_sub(v9)?;
    }
    if (!v12) {
        let a0: &[i64] = v0;
        let a1: &[i64] = v1;
        v5 = operation_4((d0, d1), a0, a1, v2, v3, v4)?;
    }
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &[i64],
    v3: &mut [i64],
    v4: &mut [i64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d2 { return None; }
    if v3.len() != d2 { return None; }
    if v4.len() != d1 { return None; }
    let mut v5: i64;
    let mut v6 = vec![0i64; d2];
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: i64;
    v5 = i64::try_from(d2).ok()?;
    if usize::try_from(v5).ok()? != d2 { return None; }
    v3.fill(0i64);
    if usize::try_from(i64::try_from(d1).ok()?).ok()? != d1 { return None; }
    v4.fill(0i64);
    if usize::try_from(v5).ok()? != d2 { return None; }
    v6.fill(0i64);
    for offset in 0i64..v5 {
        let v11 = offset + 1i64;
        v8 = (v2[element(v11, d2)?]).checked_add(1i64)?;
        v6[element(v8, d2)?] = (v6[element(v8, d2)?]).checked_add(1i64)?;
    }
    v7 = 1i64;
    for offset in 0i64..v5 {
        let v12 = offset + 1i64;
        v8 = v6[element(v12, d2)?];
        v6[element(v12, d2)?] = v7;
        v7 = (v7).checked_add(v8)?;
    }
    for offset in 0i64..v5 {
        let v13 = offset + 1i64;
        v8 = (v2[element(v13, d2)?]).checked_add(1i64)?;
        v3[element(v6[element(v8, d2)?], d2)?] = v13;
        v6[element(v8, d2)?] = (v6[element(v8, d2)?]).checked_add(1i64)?;
    }
    for offset in 0i64..v5 {
        let v14 = offset + 1i64;
        v6[element(v14, d2)?] = v0[element(v14, d0)?];
    }
    for offset in 0i64..v5 {
        let v15 = offset + 1i64;
        v9 = v3[element(v15, d2)?];
        for offset in ((1i64).max(v0[element(v9, d0)?])).checked_sub(1i64)?..(((v0[element(v9, d0)?]).checked_add(v2[element(v9, d2)?])?).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v16 = offset + 1i64;
            v10 = v1[element(v16, d1)?];
            v4[element(v6[element(v10, d2)?], d1)?] = v9;
            v6[element(v10, d2)?] = (v6[element(v10, d2)?]).checked_add(1i64)?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_7(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &[i64],
    v3: &[i64],
    v4: &mut [i64],
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d2 { return None; }
    if v3.len() != d2 { return None; }
    if v4.len() != d2 { return None; }
    let mut v5: i64;
    let mut v6: i64;
    let mut v7 = vec![0i64; d2];
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: i64;
    v6 = i64::try_from(d2).ok()?;
    if usize::try_from(v6).ok()? != d2 { return None; }
    v7.fill(0i64);
    if usize::try_from(v6).ok()? != d2 { return None; }
    v4.fill(0i64);
    v5 = 0i64;
    v8 = v6;
    v9 = v6;
    for offset in 0i64..v6 {
        let v13 = offset + 1i64;
        v10 = v3[element(v13, d2)?];
        if (v7[element(v10, d2)?] == 0i64) {
            v4[element(v9, d2)?] = v10;
            v7[element(v10, d2)?] = v9;
            v9 = (v9).checked_sub(1i64)?;
            for offset in 0i64..v6 {
                let v14 = offset + 1i64;
                if (v8 == v9) {
                    break;
                }
                v10 = v4[element(v8, d2)?];
                v8 = (v8).checked_sub(1i64)?;
                v12 = v7[element(v10, d2)?];
                for offset in ((1i64).max(v0[element(v10, d0)?])).checked_sub(1i64)?..(((v0[element(v10, d0)?]).checked_add(v2[element(v10, d2)?])?).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
                    let v15 = offset + 1i64;
                    v11 = v1[element(v15, d1)?];
                    if (v7[element(v11, d2)?] == 0i64) {
                        v4[element(v9, d2)?] = v11;
                        v7[element(v11, d2)?] = v9;
                        v9 = (v9).checked_sub(1i64)?;
                    }
                    v12 = (v12).min(v7[element(v11, d2)?]);
                }
                v5 = ((v5).checked_add(v7[element(v10, d2)?])?).checked_sub(v12)?;
            }
        }
    }
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_8(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &[i64],
    v3: i64,
) -> Option<bool> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d2 { return None; }
    let mut v4: bool;
    let mut v5: i64;
    let mut v6: i64;
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    v5 = i64::try_from(d2).ok()?;
    v8 = 0i64;
    v9 = 0i64;
    v10 = 0i64;
    for offset in 0i64..v5 {
        let v12 = offset + 1i64;
        v6 = v12;
        v7 = v12;
        for offset in ((1i64).max(v0[element(v12, d0)?])).checked_sub(1i64)?..(((v0[element(v12, d0)?]).checked_add(v2[element(v12, d2)?])?).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v13 = offset + 1i64;
            v6 = (v6).min(v1[element(v13, d1)?]);
            v7 = (v7).max(v1[element(v13, d1)?]);
        }
        v11 = ((((2i64).checked_mul(v12)?).checked_sub(1i64)?).min((2i64).checked_mul(((v5).checked_add(1i64)?).checked_sub(v12)?)?)).checked_sub((((2i64).checked_mul(v6)?).checked_sub(1i64)?).min((2i64).checked_mul(((v5).checked_add(1i64)?).checked_sub(v7)?)?))?;
        v8 = (v8).max((v12).checked_sub(v6)?);
        v9 = (v9).max(v11);
        v10 = (v10).checked_add(v11)?;
        if (v10 > v3) {
            break;
        }
    }
    v4 = ((v10 <= v3) && (v9 < v8));
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_9(
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &mut [i64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    let mut v3: i64;
    let mut v4 = vec![0i64; d0];
    let mut v5 = vec![0i64; usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?];
    let mut v6 = vec![0i64; usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?];
    let mut v7 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v8 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: bool;
    v3 = (i64::try_from(d0).ok()?).checked_sub(1i64)?;
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v2.fill(0i64);
    let a0: &[i64] = v0;
    let a1: &[i64] = v1;
    v9 = operation_5((d0, d1), a0, a1, &mut v4, &mut v5, &mut v7)?;
    v11 = 0i64;
    for offset in 0i64..v3 {
        let v13 = offset + 1i64;
        v11 = (v11).checked_add(v7[element(v13, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?])?;
    }
    v10 = v9;
    if (v9 > (v11).checked_div(2i64)?) {
        let a0: &[i64] = v4.as_slice();
        let a1: &[i64] = v5.as_slice();
        let a2: &[i64] = v7.as_slice();
        operation_6((d0, usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?), a0, a1, a2, &mut v8, &mut v6)?;
        let a0: &[i64] = v4.as_slice();
        let a1: &[i64] = v6.as_slice();
        let a2: &[i64] = v7.as_slice();
        let a3: &[i64] = v8.as_slice();
        v10 = operation_7((d0, usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?), a0, a1, a2, a3, v2)?;
    }
    if (v10 >= v9) {
        v12 = false;
        if (v9 > (v11).checked_div(2i64)?) {
            v12 = operation_8((d0, usize::try_from((2i64).checked_mul(i64::try_from(d1).ok()?)?).ok()?, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?), v4.as_slice(), v5.as_slice(), v7.as_slice(), v9)?;
        }
        for offset in 0i64..v3 {
            let v14 = offset + 1i64;
            v2[element(v14, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (if v12 { operation_3(v14, v3)? } else { v14 });
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_reduce_profile(
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: i64,
    v3: &mut [i64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v3.len() != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    let mut v4: i64;
    v4 = (i64::try_from(d0).ok()?).checked_sub(1i64)?;
    if operation_0((d0, d1), v0, v1)? {
        if usize::try_from(v4).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
        v3.fill(0i64);
        for offset in 0i64..v4 {
            let v5 = offset + 1i64;
            v3[element(v5, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v5;
        }
    } else if operation_2((d0, d1), v0, v1, v2)? {
        if usize::try_from(v4).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
        v3.fill(0i64);
        for offset in 0i64..v4 {
            let v6 = offset + 1i64;
            v3[element(v6, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = operation_3(v6, v4)?;
        }
    } else {
        let a0: &[i64] = v0;
        let a1: &[i64] = v1;
        operation_9((d0, d1), a0, a1, v3)?;
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_band_layout(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &mut [i64],
    v3: i64,
    v5: &mut [i64],
) -> Option<(i64, i64, i64)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d2 { return None; }
    if v5.len() != d1 { return None; }
    let mut v6: i64;
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10 = vec![0i64; d2];
    let mut v11: i64;
    let mut v12: i64;
    let mut v13: bool;
    v9 = i64::try_from(d2).ok()?;
    if usize::try_from(v9).ok()? != d2 { return None; }
    v10.fill(0i64);
    if usize::try_from(i64::try_from(d1).ok()?).ok()? != d1 { return None; }
    v5.fill(0i64);
    v6 = 0i64;
    v7 = 0i64;
    v8 = 1i64;
    for offset in 0i64..v9 {
        let v14 = offset + 1i64;
        v10[element(v2[element(v14, d2)?], d2)?] = v14;
    }
    for offset in 0i64..v9 {
        let v15 = offset + 1i64;
        v11 = v2[element(v15, d2)?];
        for offset in ((1i64).max(v0[element(v11, d0)?])).checked_sub(1i64)?..((v0[element((v11).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v16 = offset + 1i64;
            v5[element(v16, d1)?] = (v10[element(v1[element(v16, d1)?], d2)?]).checked_sub(v15)?;
            v6 = (v6).max(v5[element(v16, d1)?]);
            v7 = (v7).max((v5[element(v16, d1)?]).checked_neg()?);
        }
        v8 = operation_1(v6, v7)?;
        if (v8 > v3) {
            v8 = 0i64;
            break;
        }
    }
    v13 = ((v8 > 0i64) && (v6 > v7));
    if v13 {
        v12 = v6;
        v6 = v7;
        v7 = v12;
        for offset in 0i64..(v9).checked_div(2i64)? {
            let v17 = offset + 1i64;
            v12 = v2[element(v17, d2)?];
            v2[element(v17, d2)?] = v2[element(((v9).checked_add(1i64)?).checked_sub(v17)?, d2)?];
            v2[element(((v9).checked_add(1i64)?).checked_sub(v17)?, d2)?] = v12;
        }
    }
    if (v8 > 0i64) {
        for offset in 0i64..v9 {
            let v18 = offset + 1i64;
            v11 = v2[element(v18, d2)?];
            for offset in ((1i64).max(v0[element(v11, d0)?])).checked_sub(1i64)?..((v0[element((v11).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
                let v19 = offset + 1i64;
                v5[element(v19, d1)?] = ((((((v18).checked_sub(1i64)?).checked_mul(v8)?).checked_add(v6)?).checked_add(v7)?).checked_add(1i64)?).checked_add((if v13 { (v5[element(v19, d1)?]).checked_neg()? } else { v5[element(v19, d1)?] }))?;
            }
        }
    }
    Some((v6, v7, v8))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_12(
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
fn operation_13(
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
    v2 = operation_12((usize::try_from((i64::try_from(d1).ok()?).checked_add(1i64)?).ok()?, usize::try_from((i64::try_from(d0).ok()?).checked_mul(i64::try_from(d1).ok()?)?).ok()?), v5.as_slice(), v6.as_slice())?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_14(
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
            v2 = operation_13((d0, d1), v0, v1)?;
            break;
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_15(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_16(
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
fn operation_17(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (if ((v1).abs() < f64::from_bits(4503599627370496)) { (v0 / v1) } else { (v0 * (f64::from_bits(4607182418800017408) / v1)) });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_18(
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
pub(crate) fn array_band_factor(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: i64,
    v2: i64,
    v4: &mut [i64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v4.len() != d1 { return None; }
    let mut v5: bool;
    let mut v6: i64;
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: f64;
    let mut v13: f64;
    let mut v14: f64;
    v6 = i64::try_from(d1).ok()?;
    v7 = ((v1).checked_add(v2)?).checked_add(1i64)?;
    if usize::try_from(v6).ok()? != d1 { return None; }
    v4.fill(0i64);
    v5 = ((((v6 > 0i64) && (v1 >= 0i64)) && (v2 >= 0i64)) && (i64::try_from(d0).ok()? == (v7).checked_add(v1)?));
    if v5 {
        v5 = operation_14((d0, d1), v0, v7)?;
    }
    v8 = 0i64;
    for offset in 0i64..v6 {
        let v15 = offset + 1i64;
        if (!v5) {
            break;
        }
        v9 = 0i64;
        v12 = v0[column(v15, d0, d1)?][element(v7, d0)?];
        v11 = (v1).min((v6).checked_sub(v15)?);
        v5 = operation_15(v12)?;
        for offset in 0i64..(v11).min(v6) {
            let v16 = offset + 1i64;
            v13 = v0[column(v15, d0, d1)?][element((v7).checked_add(v16)?, d0)?];
            v5 = (v5 && operation_15(v13)?);
            if operation_16(v13, v12, false)? {
                v9 = v16;
                v12 = v13;
            }
        }
        if ((!v5) || (v12 == f64::from_bits(0))) {
            v5 = false;
            break;
        }
        v4[element(v15, d1)?] = (v15).checked_add(v9)?;
        v0[column(v15, d0, d1)?][element((v7).checked_add(v9)?, d0)?] = v0[column(v15, d0, d1)?][element(v7, d0)?];
        v0[column(v15, d0, d1)?][element(v7, d0)?] = v12;
        for offset in 0i64..(v11).min(v6) {
            let v17 = offset + 1i64;
            v0[column(v15, d0, d1)?][element((v7).checked_add(v17)?, d0)?] = operation_17(v0[column(v15, d0, d1)?][element((v7).checked_add(v17)?, d0)?], v12)?;
        }
        v8 = (v8).max((v6).min(((v15).checked_add(v9)?).checked_add(v2)?));
        for offset in 0i64..((v8).checked_sub(v15)?).min(v6) {
            let v18 = offset + 1i64;
            v10 = (v7).checked_sub(v18)?;
            v14 = v0[column((v15).checked_add(v18)?, d0, d1)?][element((v10).checked_add(v9)?, d0)?];
            if (!operation_15(v14)?) {
                v5 = false;
                break;
            }
            if (v9 != 0i64) {
                v0[column((v15).checked_add(v18)?, d0, d1)?][element((v10).checked_add(v9)?, d0)?] = v0[column((v15).checked_add(v18)?, d0, d1)?][element(v10, d0)?];
                v0[column((v15).checked_add(v18)?, d0, d1)?][element(v10, d0)?] = v14;
            }
            if (v14 != f64::from_bits(0)) {
                for offset in 0i64..(v11).min(v6) {
                    let v19 = offset + 1i64;
                    v0[column((v15).checked_add(v18)?, d0, d1)?][element((v10).checked_add(v19)?, d0)?] = operation_18(v0[column((v15).checked_add(v18)?, d0, d1)?][element((v10).checked_add(v19)?, d0)?], v14, v0[column(v15, d0, d1)?][element((v7).checked_add(v19)?, d0)?])?;
                }
            }
        }
    }
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_20(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 / v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_band_solve(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: i64,
    v2: &[i64],
    v3: &[i64],
    v4: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d1 { return None; }
    if v4.len() != d1 { return None; }
    let mut v6: bool;
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: f64;
    v7 = i64::try_from(d1).ok()?;
    v8 = (i64::try_from(d0).ok()?).checked_sub(v1)?;
    v6 = true;
    for offset in 0i64..v7 {
        let v11 = offset + 1i64;
        v9 = v3[element(v2[element(v11, d1)?], d1)?];
        v10 = v4[element(v9, d1)?];
        v4[element(v9, d1)?] = v4[element(v3[element(v11, d1)?], d1)?];
        v4[element(v3[element(v11, d1)?], d1)?] = v10;
        for offset in 0i64..(v1).min((v7).checked_sub(v11)?) {
            let v12 = offset + 1i64;
            v9 = v3[element((v11).checked_add(v12)?, d1)?];
            v4[element(v9, d1)?] = operation_18(v4[element(v9, d1)?], v10, v0[column(v11, d0, d1)?][element((v8).checked_add(v12)?, d0)?])?;
        }
    }
    for offset in (0i64..v7).rev() {
        let v13 = offset + 1i64;
        v10 = operation_20(v4[element(v3[element(v13, d1)?], d1)?], v0[column(v13, d0, d1)?][element(v8, d0)?])?;
        if (!operation_15(v10)?) {
            v6 = false;
            break;
        }
        v4[element(v3[element(v13, d1)?], d1)?] = v10;
        for offset in 0i64..((v8).checked_sub(1i64)?).min((v13).checked_sub(1i64)?) {
            let v14 = offset + 1i64;
            v9 = v3[element((v13).checked_sub(v14)?, d1)?];
            v4[element(v9, d1)?] = operation_18(v4[element(v9, d1)?], v10, v0[column(v13, d0, d1)?][element((v8).checked_sub(v14)?, d0)?])?;
        }
    }
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_tridiagonal_solve(
    d0: usize,
    v0: &[f64],
    v1: &mut [f64],
) -> Option<bool> {
    if v0.len() != 4usize.checked_mul(d0)? { return None; }
    if v1.len() != d0 { return None; }
    let mut v3: bool;
    let mut v4: i64;
    let mut v5: f64;
    v4 = i64::try_from(d0).ok()?;
    v3 = true;
    for offset in 1i64..v4 {
        let v6 = offset + 1i64;
        v1[element(v6, d0)?] = operation_18(v1[element(v6, d0)?], v1[element((v6).checked_sub(1i64)?, d0)?], v0[column((v6).checked_sub(1i64)?, 4usize, d0)?][element(4i64, 4usize)?])?;
    }
    for offset in (0i64..v4).rev() {
        let v7 = offset + 1i64;
        v5 = operation_20(v1[element(v7, d0)?], v0[column(v7, 4usize, d0)?][element(3i64, 4usize)?])?;
        if (!operation_15(v5)?) {
            v3 = false;
            break;
        }
        v1[element(v7, d0)?] = v5;
        if (v7 > 1i64) {
            v1[element((v7).checked_sub(1i64)?, d0)?] = operation_18(v1[element((v7).checked_sub(1i64)?, d0)?], v5, v0[column(v7, 4usize, d0)?][element(2i64, 4usize)?])?;
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_23(
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &[f64],
) -> Option<bool> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d1 { return None; }
    let mut v3: bool;
    let mut v4 = vec![0i64; d1];
    v4.copy_from_slice(v1);
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v5 = offset + 1i64;
        if (v2[element(v5, d1)?] == f64::from_bits(0)) {
            v4[element(v5, d1)?] = 0i64;
        }
    }
    v3 = operation_12((d0, d1), v0, v4.as_slice())?;
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_24(
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &[f64],
) -> Option<bool> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d1 { return None; }
    let mut v3: bool;
    let mut v4: bool;
    v3 = true;
    for offset in 0i64..(i64::try_from(d0).ok()?).checked_sub(1i64)? {
        let v5 = offset + 1i64;
        v4 = false;
        for offset in ((1i64).max(v0[element(v5, d0)?])).checked_sub(1i64)?..((v0[element((v5).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v6 = offset + 1i64;
            if (v1[element(v6, d1)?] == v5) {
                v4 = (v2[element(v6, d1)?] != f64::from_bits(0));
                break;
            }
        }
        if (!v4) {
            v3 = operation_23((d0, d1), v0, v1, v2)?;
            break;
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_25(
    (d0, d1, d2): (usize, usize, usize),
    v0: i64,
    v1: i64,
    v2: i64,
    v3: &[i64],
    v4: &[i64],
    v5: &[i64],
    v6: &[i64],
    v7: &mut [i64],
    v8: &mut [i64],
    v9: &mut [i64],
    v10: &mut [i64],
    v11: &mut [f64],
    v12: i64,
    v13: i64,
) -> Option<(i64, i64)> {
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v5.len() != d0 { return None; }
    if v6.len() != d1 { return None; }
    if v7.len() != d0 { return None; }
    if v8.len() != d0 { return None; }
    if v9.len() != d0 { return None; }
    if v10.len() != 2usize.checked_mul(d0)? { return None; }
    if v11.len() != d2.checked_mul(d0)? { return None; }
    let mut v19: i64;
    let mut v20: i64;
    let mut v21: i64;
    let mut v22: i64;
    let mut v23: i64;
    let mut v24: i64;
    let mut v25: i64;
    v19 = v12;
    v20 = v13;
    v22 = v0;
    v21 = 0i64;
    for offset in 0i64..((i64::try_from(d1).ok()?).checked_add(i64::try_from(d0).ok()?)?).checked_add(1i64)? {
        let v26 = offset + 1i64;
        if (v7[element(v22, d0)?] != v1) {
            v7[element(v22, d0)?] = v1;
            for offset in 0i64..(v2).min(16i64) {
                let v27 = offset + 1i64;
                v11[column(v22, d2, d0)?][element(v27, d2)?] = f64::from_bits(0);
            }
            v23 = v3[element(v22, d0)?];
            if (v23 == 0i64) {
                v19 = (v19).checked_add(1i64)?;
                v8[element(v19, d0)?] = v22;
            } else {
                v21 = (v21).checked_add(1i64)?;
                v10[column(v21, 2usize, d0)?][element(1i64, 2usize)?] = v22;
                v10[column(v21, 2usize, d0)?][element(2i64, 2usize)?] = v4[element(v23, d0)?];
            }
        }
        if (v21 == 0i64) {
            break;
        }
        v24 = v10[column(v21, 2usize, d0)?][element(1i64, 2usize)?];
        v25 = v10[column(v21, 2usize, d0)?][element(2i64, 2usize)?];
        if (v25 < v5[element(v3[element(v24, d0)?], d0)?]) {
            v10[column(v21, 2usize, d0)?][element(2i64, 2usize)?] = (v25).checked_add(1i64)?;
            v22 = v6[element(v25, d1)?];
        } else {
            v20 = (v20).checked_add(1i64)?;
            v9[element(v20, d0)?] = v24;
            v21 = (v21).checked_sub(1i64)?;
            if (v21 == 0i64) {
                break;
            }
            v22 = v24;
        }
    }
    Some((v19, v20))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_26(
    (d0, d1, d2): (usize, usize, usize),
    v0: &mut [f64],
    v1: i64,
    v2: i64,
    v3: i64,
    v4: &[i64],
    v5: &[f64],
    v6: i64,
    v7: i64,
) -> Option<()> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v4.len() != d2 { return None; }
    if v5.len() != d2 { return None; }
    let mut v9: [f64; 16usize];
    let mut v10: bool;
    let mut v11: i64;
    if usize::try_from(16i64).ok()? != 16usize { return None; }
    v9 = [f64::from_bits(0); 16usize];
    v10 = false;
    for offset in 0i64..(v2).min(16i64) {
        let v12 = offset + 1i64;
        if (v12 > v3) {
            v9[element(v12, 16usize)?] = v0[column(v1, d0, d1)?][element(v12, d0)?];
            v10 = (v10 || (v9[element(v12, 16usize)?] != f64::from_bits(0)));
        }
    }
    if (v10 && (v2 == 4i64)) {
        for offset in ((1i64).max(v6)).checked_sub(1i64)?..((v7).checked_sub(1i64)?).min(i64::try_from(d2).ok()?) {
            let v13 = offset + 1i64;
            v11 = v4[element(v13, d2)?];
            for offset in 0i64..4i64 {
                let v14 = offset + 1i64;
                v0[column(v11, d0, d1)?][element(v14, d0)?] = operation_18(v0[column(v11, d0, d1)?][element(v14, d0)?], v9[element(v14, 16usize)?], v5[element(v13, d2)?])?;
            }
        }
    } else if (v10 && (i64::try_from(d0).ok()? == 16i64)) {
        for offset in ((1i64).max(v6)).checked_sub(1i64)?..((v7).checked_sub(1i64)?).min(i64::try_from(d2).ok()?) {
            let v15 = offset + 1i64;
            v11 = v4[element(v15, d2)?];
            for offset in 0i64..16i64 {
                let v16 = offset + 1i64;
                v0[column(v11, d0, d1)?][element(v16, d0)?] = operation_18(v0[column(v11, d0, d1)?][element(v16, d0)?], v9[element(v16, 16usize)?], v5[element(v15, d2)?])?;
            }
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_27(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[i64],
    v2: i64,
    v3: i64,
    v4: i64,
) -> Option<i64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    let mut v5: i64;
    let mut v6: f64;
    let mut v7: f64;
    v6 = f64::from_bits(0);
    v5 = 0i64;
    for offset in 0i64..(v2).min(i64::try_from(d1).ok()?) {
        let v8 = offset + 1i64;
        v7 = v0[column(v1[element(v8, d1)?], d0, d1)?][element(v4, d0)?];
        if (!operation_15(v7)?) {
            v5 = 0i64;
            break;
        }
        if operation_16(v7, v6, (v1[element(v8, d1)?] == v3))? {
            v6 = v7;
            v5 = v8;
        }
    }
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_28(
    (d0, d1, d2): (usize, usize, usize),
    v0: &mut [i64],
    v1: &mut [f64],
    v2: i64,
    v3: i64,
    v4: i64,
    v5: &[i64],
    v6: &[f64],
    v7: i64,
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v5.len() != d1 { return None; }
    if v6.len() != d2.checked_mul(d1)? { return None; }
    let mut v10: i64;
    let mut v11: bool;
    let mut v12: i64;
    let mut v13: f64;
    v11 = false;
    v10 = v3;
    for offset in ((1i64).max(v2)).checked_sub(1i64)?..((v3).checked_sub(1i64)?).min(i64::try_from(d0).ok()?) {
        let v14 = offset + 1i64;
        v12 = v0[element(v14, d0)?];
        if (v12 == v4) {
            v11 = true;
        }
        if ((v5[element(v12, d1)?] == 0i64) && (v6[column(v12, d2, d1)?][element(v7, d2)?] == f64::from_bits(0))) {
            v11 = false;
            break;
        }
    }
    if v11 {
        v10 = v2;
        for offset in ((1i64).max(v2)).checked_sub(1i64)?..((v3).checked_sub(1i64)?).min(i64::try_from(d0).ok()?) {
            let v15 = offset + 1i64;
            v12 = v0[element(v15, d0)?];
            if (v5[element(v12, d1)?] != 0i64) {
                v13 = v1[element(v15, d0)?];
                v0[element(v15, d0)?] = v0[element(v10, d0)?];
                v1[element(v15, d0)?] = v1[element(v10, d0)?];
                v0[element(v10, d0)?] = v12;
                v1[element(v10, d0)?] = v13;
                v10 = (v10).checked_add(1i64)?;
            }
        }
    }
    Some(v10)
}

#[derive(Clone, Debug, Default)]
pub(crate) struct FactorWorkspace {
    v26: Vec<i64>,
    v27: Vec<i64>,
    v28: Vec<i64>,
    v29: Vec<i64>,
    v30: Vec<f64>,
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_advance(
    (d0, d1, d2, d3): (usize, usize, usize, usize),
    scratch: &mut FactorWorkspace,
    v0: &[i64],
    v1: &[i64],
    v2: &[f64],
    v3: &[i64],
    v4: &mut [f64],
    v5: &mut [i64],
    v6: &mut [f64],
    v7: &mut [i64],
    v8: &mut [i64],
    v9: &mut [i64],
    v10: &mut [i64],
    v11: &mut [i64],
    v12: i64,
    v13: bool,
) -> Option<(bool, i64)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d2 { return None; }
    if v4.len() != d3 { return None; }
    if v5.len() != d2 { return None; }
    if v6.len() != d2 { return None; }
    if v7.len() != d0 { return None; }
    if v8.len() != d2 { return None; }
    if v9.len() != d3 { return None; }
    if v10.len() != d2 { return None; }
    if v11.len() != d2 { return None; }
    let mut v22: bool;
    let mut v23: i64;
    let mut v24: i64;
    let mut v25: i64;
    let mut v26 = &mut scratch.v26;
    v26.resize(d2, 0i64);
    let mut v27 = &mut scratch.v27;
    v27.resize(d2, 0i64);
    let mut v28 = &mut scratch.v28;
    v28.resize(d2, 0i64);
    let mut v29 = &mut scratch.v29;
    v29.resize(2usize.checked_mul(d2)?, 0i64);
    let mut v30 = &mut scratch.v30;
    v30.resize(usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?.checked_mul(d2)?, 0.0_f64);
    let mut v31: i64;
    let mut v32: i64;
    let mut v33: i64;
    let mut v34: i64;
    let mut v35: i64;
    let mut v36: i64;
    let mut v37: i64;
    let mut v38: i64;
    let mut v39: i64;
    let mut v40: i64;
    let mut v41: i64;
    let mut v42: i64;
    let mut v43: f64;
    v24 = i64::try_from(d2).ok()?;
    v25 = i64::try_from(d3).ok()?;
    if usize::try_from(v24).ok()? != d2 { return None; }
    v26.fill(0i64);
    if usize::try_from(v24).ok()? != d2 { return None; }
    v27.fill(0i64);
    if usize::try_from(v24).ok()? != d2 { return None; }
    v28.fill(0i64);
    if usize::try_from(2i64).ok()? != 2usize { return None; }
    if usize::try_from(v24).ok()? != d2 { return None; }
    v29.fill(0i64);
    if usize::try_from(i64::try_from(usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?).ok()?).ok()? != usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()? { return None; }
    if usize::try_from(v24).ok()? != d2 { return None; }
    v30.fill(f64::from_bits(0));
    v22 = ((((v24 > 0i64) && (i64::try_from(d0).ok()? == (v24).checked_add(1i64)?)) && (v12 >= 1i64)) && (v12 <= v24));
    v23 = 0i64;
    v38 = 1i64;
    if v22 {
        if (v12 == 1i64) {
            v22 = operation_24((d0, d1), v0, v1, v2)?;
            if usize::try_from(v24).ok()? != d2 { return None; }
            v10.fill(0i64);
            v7[element(1i64, d0)?] = 1i64;
        } else {
            v38 = v7[element(v12, d0)?];
        }
    }
    v33 = v12;
    for offset in 0i64..((v24).checked_add(3i64)?).checked_div(4i64)? {
        let v44 = offset + 1i64;
        if ((!v22) || (v33 > v24)) {
            break;
        }
        v34 = (if (v38 > ((16i64).checked_mul(v24)?).checked_add(1i64)?) { 16i64 } else { 4i64 });
        v31 = 0i64;
        v32 = 0i64;
        for offset in 0i64..(v34).min(16i64) {
            let v45 = offset + 1i64;
            v37 = ((v33).checked_add(v45)?).checked_sub(1i64)?;
            if (v37 > v24) {
                break;
            }
            v35 = v3[element(v37, d2)?];
            for offset in ((1i64).max(v0[element(v35, d0)?])).checked_sub(1i64)?..((v0[element((v35).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
                let v46 = offset + 1i64;
                v36 = v1[element(v46, d1)?];
                if (v26[element(v36, d2)?] != v33) {
                    let a0 = v36;
                    let a1 = v33;
                    let a2 = v34;
                    let a3: &[i64] = v10;
                    let a4: &[i64] = v8;
                    let a5: &[i64] = v11;
                    let a6: &[i64] = v9;
                    let a12 = v32;
                    let a13 = v31;
                    (v32, v31) = operation_25((d2, d3, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?), a0, a1, a2, a3, a4, a5, a6, v26.as_mut_slice(), v27.as_mut_slice(), v28.as_mut_slice(), v29.as_mut_slice(), v30.as_mut_slice(), a12, a13)?;
                }
                v30[column(v36, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?, d2)?][element(v45, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?)?] = v2[element(v46, d1)?];
            }
        }
        if (v13 && (((v34).min(((v24).checked_sub(v33)?).checked_add(1i64)?)).checked_mul(((v31).checked_add(v32)?).checked_sub(1i64)?)? > ((v25).checked_sub(v38)?).checked_add(1i64)?)) {
            v23 = v33;
            v22 = false;
            break;
        }
        for offset in 0i64..((v31).checked_div(2i64)?).min(v24) {
            let v47 = offset + 1i64;
            v36 = v28[element(v47, d2)?];
            v28[element(v47, d2)?] = v28[element(((v31).checked_add(1i64)?).checked_sub(v47)?, d2)?];
            v28[element(((v31).checked_add(1i64)?).checked_sub(v47)?, d2)?] = v36;
        }
        for offset in 0i64..(v31).min(v24) {
            let v48 = offset + 1i64;
            v36 = v28[element(v48, d2)?];
            v41 = v10[element(v36, d2)?];
            if (v7[element((v41).checked_add(1i64)?, d0)?] > v8[element(v41, d2)?]) {
                let a1 = v36;
                let a2 = v34;
                let a3 = 0i64;
                let a4: &[i64] = v9;
                let a5: &[f64] = v4;
                let a6 = v8[element(v41, d2)?];
                let a7 = v7[element((v41).checked_add(1i64)?, d0)?];
                operation_26((usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?, d2, d3), v30.as_mut_slice(), a1, a2, a3, a4, a5, a6, a7)?;
            }
        }
        for offset in 0i64..(v34).min(16i64) {
            let v49 = offset + 1i64;
            v37 = ((v33).checked_add(v49)?).checked_sub(1i64)?;
            if ((v37 > v24) || (!v22)) {
                break;
            }
            for offset in 0i64..(v31).min(v24) {
                let v50 = offset + 1i64;
                v36 = v28[element(v50, d2)?];
                v43 = v30[column(v36, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?, d2)?][element(v49, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?)?];
                if (!operation_15(v43)?) {
                    v22 = false;
                    break;
                }
                if (v43 != f64::from_bits(0)) {
                    if (v38 > v25) {
                        v23 = 1i64;
                        v22 = false;
                        break;
                    }
                    v9[element(v38, d3)?] = v36;
                    v4[element(v38, d3)?] = v43;
                    v38 = (v38).checked_add(1i64)?;
                }
            }
            v8[element(v37, d2)?] = v38;
            v40 = operation_27((usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?, d2), v30.as_slice(), v27.as_slice(), v32, v3[element(v37, d2)?], v49)?;
            if ((!v22) || (v40 == 0i64)) {
                v22 = false;
                break;
            }
            v39 = v27[element(v40, d2)?];
            v27[element(v40, d2)?] = v27[element(v32, d2)?];
            v32 = (v32).checked_sub(1i64)?;
            v5[element(v37, d2)?] = v39;
            v6[element(v37, d2)?] = v30[column(v39, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?, d2)?][element(v49, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?)?];
            for offset in 0i64..(v32).min(v24) {
                let v51 = offset + 1i64;
                v36 = v27[element(v51, d2)?];
                v43 = v30[column(v36, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?, d2)?][element(v49, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?)?];
                if (v43 != f64::from_bits(0)) {
                    if (v38 > v25) {
                        v23 = 1i64;
                        v22 = false;
                        break;
                    }
                    v9[element(v38, d3)?] = v36;
                    v4[element(v38, d3)?] = operation_20(v43, v6[element(v37, d2)?])?;
                    v38 = (v38).checked_add(1i64)?;
                }
            }
            if (!v22) {
                break;
            }
            v10[element(v39, d2)?] = v37;
            v7[element((v37).checked_add(1i64)?, d0)?] = v38;
            v11[element(v37, d2)?] = v38;
            for offset in ((1i64).max(v7[element(v37, d0)?])).checked_sub(1i64)?..((v8[element(v37, d2)?]).checked_sub(1i64)?).min(v25) {
                let v52 = offset + 1i64;
                v41 = v10[element(v9[element(v52, d3)?], d2)?];
                if (v11[element(v41, d2)?] == v7[element((v41).checked_add(1i64)?, d0)?]) {
                    let a2 = v8[element(v41, d2)?];
                    let a3 = v7[element((v41).checked_add(1i64)?, d0)?];
                    let a4 = v39;
                    let a5: &[i64] = v10;
                    let a6: &[f64] = v30.as_slice();
                    let a7 = v49;
                    v42 = operation_28((d3, d2, usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?), v9, v4, a2, a3, a4, a5, a6, a7)?;
                    v11[element(v41, d2)?] = v42;
                }
            }
            if (((v38 > v8[element(v37, d2)?]) && (v37 < v24)) && (v49 < v34)) {
                let a1 = v39;
                let a2 = v34;
                let a3 = v49;
                let a4: &[i64] = v9;
                let a5: &[f64] = v4;
                let a6 = v8[element(v37, d2)?];
                let a7 = v38;
                operation_26((usize::try_from((4i64).checked_add((12i64).checked_mul((1i64).min((i64::try_from(d3).ok()?).checked_div(((16i64).checked_mul(i64::try_from(d2).ok()?)?).checked_add(1i64)?)?))?)?).ok()?, d2, d3), v30.as_mut_slice(), a1, a2, a3, a4, a5, a6, a7)?;
            }
            v31 = (v31).checked_add(1i64)?;
            v28[element(v31, d2)?] = v39;
        }
        v33 = (v33).checked_add(v34)?;
    }
    Some((v22, v23))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_substitute(
    (d0, d1, d2): (usize, usize, usize),
    v0: &[i64],
    v1: &[f64],
    v2: &[i64],
    v3: &[i64],
    v4: &[i64],
    v5: &[f64],
    v6: &mut [f64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d2 { return None; }
    if v5.len() != d2 { return None; }
    if v6.len() != d0 { return None; }
    let mut v8: i64;
    let mut v9: i64;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v10 = offset + 1i64;
        v9 = v0[element(v10, d0)?];
        for offset in ((1i64).max(v3[element(v10, d0)?])).checked_sub(1i64)?..((v2[element((v10).checked_add(1i64)?, d1)?]).checked_sub(1i64)?).min(i64::try_from(d2).ok()?) {
            let v11 = offset + 1i64;
            v8 = v4[element(v11, d2)?];
            v6[element(v8, d0)?] = operation_18(v6[element(v8, d0)?], v6[element(v9, d0)?], v5[element(v11, d2)?])?;
        }
    }
    for offset in (0i64..i64::try_from(d0).ok()?).rev() {
        let v12 = offset + 1i64;
        v9 = v0[element(v12, d0)?];
        v6[element(v9, d0)?] = operation_20(v6[element(v9, d0)?], v1[element(v12, d0)?])?;
        for offset in ((1i64).max(v2[element(v12, d1)?])).checked_sub(1i64)?..((v3[element(v12, d0)?]).checked_sub(1i64)?).min(i64::try_from(d2).ok()?) {
            let v13 = offset + 1i64;
            v8 = v4[element(v13, d2)?];
            v6[element(v8, d0)?] = operation_18(v6[element(v8, d0)?], v6[element(v9, d0)?], v5[element(v13, d2)?])?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_shifted_entry(
    v0: bool,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = operation_18((if v0 { f64::from_bits(4607182418800017408) } else { f64::from_bits(0) }), v1, v2)?;
    Some(v3)
}
