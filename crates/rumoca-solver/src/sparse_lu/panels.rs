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
    v0: i64,
    v1: i64,
    v2: &[i64],
    v3: &[i64],
    v4: &[i64],
    v5: &[i64],
    v6: &mut [i64],
    v7: &mut [i64],
    v8: &mut [i64],
    v9: &mut [i64],
    v10: &mut [f64],
    v11: i64,
    v12: i64,
) -> Option<(i64, i64)> {
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v5.len() != d1 { return None; }
    if v6.len() != d0 { return None; }
    if v7.len() != d0 { return None; }
    if v8.len() != d0 { return None; }
    if v9.len() != 2usize.checked_mul(d0)? { return None; }
    if v10.len() != 4usize.checked_mul(d0)? { return None; }
    let mut v18: i64;
    let mut v19: i64;
    let mut v20: i64;
    let mut v21: i64;
    let mut v22: i64;
    let mut v23: i64;
    let mut v24: i64;
    v18 = v11;
    v19 = v12;
    v21 = v0;
    v20 = 0i64;
    for offset in 0i64..((i64::try_from(d1).ok()?).checked_add(i64::try_from(d0).ok()?)?).checked_add(1i64)? {
        let v25 = offset + 1i64;
        if (v6[element(v21, d0)?] != v1) {
            v6[element(v21, d0)?] = v1;
            for offset in 0i64..4i64 {
                let v26 = offset + 1i64;
                v10[column(v21, 4usize, d0)?][element(v26, 4usize)?] = f64::from_bits(0);
            }
            v22 = v2[element(v21, d0)?];
            if (v22 == 0i64) {
                v18 = (v18).checked_add(1i64)?;
                v7[element(v18, d0)?] = v21;
            } else {
                v20 = (v20).checked_add(1i64)?;
                v9[column(v20, 2usize, d0)?][element(1i64, 2usize)?] = v21;
                v9[column(v20, 2usize, d0)?][element(2i64, 2usize)?] = v3[element(v22, d0)?];
            }
        }
        if (v20 == 0i64) {
            break;
        }
        v23 = v9[column(v20, 2usize, d0)?][element(1i64, 2usize)?];
        v24 = v9[column(v20, 2usize, d0)?][element(2i64, 2usize)?];
        if (v24 < v4[element(v2[element(v23, d0)?], d0)?]) {
            v9[column(v20, 2usize, d0)?][element(2i64, 2usize)?] = (v24).checked_add(1i64)?;
            v21 = v5[element(v24, d1)?];
        } else {
            v19 = (v19).checked_add(1i64)?;
            v8[element(v19, d0)?] = v23;
            v20 = (v20).checked_sub(1i64)?;
            if (v20 == 0i64) {
                break;
            }
            v21 = v23;
        }
    }
    Some((v18, v19))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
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
fn operation_2(
    v0: [f64; 4usize],
    v1: [f64; 4usize],
    v2: f64,
) -> Option<[f64; 4usize]> {
    let mut v3: [f64; 4usize];
    v3 = v0;
    for offset in 0i64..4i64 {
        let v4 = offset + 1i64;
        v3[element(v4, 4usize)?] = operation_1(v0[element(v4, 4usize)?], v1[element(v4, 4usize)?], v2)?;
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_3(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: i64,
    v2: i64,
    v3: &[i64],
    v4: &[f64],
    v5: i64,
    v6: i64,
) -> Option<()> {
    if v0.len() != 4usize.checked_mul(d0)? { return None; }
    if v3.len() != d1 { return None; }
    if v4.len() != d1 { return None; }
    let mut v8: [f64; 4usize];
    let mut v9: [f64; 4usize];
    let mut v10: bool;
    let mut v11: i64;
    let mut v12: i64;
    if usize::try_from(4i64).ok()? != 4usize { return None; }
    v8 = [f64::from_bits(0); 4usize];
    v10 = false;
    for offset in 0i64..4i64 {
        let v13 = offset + 1i64;
        if (v13 > v2) {
            v8[element(v13, 4usize)?] = v0[column(v1, 4usize, d0)?][element(v13, 4usize)?];
            v10 = (v10 || (v8[element(v13, 4usize)?] != f64::from_bits(0)));
        }
    }
    if v10 {
        for offset in 0i64..((v6).checked_sub(v5)?).min(i64::try_from(d1).ok()?) {
            let v14 = offset + 1i64;
            v11 = ((v5).checked_add(v14)?).checked_sub(1i64)?;
            v12 = v3[element(v11, d1)?];
            v9 = operation_2(<[f64; 4usize]>::try_from(&v0[column(v12, 4usize, d0)?]).ok()?, v8, v4[element(v11, d1)?])?;
            for offset in 0i64..4i64 {
                let v15 = offset + 1i64;
                v0[column(v12, 4usize, d0)?][element(v15, 4usize)?] = v9[element(v15, 4usize)?];
            }
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_5(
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
fn operation_6(
    d0: usize,
    v0: &[f64],
    v1: &[i64],
    v2: i64,
    v3: i64,
    v4: i64,
) -> Option<i64> {
    if v0.len() != 4usize.checked_mul(d0)? { return None; }
    if v1.len() != d0 { return None; }
    let mut v5: i64;
    let mut v6: f64;
    let mut v7: f64;
    v6 = f64::from_bits(0);
    v5 = 0i64;
    for offset in 0i64..(v2).min(i64::try_from(d0).ok()?) {
        let v8 = offset + 1i64;
        v7 = v0[column(v1[element(v8, d0)?], 4usize, d0)?][element(v4, 4usize)?];
        if (!operation_4(v7)?) {
            v5 = 0i64;
            break;
        }
        if operation_5(v7, v6, (v1[element(v8, d0)?] == v3))? {
            v6 = v7;
            v5 = v8;
        }
    }
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_7(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 / v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_8(
    (d0, d1): (usize, usize),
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
    if v6.len() != 4usize.checked_mul(d1)? { return None; }
    let mut v10: i64;
    let mut v11: bool;
    let mut v12: i64;
    let mut v13: i64;
    let mut v14: f64;
    v11 = false;
    v10 = v3;
    for offset in 0i64..((v3).checked_sub(v2)?).min(i64::try_from(d0).ok()?) {
        let v15 = offset + 1i64;
        v12 = ((v2).checked_add(v15)?).checked_sub(1i64)?;
        v13 = v0[element(v12, d0)?];
        if (v13 == v4) {
            v11 = true;
        }
        if ((v5[element(v13, d1)?] == 0i64) && (v6[column(v13, 4usize, d1)?][element(v7, 4usize)?] == f64::from_bits(0))) {
            v11 = false;
            break;
        }
    }
    if v11 {
        v10 = v2;
        for offset in 0i64..((v3).checked_sub(v2)?).min(i64::try_from(d0).ok()?) {
            let v16 = offset + 1i64;
            v12 = ((v2).checked_add(v16)?).checked_sub(1i64)?;
            v13 = v0[element(v12, d0)?];
            if (v5[element(v13, d1)?] != 0i64) {
                v14 = v1[element(v12, d0)?];
                v0[element(v12, d0)?] = v0[element(v10, d0)?];
                v1[element(v12, d0)?] = v1[element(v10, d0)?];
                v0[element(v10, d0)?] = v13;
                v1[element(v10, d0)?] = v14;
                v10 = (v10).checked_add(1i64)?;
            }
        }
    }
    Some(v10)
}

#[derive(Clone, Debug, Default)]
pub(crate) struct FactorWorkspace {
    v15: Vec<i64>,
    v16: Vec<i64>,
    v17: Vec<i64>,
    v18: Vec<i64>,
    v19: Vec<i64>,
    v20: Vec<i64>,
    v21: Vec<f64>,
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_factor(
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
) -> Option<(bool, bool)> {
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
    let mut v11: bool;
    let mut v12: bool;
    let mut v13: i64;
    let mut v14: i64;
    let mut v15 = &mut scratch.v15;
    v15.resize(d2, 0i64);
    let mut v16 = &mut scratch.v16;
    v16.resize(d2, 0i64);
    let mut v17 = &mut scratch.v17;
    v17.resize(d2, 0i64);
    let mut v18 = &mut scratch.v18;
    v18.resize(d2, 0i64);
    let mut v19 = &mut scratch.v19;
    v19.resize(d2, 0i64);
    let mut v20 = &mut scratch.v20;
    v20.resize(2usize.checked_mul(d2)?, 0i64);
    let mut v21 = &mut scratch.v21;
    v21.resize(4usize.checked_mul(d2)?, 0.0_f64);
    let mut v22: i64;
    let mut v23: i64;
    let mut v24: i64;
    let mut v25: i64;
    let mut v26: i64;
    let mut v27: i64;
    let mut v28: i64;
    let mut v29: i64;
    let mut v30: i64;
    let mut v31: i64;
    let mut v32: i64;
    let mut v33: i64;
    let mut v34: f64;
    v13 = i64::try_from(d2).ok()?;
    v14 = i64::try_from(d3).ok()?;
    if usize::try_from(v13).ok()? != d2 { return None; }
    v5.fill(0i64);
    if usize::try_from(v13).ok()? != d2 { return None; }
    v6.fill(f64::from_bits(0));
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v7.fill(1i64);
    if usize::try_from(v13).ok()? != d2 { return None; }
    v8.fill(1i64);
    if usize::try_from(v14).ok()? != d3 { return None; }
    v9.fill(0i64);
    if usize::try_from(v13).ok()? != d2 { return None; }
    v15.fill(0i64);
    if usize::try_from(v13).ok()? != d2 { return None; }
    v16.fill(0i64);
    if usize::try_from(v13).ok()? != d2 { return None; }
    v17.fill(0i64);
    if usize::try_from(v13).ok()? != d2 { return None; }
    v18.fill(0i64);
    if usize::try_from(v13).ok()? != d2 { return None; }
    v19.fill(0i64);
    if usize::try_from(2i64).ok()? != 2usize { return None; }
    if usize::try_from(v13).ok()? != d2 { return None; }
    v20.fill(0i64);
    if usize::try_from(4i64).ok()? != 4usize { return None; }
    if usize::try_from(v13).ok()? != d2 { return None; }
    v21.fill(f64::from_bits(0));
    v11 = ((v13 > 0i64) && (i64::try_from(d0).ok()? == (v13).checked_add(1i64)?));
    v12 = false;
    v29 = 1i64;
    for offset in 0i64..((v13).checked_add(3i64)?).checked_div(4i64)? {
        let v35 = offset + 1i64;
        if (!v11) {
            break;
        }
        v24 = ((4i64).checked_mul((v35).checked_sub(1i64)?)?).checked_add(1i64)?;
        v22 = 0i64;
        v23 = 0i64;
        for offset in 0i64..4i64 {
            let v36 = offset + 1i64;
            v27 = ((v24).checked_add(v36)?).checked_sub(1i64)?;
            if (v27 > v13) {
                break;
            }
            v25 = v3[element(v27, d2)?];
            for offset in 0i64..((v0[element((v25).checked_add(1i64)?, d0)?]).checked_sub(v0[element(v25, d0)?])?).min(i64::try_from(d1).ok()?) {
                let v37 = offset + 1i64;
                v28 = ((v0[element(v25, d0)?]).checked_add(v37)?).checked_sub(1i64)?;
                v26 = v1[element(v28, d1)?];
                if (v17[element(v26, d2)?] != v24) {
                    let a0 = v26;
                    let a1 = v24;
                    let a2: &[i64] = v15.as_slice();
                    let a3: &[i64] = v8;
                    let a4: &[i64] = v16.as_slice();
                    let a5: &[i64] = v9;
                    let a11 = v23;
                    let a12 = v22;
                    (v23, v22) = operation_0((d2, d3), a0, a1, a2, a3, a4, a5, v17.as_mut_slice(), v18.as_mut_slice(), v19.as_mut_slice(), v20.as_mut_slice(), v21.as_mut_slice(), a11, a12)?;
                }
                v21[column(v26, 4usize, d2)?][element(v36, 4usize)?] = v2[element(v28, d1)?];
            }
        }
        for offset in 0i64..((v22).checked_div(2i64)?).min(v13) {
            let v38 = offset + 1i64;
            v26 = v19[element(v38, d2)?];
            v19[element(v38, d2)?] = v19[element(((v22).checked_add(1i64)?).checked_sub(v38)?, d2)?];
            v19[element(((v22).checked_add(1i64)?).checked_sub(v38)?, d2)?] = v26;
        }
        for offset in 0i64..(v22).min(v13) {
            let v39 = offset + 1i64;
            v26 = v19[element(v39, d2)?];
            v32 = v15[element(v26, d2)?];
            let a1 = v26;
            let a2 = 0i64;
            let a3: &[i64] = v9;
            let a4: &[f64] = v4;
            let a5 = v8[element(v32, d2)?];
            let a6 = v7[element((v32).checked_add(1i64)?, d0)?];
            operation_3((d2, d3), v21.as_mut_slice(), a1, a2, a3, a4, a5, a6)?;
        }
        for offset in 0i64..4i64 {
            let v40 = offset + 1i64;
            v27 = ((v24).checked_add(v40)?).checked_sub(1i64)?;
            if ((v27 > v13) || (!v11)) {
                break;
            }
            for offset in 0i64..(v22).min(v13) {
                let v41 = offset + 1i64;
                v26 = v19[element(v41, d2)?];
                v34 = v21[column(v26, 4usize, d2)?][element(v40, 4usize)?];
                if (!operation_4(v34)?) {
                    v11 = false;
                    break;
                }
                if (v34 != f64::from_bits(0)) {
                    if (v29 > v14) {
                        v12 = true;
                        v11 = false;
                        break;
                    }
                    v9[element(v29, d3)?] = v26;
                    v4[element(v29, d3)?] = v34;
                    v29 = (v29).checked_add(1i64)?;
                }
            }
            v8[element(v27, d2)?] = v29;
            v31 = operation_6(d2, v21.as_slice(), v18.as_slice(), v23, v3[element(v27, d2)?], v40)?;
            if ((!v11) || (v31 == 0i64)) {
                v11 = false;
                break;
            }
            v30 = v18[element(v31, d2)?];
            v18[element(v31, d2)?] = v18[element(v23, d2)?];
            v23 = (v23).checked_sub(1i64)?;
            v5[element(v27, d2)?] = v30;
            v6[element(v27, d2)?] = v21[column(v30, 4usize, d2)?][element(v40, 4usize)?];
            for offset in 0i64..(v23).min(v13) {
                let v42 = offset + 1i64;
                v26 = v18[element(v42, d2)?];
                v34 = v21[column(v26, 4usize, d2)?][element(v40, 4usize)?];
                if (v34 != f64::from_bits(0)) {
                    if (v29 > v14) {
                        v12 = true;
                        v11 = false;
                        break;
                    }
                    v9[element(v29, d3)?] = v26;
                    v4[element(v29, d3)?] = operation_7(v34, v6[element(v27, d2)?])?;
                    v29 = (v29).checked_add(1i64)?;
                }
            }
            if (!v11) {
                break;
            }
            v15[element(v30, d2)?] = v27;
            v7[element((v27).checked_add(1i64)?, d0)?] = v29;
            v16[element(v27, d2)?] = v29;
            for offset in 0i64..((v8[element(v27, d2)?]).checked_sub(v7[element(v27, d0)?])?).min(v14) {
                let v43 = offset + 1i64;
                v32 = v15[element(v9[element(((v7[element(v27, d0)?]).checked_add(v43)?).checked_sub(1i64)?, d3)?], d2)?];
                if (v16[element(v32, d2)?] == v7[element((v32).checked_add(1i64)?, d0)?]) {
                    let a2 = v8[element(v32, d2)?];
                    let a3 = v7[element((v32).checked_add(1i64)?, d0)?];
                    let a4 = v30;
                    let a5: &[i64] = v15.as_slice();
                    let a6: &[f64] = v21.as_slice();
                    let a7 = v40;
                    v33 = operation_8((d3, d2), v9, v4, a2, a3, a4, a5, a6, a7)?;
                    v16[element(v32, d2)?] = v33;
                }
            }
            let a1 = v30;
            let a2 = v40;
            let a3: &[i64] = v9;
            let a4: &[f64] = v4;
            let a5 = v8[element(v27, d2)?];
            let a6 = v29;
            operation_3((d2, d3), v21.as_mut_slice(), a1, a2, a3, a4, a5, a6)?;
            v22 = (v22).checked_add(1i64)?;
            v19[element(v22, d2)?] = v30;
        }
    }
    Some((v11, v12))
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
    let mut v10: i64;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v11 = offset + 1i64;
        v10 = v0[element(v11, d0)?];
        for offset in 0i64..((v2[element((v11).checked_add(1i64)?, d1)?]).checked_sub(v3[element(v11, d0)?])?).min(i64::try_from(d2).ok()?) {
            let v12 = offset + 1i64;
            v8 = ((v3[element(v11, d0)?]).checked_add(v12)?).checked_sub(1i64)?;
            v9 = v4[element(v8, d2)?];
            v6[element(v9, d0)?] = operation_1(v6[element(v9, d0)?], v6[element(v10, d0)?], v5[element(v8, d2)?])?;
        }
    }
    for offset in (0i64..i64::try_from(d0).ok()?).rev() {
        let v13 = offset + 1i64;
        v10 = v0[element(v13, d0)?];
        v6[element(v10, d0)?] = operation_7(v6[element(v10, d0)?], v1[element(v13, d0)?])?;
        for offset in 0i64..((v3[element(v13, d0)?]).checked_sub(v2[element(v13, d1)?])?).min(i64::try_from(d2).ok()?) {
            let v14 = offset + 1i64;
            v8 = ((v2[element(v13, d1)?]).checked_add(v14)?).checked_sub(1i64)?;
            v9 = v4[element(v8, d2)?];
            v6[element(v9, d0)?] = operation_1(v6[element(v9, d0)?], v6[element(v10, d0)?], v5[element(v8, d2)?])?;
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
    v3 = operation_1((if v0 { f64::from_bits(4607182418800017408) } else { f64::from_bits(0) }), v1, v2)?;
    Some(v3)
}
