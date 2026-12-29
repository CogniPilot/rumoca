// Generated from Rumoca.LinearAlgebra by numerics_codegen.

use rumoca_core::real_math::PortableReal;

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
pub(crate) fn array_accumulate(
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
fn operation_2(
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
fn operation_3(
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
    v2 = operation_2((usize::try_from((i64::try_from(d1).ok()?).checked_add(1i64)?).ok()?, usize::try_from((i64::try_from(d0).ok()?).checked_mul(i64::try_from(d1).ok()?)?).ok()?), v5.as_slice(), v6.as_slice())?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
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
            v2 = operation_3((d0, d1), v0, v1)?;
            break;
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_5(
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
fn operation_7(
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
    let mut v9: f64;
    v4 = i64::try_from(d0).ok()?;
    if usize::try_from(v4).ok()? != d0 { return None; }
    v2.fill(0i64);
    v3 = operation_4((d0, d0), v0, 0i64)?;
    for offset in 0i64..v4 {
        let v10 = offset + 1i64;
        if (!v3) {
            break;
        }
        v5 = v10;
        v6 = v0[column(v10, d0, d0)?][element(v10, d0)?];
        v3 = operation_5(v6)?;
        for offset in ((v10).checked_add(1i64)?).checked_sub(1i64)?..v4 {
            let v11 = offset + 1i64;
            v7 = v0[column(v10, d0, d0)?][element(v11, d0)?];
            v3 = (v3 && operation_5(v7)?);
            if array_prefer_pivot(v7, v6, false)? {
                v5 = v11;
                v6 = v7;
            }
        }
        if ((!v3) || (v6 == f64::from_bits(0))) {
            v3 = false;
            break;
        }
        v2[element(v10, d0)?] = v5;
        if (v5 != v10) {
            for offset in 0i64..v4 {
                let v12 = offset + 1i64;
                v8 = v0[column(v12, d0, d0)?][element(v10, d0)?];
                v0[column(v12, d0, d0)?][element(v10, d0)?] = v0[column(v12, d0, d0)?][element(v5, d0)?];
                v0[column(v12, d0, d0)?][element(v5, d0)?] = v8;
            }
        }
        for offset in ((v10).checked_add(1i64)?).checked_sub(1i64)?..v4 {
            let v13 = offset + 1i64;
            v0[column(v10, d0, d0)?][element(v13, d0)?] = operation_7(v0[column(v10, d0, d0)?][element(v13, d0)?], v6)?;
        }
        for offset in ((v10).checked_add(1i64)?).checked_sub(1i64)?..v4 {
            let v14 = offset + 1i64;
            v9 = v0[column(v14, d0, d0)?][element(v10, d0)?];
            if (!operation_5(v9)?) {
                v3 = false;
                break;
            }
            if (v9 != f64::from_bits(0)) {
                for offset in ((v10).checked_add(1i64)?).checked_sub(1i64)?..v4 {
                    let v15 = offset + 1i64;
                    v0[column(v14, d0, d0)?][element(v15, d0)?] = array_eliminate(v0[column(v14, d0, d0)?][element(v15, d0)?], v9, v0[column(v10, d0, d0)?][element(v15, d0)?])?;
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
    for offset in 0i64..v4 {
        let v6 = offset + 1i64;
        v5 = v2[element(v6, d0)?];
        v2[element(v6, d0)?] = v2[element(v1[element(v6, d0)?], d0)?];
        v2[element(v1[element(v6, d0)?], d0)?] = v5;
    }
    for offset in 0i64..v4 {
        let v7 = offset + 1i64;
        v5 = v2[element(v7, d0)?];
        for offset in ((v7).checked_add(1i64)?).checked_sub(1i64)?..v4 {
            let v8 = offset + 1i64;
            v2[element(v8, d0)?] = array_eliminate(v2[element(v8, d0)?], v5, v0[column(v7, d0, d0)?][element(v8, d0)?])?;
        }
    }
    for offset in (0i64..v4).rev() {
        let v9 = offset + 1i64;
        v5 = array_normalize(v2[element(v9, d0)?], v0[column(v9, d0, d0)?][element(v9, d0)?])?;
        v2[element(v9, d0)?] = v5;
        for offset in 0i64..(v9).checked_sub(1i64)? {
            let v10 = offset + 1i64;
            v2[element(v10, d0)?] = array_eliminate(v2[element(v10, d0)?], v5, v0[column(v9, d0, d0)?][element(v10, d0)?])?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_12(
    v0: [f64; 8usize],
    v1: [f64; 8usize],
    v2: [f64; 8usize],
) -> Option<[f64; 8usize]> {
    let mut v3: [f64; 8usize];
    v3 = v0;
    for offset in 0i64..8i64 {
        let v4 = offset + 1i64;
        v3[element(v4, 8usize)?] = array_accumulate(v3[element(v4, 8usize)?], v1[element(v4, 8usize)?], v2[element(v4, 8usize)?])?;
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_13(
    v0: [f64; 8usize],
) -> Option<f64> {
    let mut v1: f64;
    v1 = f64::from_bits(0);
    for offset in 0i64..4i64 {
        let v2 = offset + 1i64;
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
        for offset in 0i64..v6 {
            let v7 = offset + 1i64;
            v5 = ((v2).checked_sub(1i64)?).checked_add(((v7).checked_sub(1i64)?).checked_mul(8i64)?)?;
            v4 = operation_12(v4, <[f64; 8usize]>::try_from(v0.get(usize::try_from((v5).checked_add(1i64)?).ok()?.checked_sub(1)?..usize::try_from((v5).checked_add(8i64)?).ok()?)?).ok()?, <[f64; 8usize]>::try_from(v1.get(usize::try_from((v5).checked_add(1i64)?).ok()?.checked_sub(1)?..usize::try_from((v5).checked_add(8i64)?).ok()?)?).ok()?)?;
        }
        v3 = operation_13(v4)?;
        for v8 in (v2).checked_add((v6).checked_mul(8i64)?)?..=i64::try_from(d0).ok()? {
            v3 = array_accumulate(v3, v0[element(v8, d0)?], v1[element(v8, d0)?])?;
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_ordered_dot(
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
        v2 = array_accumulate(v2, v0[element(v3, d0)?], v1[element(v3, d0)?])?;
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_add_entry(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 + v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_difference(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 - v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_consistent_row(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<bool> {
    let mut v3: bool;
    v3 = (((operation_5(v0)? && operation_5(v1)?) && (v1 >= f64::from_bits(0))) && ((v0 == f64::from_bits(0)) || ((v1 > f64::from_bits(0)) && ((v0).abs() <= (v2 * v1)))));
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
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v3 = offset + 1i64;
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v4 = offset + 1i64;
            v2[element(v4, d0)?] = array_accumulate(v2[element(v4, d0)?], v0[column(v3, d0, d1)?][element(v4, d0)?], v1[element(v3, d1)?])?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_21(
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
        v3 = v0[column(v1, d0, d1)?][element(v1, d0)?];
        for v4 in v1..=i64::try_from(d1).ok()? {
            for v5 in v1..=i64::try_from(d0).ok()? {
                if array_prefer_pivot(v0[column(v4, d0, d1)?][element(v5, d0)?], v3, false)? {
                    v3 = v0[column(v4, d0, d1)?][element(v5, d0)?];
                    v2 = v4;
                }
            }
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_22(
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
fn operation_23(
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
fn operation_24(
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
    for offset in 0i64..(v3).min(v4) {
        let v10 = offset + 1i64;
        v5 = operation_21((d0, d1), v0, v10)?;
        if (v5 != v10) {
            for offset in 0i64..v3 {
                let v11 = offset + 1i64;
                v6 = v0[column(v10, d0, d1)?][element(v11, d0)?];
                v0[column(v10, d0, d1)?][element(v11, d0)?] = v0[column(v5, d0, d1)?][element(v11, d0)?];
                v0[column(v5, d0, d1)?][element(v11, d0)?] = v6;
            }
        }
        v7 = operation_22(v0[column(v10, d0, d1)?][element(v10, d0)?], array_dot_from(d0, &v0[column(v10, d0, d1)?], &v0[column(v10, d0, d1)?], v10)?)?;
        v1[element(v10, d0.min(d1))?] = (v7[element(1i64, 2usize)?]).abs();
        if (v7[element(2i64, 2usize)?] != f64::from_bits(0)) {
            v0[column(v10, d0, d1)?][element(v10, d0)?] = array_accumulate(v0[column(v10, d0, d1)?][element(v10, d0)?], f64::from_bits(4607182418800017408), v7[element(1i64, 2usize)?])?;
            for v12 in v10..=v3 {
                v0[column(v10, d0, d1)?][element(v12, d0)?] = array_normalize(v0[column(v10, d0, d1)?][element(v12, d0)?], v7[element(2i64, 2usize)?])?;
            }
            v8 = array_norm_from(d0, &v0[column(v10, d0, d1)?], v10)?;
            for v13 in v10..=v3 {
                v0[column(v10, d0, d1)?][element(v13, d0)?] = array_normalize(v0[column(v10, d0, d1)?][element(v13, d0)?], v8)?;
            }
            for offset in ((v10).checked_add(1i64)?).checked_sub(1i64)?..v4 {
                let v14 = offset + 1i64;
                v9 = operation_23(v7[element(1i64, 2usize)?], array_dot_from(d0, &v0[column(v10, d0, d1)?], &v0[column(v14, d0, d1)?], v10)?)?;
                for v15 in v10..=v3 {
                    v0[column(v14, d0, d1)?][element(v15, d0)?] = operation_24(v0[column(v14, d0, d1)?][element(v15, d0)?], v0[column(v10, d0, d1)?][element(v15, d0)?], v9)?;
                }
            }
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_26(
    (d0, d1): (usize, usize),
    v0: &[f64],
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v1: f64;
    v1 = f64::from_bits(0);
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v2 = offset + 1i64;
        v1 = rumoca_real_max(v1, array_norm_from(d0, &v0[column(v2, d0, d1)?], 1i64)?);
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
fn operation_28(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: i64,
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v2: f64;
    v2 = f64::from_bits(0);
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v3 = offset + 1i64;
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
    v2 = operation_26((d0, d1), v0)?;
    v1 = false;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v3 = offset + 1i64;
        if array_low_line(operation_28((d0, d1), v0, v3)?, v2)? {
            v1 = true;
            break;
        }
    }
    if (!v1) {
        for offset in 0i64..i64::try_from(d1).ok()? {
            let v4 = offset + 1i64;
            if array_low_line(array_norm_from(d0, &v0[column(v4, d0, d1)?], 1i64)?, v2)? {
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
    v5 = (f64::from_bits(4611686018427387904)).portable_powf(rumoca_real_min(f64::from_bits(4652209618980700160), (((v4).portable_ln() / (f64::from_bits(4611686018427387904)).portable_ln())).floor()));
    v6 = (if (v5 > v4) { (v5 / f64::from_bits(4611686018427387904)) } else { (if ((f64::from_bits(4611686018427387904) * v5) <= v4) { (f64::from_bits(4611686018427387904) * v5) } else { v5 }) });
    v3 = (if (v2 || (v6 == v4)) { v6 } else { (f64::from_bits(4611686018427387904) * v6) });
    Some(v3)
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
    for offset in 0i64..v8 {
        let v12 = offset + 1i64;
        for offset in 0i64..v7 {
            let v13 = offset + 1i64;
            v1[column(v12, d0, d1)?][element(v13, d0)?] = array_normalize(v1[column(v12, d0, d1)?][element(v13, d0)?], v2)?;
        }
    }
    v9 = operation_26((d0, d1), v0)?;
    for offset in 0i64..v7 {
        let v14 = offset + 1i64;
        v10 = operation_28((d0, d1), v0, v14)?;
        v11 = rumoca_real_max(v10, operation_28((d0, d1), v1, v14)?);
        if (array_low_line(v10, v9)? && (v11 < v9)) {
            v3[element(v14, d0)?] = array_line_scale(v11, v9, true)?;
            v6 = (v6 || (v3[element(v14, d0)?] != f64::from_bits(4607182418800017408)));
            for offset in 0i64..v8 {
                let v15 = offset + 1i64;
                v1[column(v15, d0, d1)?][element(v14, d0)?] = array_scale_entry(v1[column(v15, d0, d1)?][element(v14, d0)?], v3[element(v14, d0)?])?;
            }
        }
    }
    for offset in 0i64..v8 {
        let v16 = offset + 1i64;
        v4[element(v16, d1)?] = array_norm_from(d0, &v1[column(v16, d0, d1)?], 1i64)?;
        for offset in 0i64..v7 {
            let v17 = offset + 1i64;
            v1[column(v16, d0, d1)?][element(v17, d0)?] = array_scale_entry(v0[column(v16, d0, d1)?][element(v17, d0)?], v3[element(v17, d0)?])?;
        }
    }
    v9 = operation_26((d0, d1), v1)?;
    for offset in 0i64..v8 {
        let v18 = offset + 1i64;
        v10 = array_norm_from(d0, &v1[column(v18, d0, d1)?], 1i64)?;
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
fn operation_32(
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
fn operation_33(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: &mut [bool],
    v2: i64,
    v3: i64,
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    let mut v6: bool;
    let mut v7: f64;
    v6 = false;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v8 = offset + 1i64;
        if (v1[column(v3, d0, d1)?][element(v8, d0)?] && v1[column(v2, d0, d1)?][element(v8, d0)?]) {
            v6 = true;
            break;
        }
    }
    if v6 {
        v7 = array_dot_from(d0, &v0[column(v2, d0, d1)?], &v0[column(v3, d0, d1)?], 1i64)?;
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v9 = offset + 1i64;
            v0[column(v3, d0, d1)?][element(v9, d0)?] = array_eliminate(v0[column(v3, d0, d1)?][element(v9, d0)?], v7, v0[column(v2, d0, d1)?][element(v9, d0)?])?;
            v1[column(v3, d0, d1)?][element(v9, d0)?] = (v1[column(v3, d0, d1)?][element(v9, d0)?] || v1[column(v2, d0, d1)?][element(v9, d0)?]);
        }
    }
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_34(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: &mut [bool],
    v2: &[i64],
    v3: i64,
    v4: i64,
) -> Option<()> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    if v2.len() != d1 { return None; }
    for offset in 0i64..2i64 {
        let v7 = offset + 1i64;
        for offset in 0i64..(v3).min(i64::try_from(d1).ok()?) {
            let v8 = offset + 1i64;
            let a2 = v2[element(v8, d1)?];
            let a3 = v4;
            _ = operation_33((d0, d1), v0, v1, a2, a3)?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_35(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: &mut [bool],
    v2: &[i64],
    v3: i64,
    v4: i64,
    v5: f64,
) -> Option<(bool, bool)> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    if v2.len() != d1 { return None; }
    let mut v8: bool;
    let mut v9: bool;
    let mut v10: f64;
    let a2: &[i64] = v2;
    let a3 = v3;
    let a4 = v4;
    operation_34((d0, d1), v0, v1, a2, a3, a4)?;
    v10 = array_norm_from(d0, &v0[column(v4, d0, d1)?], 1i64)?;
    v8 = operation_5(v10)?;
    v9 = (v8 && (v10 > v5));
    if v9 {
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v11 = offset + 1i64;
            v0[column(v4, d0, d1)?][element(v11, d0)?] = array_normalize(v0[column(v4, d0, d1)?][element(v11, d0)?], v10)?;
        }
    }
    Some((v8, v9))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_36(
    d0: usize,
    v0: &[i64],
    v1: i64,
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    let mut v2: i64;
    v2 = 0i64;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v3 = offset + 1i64;
        if ((v0[element(v3, d0)?] > v1) && ((v2 == 0i64) || (v0[element(v3, d0)?] < v2))) {
            v2 = v0[element(v3, d0)?];
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_37(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (v0 * (f64::from_bits(4607182418800017408) - f64::from_bits(4517329193108106637)));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_38(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: &[bool],
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    let mut v3: i64;
    let mut v4: f64;
    let mut v5: f64;
    v4 = f64::from_bits(0);
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v6 = offset + 1i64;
        if (v2[element(v6, d0)?] && (v0[element(v6, d0)?] > v1[element(v6, d0)?])) {
            v4 = rumoca_real_max(v4, v0[element(v6, d0)?]);
        }
    }
    v5 = operation_37(v4)?;
    v3 = 0i64;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        if ((v2[element(v7, d0)?] && (v0[element(v7, d0)?] > v1[element(v7, d0)?])) && (v0[element(v7, d0)?] >= v5)) {
            v3 = v7;
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_39(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: &mut [bool],
    v2: &mut [i64],
    v3: &[f64],
    v4: &[i64],
    v5: i64,
) -> Option<(bool, i64)> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d1 { return None; }
    if v4.len() != d1 { return None; }
    let mut v9: bool;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: i64;
    let mut v13: bool;
    let mut v14: bool;
    let mut v15 = vec![false; d1];
    let mut v16 = vec![0.0_f64; d1];
    v11 = i64::try_from(d1).ok()?;
    v9 = true;
    v10 = 0i64;
    if usize::try_from(v11).ok()? != d1 { return None; }
    v16.fill(f64::from_bits(0));
    if usize::try_from(v11).ok()? != d1 { return None; }
    v15.fill(false);
    for offset in 0i64..v11 {
        let v17 = offset + 1i64;
        v15[element(v17, d1)?] = (v4[element(v17, d1)?] == v5);
    }
    for offset in 0i64..v11 {
        let v18 = offset + 1i64;
        if (v2[element(v18, d1)?] == 0i64) {
            break;
        }
        v10 = (v10).checked_add(1i64)?;
        v15[element(v2[element(v18, d1)?], d1)?] = false;
    }
    for offset in 0i64..v11 {
        let v19 = offset + 1i64;
        if v15[element(v19, d1)?] {
            let a2: &[i64] = v2;
            let a3 = v10;
            let a4 = v19;
            operation_34((d0, d1), v0, v1, a2, a3, a4)?;
            v16[element(v19, d1)?] = array_norm_from(d0, &v0[column(v19, d0, d1)?], 1i64)?;
        }
    }
    for offset in 0i64..v11 {
        let v20 = offset + 1i64;
        if (v10 >= i64::try_from(d0).ok()?) {
            break;
        }
        v12 = operation_38(d1, v16.as_slice(), v3, v15.as_slice())?;
        if (v12 == 0i64) {
            break;
        }
        v15[element(v12, d1)?] = false;
        let a2: &[i64] = v2;
        let a3 = v10;
        let a4 = v12;
        let a5 = v3[element(v12, d1)?];
        (v9, v13) = operation_35((d0, d1), v0, v1, a2, a3, a4, a5)?;
        if (!v9) {
            break;
        }
        if v13 {
            v10 = (v10).checked_add(1i64)?;
            v2[element(v10, d1)?] = v12;
            for offset in 0i64..v11 {
                let v21 = offset + 1i64;
                if v15[element(v21, d1)?] {
                    let a2 = v12;
                    let a3 = v21;
                    v14 = operation_33((d0, d1), v0, v1, a2, a3)?;
                    if v14 {
                        let a2 = v12;
                        let a3 = v21;
                        _ = operation_33((d0, d1), v0, v1, a2, a3)?;
                        v16[element(v21, d1)?] = array_norm_from(d0, &v0[column(v21, d0, d1)?], 1i64)?;
                    }
                }
            }
        }
    }
    Some((v9, v10))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_40(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: &[f64],
    v2: &[i64],
    v3: &mut [i64],
    v4: f64,
) -> Option<(bool, bool)> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d1 { return None; }
    let mut v7: bool;
    let mut v8: bool;
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: i64;
    let mut v13: i64;
    let mut v14: f64;
    let mut v15 = vec![false; d0.checked_mul(d1)?];
    let mut v16 = vec![false; d1];
    let mut v17 = vec![0.0_f64; d1];
    v9 = i64::try_from(d0).ok()?;
    v10 = i64::try_from(d1).ok()?;
    v14 = operation_32((v9 as f64), (v10 as f64), v4, operation_26((d0, d1), v0)?)?;
    if usize::try_from(v10).ok()? != d1 { return None; }
    v17.fill(f64::from_bits(0));
    if usize::try_from(v10).ok()? != d1 { return None; }
    v16.fill(false);
    if usize::try_from(v9).ok()? != d0 { return None; }
    if usize::try_from(v10).ok()? != d1 { return None; }
    v15.fill(false);
    for offset in 0i64..v10 {
        let v18 = offset + 1i64;
        v17[element(v18, d1)?] = array_scale_entry(v14, v1[element(v18, d1)?])?;
        for offset in 0i64..v9 {
            let v19 = offset + 1i64;
            v15[column(v18, d0, d1)?][element(v19, d0)?] = (v0[column(v18, d0, d1)?][element(v19, d0)?] != f64::from_bits(0));
        }
    }
    v7 = true;
    v8 = (v9 <= v10);
    v11 = 0i64;
    for offset in 0i64..v10 {
        let v20 = offset + 1i64;
        v12 = v3[element(v20, d1)?];
        if ((v12 == 0i64) || (!v8)) {
            break;
        }
        if ((v12 < 1i64) || (v12 > v10)) {
            v8 = false;
            break;
        }
        if (v16[element(v12, d1)?] || (v2[element(v12, d1)?] == 0i64)) {
            v8 = false;
            break;
        }
        let a2: &[i64] = v3;
        let a3 = v11;
        let a4 = v12;
        let a5 = v17[element(v12, d1)?];
        (v7, v8) = operation_35((d0, d1), v0, &mut v15, a2, a3, a4, a5)?;
        if v8 {
            v11 = (v11).checked_add(1i64)?;
            v16[element(v12, d1)?] = true;
        }
    }
    for offset in 0i64..v10 {
        let v21 = offset + 1i64;
        if (!v8) {
            break;
        }
        if ((v2[element(v21, d1)?] < 0i64) && (!v16[element(v21, d1)?])) {
            let a2: &[i64] = v3;
            let a3 = v11;
            let a4 = v21;
            let a5 = v17[element(v21, d1)?];
            (v7, v8) = operation_35((d0, d1), v0, &mut v15, a2, a3, a4, a5)?;
            if v8 {
                v11 = (v11).checked_add(1i64)?;
                v3[element(v11, d1)?] = v21;
            }
        }
    }
    v13 = 0i64;
    for offset in 0i64..v10 {
        let v22 = offset + 1i64;
        if ((!v8) || (v11 >= v9)) {
            break;
        }
        v13 = operation_36(d1, v2, v13)?;
        if (v13 == 0i64) {
            break;
        }
        let a3: &[f64] = v17.as_slice();
        let a4: &[i64] = v2;
        let a5 = v13;
        (v7, v11) = operation_39((d0, d1), v0, &mut v15, v3, a3, a4, a5)?;
        v8 = v7;
    }
    v8 = (v8 && (v11 == v9));
    Some((v7, v8))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_41(
    d0: usize,
    v0: &[i64],
    v1: &mut [bool],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v1.fill(true);
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v2 = offset + 1i64;
        if (v0[element(v2, d0)?] == 0i64) {
            break;
        }
        v1[element(v0[element(v2, d0)?], d0)?] = false;
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_42(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[bool],
    v2: &[f64],
    v3: f64,
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d1 { return None; }
    let mut v4: bool;
    let mut v5: i64;
    let mut v6: i64;
    let mut v7 = vec![0.0_f64; d0.checked_mul(d0)?];
    let mut v8 = vec![0.0_f64; d0.min(d0)];
    let mut v9: f64;
    v5 = i64::try_from(d0).ok()?;
    if usize::try_from(v5).ok()? != d0 { return None; }
    if usize::try_from(v5).ok()? != d0 { return None; }
    v7.fill(f64::from_bits(0));
    v6 = 0i64;
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v10 = offset + 1i64;
        if (!v1[element(v10, d1)?]) {
            v6 = (v6).checked_add(1i64)?;
            if (v6 > v5) {
                break;
            }
            for offset in 0i64..v5 {
                let v11 = offset + 1i64;
                v7[column(v6, d0, d0)?][element(v11, d0)?] = array_normalize(v0[column(v10, d0, d1)?][element(v11, d0)?], v2[element(v10, d1)?])?;
            }
        }
    }
    v4 = (v6 == v5);
    if (v4 && (v5 > 0i64)) {
        array_qr_pivots((d0, d0), &mut v7, &mut v8)?;
        v9 = array_scale_entry(operation_32((v5 as f64), (v5 as f64), v3, f64::from_bits(4607182418800017408))?, v8[element(1i64, d0.min(d0))?])?;
        for offset in 0i64..v5 {
            let v12 = offset + 1i64;
            v4 = (v8[element(v12, d0.min(d0))?] > v9);
            if (!v4) {
                break;
            }
        }
    }
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_independent(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: &[i64],
    v4: bool,
    v5: &mut [bool],
) -> Option<(bool, bool)> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d1 { return None; }
    if v5.len() != d1 { return None; }
    let mut v6: bool;
    let mut v7: bool;
    let mut v8: f64;
    let mut v9 = vec![0i64; d1];
    let mut v10 = vec![0.0_f64; d1];
    let mut v11 = vec![0.0_f64; d0.checked_mul(d1)?];
    v8 = f64::from_bits(4372995238176751616);
    if usize::try_from(i64::try_from(d1).ok()?).ok()? != d1 { return None; }
    v9.fill(0i64);
    if usize::try_from(i64::try_from(d1).ok()?).ok()? != d1 { return None; }
    v10.fill(f64::from_bits(4607182418800017408));
    let a0: &[f64] = v0;
    let a1: &[f64] = v10.as_slice();
    let a2: &[i64] = v3;
    let a4 = v8;
    v11.copy_from_slice(a0);
    (v6, v7) = operation_40((d0, d1), &mut v11, a1, a2, &mut v9, a4)?;
    let a0: &[i64] = v9.as_slice();
    operation_41(d1, a0, v5)?;
    if v7 {
        v7 = operation_42((d0, d1), v0, v5, v10.as_slice(), v8)?;
    }
    if ((v6 && (!v7)) && v4) {
        let a0: &[f64] = v1;
        let a1: &[f64] = v2;
        let a2: &[i64] = v3;
        let a4 = v8;
        v11.copy_from_slice(a0);
        (v6, v7) = operation_40((d0, d1), &mut v11, a1, a2, &mut v9, a4)?;
        let a0: &[i64] = v9.as_slice();
        operation_41(d1, a0, v5)?;
        if v7 {
            v7 = operation_42((d0, d1), v1, v5, v2, v8)?;
        }
    }
    Some((v6, v7))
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
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v3 = offset + 1i64;
        v0[element(v3, d0)?] = array_scale_entry((-v0[element(v3, d0)?]), v1[element(v3, d0)?])?;
    }
    Some(())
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
    for offset in 0i64..i64::try_from(d0.min(d1)).ok()? {
        let v5 = offset + 1i64;
        v4 = rumoca_real_max(v4, v1[element(v5, d0.min(d1))?]);
    }
    v3 = operation_32((i64::try_from(d0).ok()? as f64), (i64::try_from(d1).ok()? as f64), v2, v4)?;
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_46(
    (d0, d1): (usize, usize),
    v0: &[f64],
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    let mut v1: f64;
    v1 = f64::from_bits(0);
    if ((i64::try_from(d0).ok()? > 0i64) && (i64::try_from(d1).ok()? > 0i64)) {
        v1 = array_norm_from(d0, &v0[column(operation_21((d0, d1), v0, 1i64)?, d0, d1)?], 1i64)?;
    }
    Some(v1)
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
    v5 = operation_46((d0, d1), v0)?;
    v4 = operation_32((i64::try_from(d0).ok()? as f64), (i64::try_from(d1).ok()? as f64), v2, f64::from_bits(4607182418800017408))?;
    v3 = f64::from_bits(0);
    if (i64::try_from(d2).ok()? > 0i64) {
        v6 = v1[element(1i64, d2)?];
        for offset in 1i64..i64::try_from(d2).ok()? {
            let v7 = offset + 1i64;
            v6 = rumoca_real_min(v6, v1[element(v7, d2)?]);
        }
        if ((v5 > f64::from_bits(0)) && operation_5(v6)?) {
            v3 = array_normalize(v6, v5)?;
        }
    }
    Some((v3, v4))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_48(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0 >= f64::from_bits(4503599627370496)) && operation_5(v0)?);
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_49(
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
fn operation_50(
    d0: usize,
    v0: &[f64],
    v1: f64,
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    let mut v2: f64;
    if operation_48(v1)? {
        v2 = (v1).sqrt();
    } else {
        v2 = f64::from_bits(0);
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v3 = offset + 1i64;
            v2 = operation_49(v2, v0[element(v3, d0)?])?;
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_51(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: f64,
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    let mut v3: f64;
    let mut v4: f64;
    v4 = f64::from_bits(0);
    v3 = f64::from_bits(4607182418800017408);
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v5 = offset + 1i64;
        v4 = rumoca_real_max(v4, v1[element(v5, d1)?]);
    }
    if (v4 < (v2 * v2)) {
        v4 = f64::from_bits(0);
        for offset in 0i64..i64::try_from(d1).ok()? {
            let v6 = offset + 1i64;
            v4 = rumoca_real_max(v4, operation_50(d0, &v0[column(v6, d0, d1)?], v1[element(v6, d1)?])?);
        }
        if (v4 > f64::from_bits(0)) {
            v3 = array_line_scale(rumoca_real_max(v4, f64::from_bits(4503599627370496)), f64::from_bits(4607182418800017408), true)?;
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_52(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &mut [i64],
) -> Option<()> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    let mut v2: i64;
    let mut v3: i64;
    let mut v4: i64;
    v2 = i64::try_from(d1).ok()?;
    if usize::try_from(v2).ok()? != d1 { return None; }
    v1.fill(0i64);
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v5 = offset + 1i64;
        v3 = 0i64;
        for offset in 0i64..v2 {
            let v6 = offset + 1i64;
            if (v0[column(v6, d0, d1)?][element(v5, d0)?] != f64::from_bits(0)) {
                v3 = v6;
                break;
            }
        }
        if (v3 > 0i64) {
            for v7 in (v3..=v2).rev() {
                if (v0[column(v7, d0, d1)?][element(v5, d0)?] != f64::from_bits(0)) {
                    v1[element(v3, d1)?] = (v1[element(v3, d1)?]).max(v7);
                    break;
                }
            }
            if ((v3 == 1i64) && (v1[element(v3, d1)?] == v2)) {
                break;
            }
        }
    }
    v3 = 1i64;
    v4 = 0i64;
    for offset in 0i64..v2 {
        let v8 = offset + 1i64;
        v4 = (v4).max(v1[element(v8, d1)?]);
        if (v4 <= v8) {
            for v9 in v3..=v8 {
                v1[element(v9, d1)?] = v8;
            }
            v3 = (v8).checked_add(1i64)?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_53(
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
fn operation_54(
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
fn operation_55(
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
    if (operation_48(v2)? && operation_48(v3)?) {
        v6 = [v2, v3, array_dot_from(d0, v0, v1, 1i64)?];
    } else {
        v7 = f64::from_bits(0);
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v8 = offset + 1i64;
            v7 = rumoca_real_max(v7, rumoca_real_max((v0[element(v8, d0)?]).abs(), (v1[element(v8, d0)?]).abs()));
        }
        if usize::try_from(3i64).ok()? != 3usize { return None; }
        v6 = [f64::from_bits(0); 3usize];
        if (v7 > f64::from_bits(0)) {
            for offset in 0i64..i64::try_from(d0).ok()? {
                let v9 = offset + 1i64;
                v6 = operation_53(v6, [v0[element(v9, d0)?], v1[element(v9, d0)?]], v7)?;
            }
        }
    }
    v5 = operation_54(v6[element(1i64, 3usize)?], v6[element(2i64, 3usize)?], v6[element(3i64, 3usize)?], v4)?;
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_56(
    v0: [f64; 2usize],
    v1: [f64; 2usize],
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    v2 = [((v1[element(1i64, 2usize)?] * v0[element(1i64, 2usize)?]) - (v1[element(2i64, 2usize)?] * v0[element(2i64, 2usize)?])), ((v1[element(2i64, 2usize)?] * v0[element(1i64, 2usize)?]) + (v1[element(1i64, 2usize)?] * v0[element(2i64, 2usize)?]))];
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_57(
    (d0, d1, d2): (usize, usize, usize),
    v0: &mut [f64],
    v1: &mut [f64],
    v2: &mut [f64],
    v3: f64,
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d2.checked_mul(d1)? { return None; }
    if v2.len() != d1 { return None; }
    let mut v7: bool;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: [f64; 2usize];
    let mut v11: [f64; 2usize];
    let mut v12 = vec![0i64; d1];
    let mut v13: bool;
    v8 = i64::try_from(d0).ok()?;
    v9 = i64::try_from(d1).ok()?;
    let a0: &[f64] = v0;
    operation_52((d0, d1), a0, &mut v12)?;
    v7 = false;
    for offset in 0i64..64i64 {
        let v14 = offset + 1i64;
        v13 = false;
        for offset in 0i64..v9 {
            let v15 = offset + 1i64;
            for offset in ((v15).checked_add(1i64)?).checked_sub(1i64)?..(v9).min(v12[element(v15, d1)?]) {
                let v16 = offset + 1i64;
                v10 = operation_55(d0, &v0[column(v15, d0, d1)?], &v0[column(v16, d0, d1)?], v2[element(v15, d1)?], v2[element(v16, d1)?], v3)?;
                if (v10[element(2i64, 2usize)?] != f64::from_bits(0)) {
                    for offset in 0i64..v8 {
                        let v17 = offset + 1i64;
                        v11 = operation_56([v0[column(v15, d0, d1)?][element(v17, d0)?], v0[column(v16, d0, d1)?][element(v17, d0)?]], v10)?;
                        v0[column(v15, d0, d1)?][element(v17, d0)?] = v11[element(1i64, 2usize)?];
                        v0[column(v16, d0, d1)?][element(v17, d0)?] = v11[element(2i64, 2usize)?];
                    }
                    for offset in 0i64..i64::try_from(d2).ok()? {
                        let v18 = offset + 1i64;
                        v11 = operation_56([v1[column(v15, d2, d1)?][element(v18, d2)?], v1[column(v16, d2, d1)?][element(v18, d2)?]], v10)?;
                        v1[column(v15, d2, d1)?][element(v18, d2)?] = v11[element(1i64, 2usize)?];
                        v1[column(v16, d2, d1)?][element(v18, d2)?] = v11[element(2i64, 2usize)?];
                    }
                    v2[element(v15, d1)?] = array_dot_from(d0, &v0[column(v15, d0, d1)?], &v0[column(v15, d0, d1)?], 1i64)?;
                    v2[element(v16, d1)?] = array_dot_from(d0, &v0[column(v16, d0, d1)?], &v0[column(v16, d0, d1)?], 1i64)?;
                    v13 = true;
                }
            }
        }
        if (!v13) {
            v7 = true;
            break;
        }
    }
    Some(v7)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_factor_with_rows(
    (d0, d1, d2): (usize, usize, usize),
    v0: &mut [f64],
    v1: &mut [f64],
    v2: f64,
    v5: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d2.checked_mul(d1)? { return None; }
    if v5.len() != d1 { return None; }
    let mut v6: bool;
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: f64;
    let mut v10: f64;
    v7 = i64::try_from(d0).ok()?;
    v8 = i64::try_from(d1).ok()?;
    if usize::try_from(v8).ok()? != d1 { return None; }
    v5.fill(f64::from_bits(0));
    v6 = (((v7 >= v8) && (v2 > f64::from_bits(0))) && (v2 < f64::from_bits(4607182418800017408)));
    for offset in 0i64..v8 {
        let v11 = offset + 1i64;
        v5[element(v11, d1)?] = array_dot_from(d0, &v0[column(v11, d0, d1)?], &v0[column(v11, d0, d1)?], 1i64)?;
        if (!operation_5(v5[element(v11, d1)?])?) {
            for offset in 0i64..v7 {
                let v12 = offset + 1i64;
                v6 = (v6 && operation_5(v0[column(v11, d0, d1)?][element(v12, d0)?])?);
            }
        }
    }
    if v6 {
        v9 = operation_51((d0, d1), v0, v5, v2)?;
        if (v9 > f64::from_bits(4607182418800017408)) {
            for offset in 0i64..v8 {
                let v13 = offset + 1i64;
                for offset in 0i64..v7 {
                    let v14 = offset + 1i64;
                    v0[column(v13, d0, d1)?][element(v14, d0)?] = array_scale_entry(v0[column(v13, d0, d1)?][element(v14, d0)?], v9)?;
                }
                v5[element(v13, d1)?] = array_dot_from(d0, &v0[column(v13, d0, d1)?], &v0[column(v13, d0, d1)?], 1i64)?;
            }
        }
        let a3 = (v2 * ((v7 as f64)).sqrt());
        v6 = operation_57((d0, d1, d2), v0, v1, v5, a3)?;
        for offset in 0i64..v8 {
            let v15 = offset + 1i64;
            for offset in 0i64..i64::try_from(d2).ok()? {
                let v16 = offset + 1i64;
                v6 = (v6 && operation_5(v1[column(v15, d2, d1)?][element(v16, d2)?])?);
            }
            v10 = operation_50(d0, &v0[column(v15, d0, d1)?], v5[element(v15, d1)?])?;
            v5[element(v15, d1)?] = array_normalize(v10, v9)?;
            if (!operation_5(v5[element(v15, d1)?])?) {
                v6 = false;
            } else if (v5[element(v15, d1)?] != f64::from_bits(0)) {
                for offset in 0i64..v7 {
                    let v17 = offset + 1i64;
                    v0[column(v15, d0, d1)?][element(v17, d0)?] = array_normalize(v0[column(v15, d0, d1)?][element(v17, d0)?], v10)?;
                }
            } else if (v10 != f64::from_bits(0)) {
                for offset in 0i64..v7 {
                    let v18 = offset + 1i64;
                    v0[column(v15, d0, d1)?][element(v18, d0)?] = f64::from_bits(0);
                }
            }
        }
    }
    Some(v6)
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
    if usize::try_from(i64::try_from(d1).ok()?).ok()? != d1 { return None; }
    if usize::try_from(i64::try_from(d1).ok()?).ok()? != d1 { return None; }
    v3.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v6 = offset + 1i64;
        v3[column(v6, d1, d1)?][element(v6, d1)?] = f64::from_bits(4607182418800017408);
    }
    let a2 = v1;
    v5 = array_factor_with_rows((d0, d1, d1), v0, v3, a2, v4)?;
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_60(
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
pub(crate) fn array_solve_projected(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: f64,
    v4: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d1 { return None; }
    if v4.len() != d0 { return None; }
    let mut v5: bool;
    let mut v6: f64;
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v4.fill(f64::from_bits(0));
    v5 = (operation_5(v3)? && (v3 >= f64::from_bits(0)));
    if v5 {
        for offset in 0i64..i64::try_from(d1).ok()? {
            let v7 = offset + 1i64;
            v6 = operation_60(v2[element(v7, d1)?], v1[element(v7, d1)?], v3)?;
            if (v6 != f64::from_bits(0)) {
                for offset in 0i64..i64::try_from(d0).ok()? {
                    let v8 = offset + 1i64;
                    v4[element(v8, d0)?] = array_accumulate(v4[element(v8, d0)?], v6, v0[column(v7, d0, d1)?][element(v8, d0)?])?;
                }
            }
        }
    }
    Some(v5)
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
    let mut v7 = vec![0.0_f64; d1];
    if usize::try_from(i64::try_from(d1).ok()?).ok()? != d1 { return None; }
    v7.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v8 = offset + 1i64;
        v7[element(v8, d1)?] = array_dot_from(d0, &v0[column(v8, d0, d1)?], v3, 1i64)?;
    }
    let a0: &[f64] = v1;
    let a1: &[f64] = v2;
    let a2: &[f64] = v7.as_slice();
    let a3 = v4;
    v6 = array_solve_projected((d2, d1), a0, a1, a2, a3, v5)?;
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
        for offset in 1i64..i64::try_from(d0).ok()? {
            let v2 = offset + 1i64;
            if (v0[element(v2, d0)?] < v0[element(v1, d0)?]) {
                v1 = v2;
            }
        }
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_64(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: &[f64],
    v2: i64,
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    let mut v4: f64;
    for offset in 0i64..2i64 {
        let v5 = offset + 1i64;
        for offset in 0i64..i64::try_from(d1).ok()? {
            let v6 = offset + 1i64;
            if (v6 != v2) {
                v4 = array_dot_from(d0, &v1[column(v6, d0, d1)?], v0, 1i64)?;
                for offset in 0i64..i64::try_from(d0).ok()? {
                    let v7 = offset + 1i64;
                    v0[element(v7, d0)?] = array_eliminate(v0[element(v7, d0)?], v4, v1[column(v6, d0, d1)?][element(v7, d0)?])?;
                }
            }
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_65(
    d0: usize,
    v0: &[f64],
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    let mut v1: f64;
    v1 = operation_50(d0, v0, array_dot_from(d0, v0, v0, 1i64)?)?;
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
    let mut v6 = vec![0.0_f64; d0];
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: f64;
    v3 = i64::try_from(d0).ok()?;
    v4 = i64::try_from(d1).ok()?;
    if usize::try_from(v3).ok()? != d0 { return None; }
    v2.fill(f64::from_bits(0));
    if usize::try_from(v3).ok()? != d0 { return None; }
    v6.fill(f64::from_bits(0));
    for offset in 0i64..v3 {
        let v10 = offset + 1i64;
        v2[element(v10, d0)?] = v0[column(v1, d0, d1)?][element(v10, d0)?];
        v6[element(v10, d0)?] = v2[element(v10, d0)?];
    }
    let a1: &[f64] = v0;
    let a2 = v1;
    operation_64((d0, d1), &mut v6, a1, a2)?;
    if ((v3 > 0i64) && (operation_65(d0, v6.as_slice())? <= operation_32((v3 as f64), (v4 as f64), f64::from_bits(4372995238176751616), f64::from_bits(4607182418800017408))?)) {
        v8 = f64::from_bits(9218868437227405311);
        v5 = 1i64;
        for offset in 0i64..v3 {
            let v11 = offset + 1i64;
            v7 = f64::from_bits(0);
            for offset in 0i64..v4 {
                let v12 = offset + 1i64;
                if (v12 != v1) {
                    v7 = array_accumulate(v7, v0[column(v12, d0, d1)?][element(v11, d0)?], v0[column(v12, d0, d1)?][element(v11, d0)?])?;
                }
            }
            if (v7 < v8) {
                v8 = v7;
                v5 = v11;
            }
        }
        if usize::try_from(v3).ok()? != d0 { return None; }
        v2.fill(f64::from_bits(0));
        v2[element(v5, d0)?] = f64::from_bits(4607182418800017408);
        let a1: &[f64] = v0;
        let a2 = v1;
        operation_64((d0, d1), v2, a1, a2)?;
        v9 = operation_65(d0, v2)?;
        if (v9 > f64::from_bits(0)) {
            for offset in 0i64..v3 {
                let v13 = offset + 1i64;
                v2[element(v13, d0)?] = array_normalize(v2[element(v13, d0)?], v9)?;
            }
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_ordered_row_dot(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: i64,
) -> Option<f64> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    let mut v3: f64;
    v3 = (-f64::from_bits(0));
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v4 = offset + 1i64;
        v3 = array_accumulate(v3, v0[element(v2, d0)? + element(v4, d1)? * d0], v1[element(v4, d1)?])?;
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_residual_entry(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = array_normalize((-v0), v1)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_69(
    d0: usize,
    v0: [f64; 8usize],
    v1: &[f64],
    v2: i64,
    v3: f64,
) -> Option<[f64; 8usize]> {
    if v1.len() != d0 { return None; }
    let mut v4: [f64; 8usize];
    let mut v5: [f64; 8usize];
    if usize::try_from(8i64).ok()? != 8usize { return None; }
    v5 = [v3; 8usize];
    v4 = operation_12(v0, <[f64; 8usize]>::try_from(v1.get(usize::try_from(v2).ok()?.checked_sub(1)?..usize::try_from((v2).checked_add(7i64)?).ok()?)?).ok()?, v5)?;
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_ordered_row_block(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: i64,
) -> Option<[f64; 8usize]> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d1 { return None; }
    let mut v3: [f64; 8usize];
    if usize::try_from(8i64).ok()? != 8usize { return None; }
    v3 = [(-f64::from_bits(0)); 8usize];
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v4 = offset + 1i64;
        v3 = operation_69(d0, v3, &v0[column(v4, d0, d1)?], v2, v1[element(v4, d1)?])?;
    }
    Some(v3)
}
