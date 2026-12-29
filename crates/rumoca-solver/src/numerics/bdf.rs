// Generated from Rumoca.DifferentialEquations by numerics_codegen.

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
fn operation_0(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<[f64; 2usize]> {
    let mut v4: [f64; 2usize];
    let mut v5: f64;
    v5 = (v1 + (v3 * v2));
    v4 = [v5, (v0 + v5)];
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_update(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: f64,
    v4: &mut [f64],
    v5: &mut [f64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v5.len() != d0 { return None; }
    let mut v6: [f64; 2usize];
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v4.fill(f64::from_bits(0));
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v5.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        v6 = operation_0(v0[element(v7, d0)?], v1[element(v7, d0)?], v2[element(v7, d0)?], v3)?;
        v4[element(v7, d0)?] = v6[element(1i64, 2usize)?];
        v5[element(v7, d0)?] = v6[element(2i64, 2usize)?];
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    v5 = ((((v0 * v4) - v2) / v1) - v3);
    Some(v5)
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
pub(crate) fn array_shifted_system(
    d0: usize,
    v0: f64,
    v1: f64,
    v2: &[f64],
    v3: &[f64],
    v4: &mut [f64],
    v6: &mut [f64],
) -> Option<bool> {
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v6.len() != d0 { return None; }
    let mut v7: bool;
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v6.fill(f64::from_bits(0));
    v7 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v8 = offset + 1i64;
        v4[element(v8, d0)?] = operation_2(v0, v1, v2[element(v8, d0)?], v3[element(v8, d0)?], v4[element(v8, d0)?])?;
        v6[element(v8, d0)?] = v4[element(v8, d0)?];
        v7 = (v7 && operation_3(v4[element(v8, d0)?])?);
    }
    Some(v7)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_limits(
    v0: i64,
) -> Option<(i64, i64, i64, i64, i64)> {
    let mut v1: i64;
    let mut v2: i64;
    let mut v3: i64;
    let mut v4: i64;
    let mut v5: i64;
    v1 = 24i64;
    v2 = 10i64;
    v3 = 8i64;
    v4 = 6i64;
    v5 = (v0).min(4i64);
    Some((v1, v2, v3, v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = ((f64::from_bits(4607182418800017408) - (f64::from_bits(4547007122018943789) * v1)) * v0);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_7(
    v0: f64,
    v1: f64,
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    v2 = [operation_6(v0, v1)?, (f64::from_bits(4602678819172646912) * v1)];
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_chord(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: bool,
) -> Option<(bool, bool, f64)> {
    let mut v5: bool;
    let mut v6: bool;
    let mut v7: f64;
    let mut v8: [f64; 2usize];
    v8 = operation_7(v0, v2)?;
    v5 = ((v1 <= v3) || (v1 <= v8[element(1i64, 2usize)?]));
    v6 = (v4 && (v1 > v3));
    v7 = v8[element(2i64, 2usize)?];
    Some((v5, v6, v7))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_9(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (f64::from_bits(4602678819172646912) * v0);
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_convergence(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: bool,
    v4: bool,
    v5: i64,
    v6: i64,
) -> Option<(bool, bool, f64, bool)> {
    let mut v7: bool;
    let mut v8: bool;
    let mut v9: f64;
    let mut v10: bool;
    v7 = (v4 || ((v5 == 1i64) && (v1 >= operation_9(v0)?)));
    v8 = (v1 <= v2);
    v9 = (if (((!v8) || (!v3)) || (v5 == v6)) { f64::from_bits(0) } else { (if ((v5 == 1i64) || v7) { v2 } else { f64::from_bits(4607182418800017408) }) });
    v10 = (v5 > (v6).checked_div(2i64)?);
    Some((v7, v8, v9, v10))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_11(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    v1 = (f64::from_bits(4598175219545276416) * v0);
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_12(
    v0: i64,
    v1: f64,
    v2: i64,
    v3: bool,
) -> Option<(i64, f64)> {
    let mut v4: i64;
    let mut v5: f64;
    v4 = (if ((!v3) && (v2 > 1i64)) { (1i64).max((v0).checked_sub(1i64)?) } else { v0 });
    v5 = (if v3 { v1 } else { operation_11(v1)? });
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_13(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = (if (v0 <= f64::from_bits(0)) { v2 } else { rumoca_real_min(v2, (v3 * rumoca_real_max(f64::from_bits(4596373779694328218), (f64::from_bits(4606281698874543309) * (v0).portable_powf((-(f64::from_bits(4607182418800017408) / (v1 + f64::from_bits(4607182418800017408))))))))) });
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_14(
    v0: f64,
    v1: f64,
    v2: bool,
) -> Option<f64> {
    let mut v3: f64;
    v3 = operation_13(v0, v1, (if v2 { f64::from_bits(4602678819172646912) } else { f64::from_bits(4606281698874543309) }), f64::from_bits(4607182418800017408))?;
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_rejected_grid(
    v0: i64,
    v1: f64,
    v2: f64,
    v3: bool,
    v4: bool,
    v5: i64,
    v6: bool,
    v7: bool,
    v8: f64,
    v9: bool,
) -> Option<(i64, f64, bool)> {
    let mut v10: i64;
    let mut v11: f64;
    let mut v12: bool;
    if v4 {
        let a0 = v0;
        let a1 = v1;
        let a2 = v5;
        let a3 = v6;
        (v10, v11) = operation_12(a0, a1, a2, a3)?;
    } else {
        v10 = v0;
        v11 = (v1 * operation_14(v2, (v0 as f64), v3)?);
    }
    if v7 {
        v10 = 1i64;
        v11 = rumoca_real_min(v11, v8);
    }
    v12 = (v7 && v9);
    Some((v10, v11, v12))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_16(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = rumoca_real_max(((v2 * f64::from_bits(4372995238176751616)) * ((v0).abs() + (v1).abs())), f64::from_bits(4503599627370496));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_17(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_16(v0, v1, f64::from_bits(4636737291354636288))?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_18(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v1 + operation_17(v0, v1)?);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_check_growth(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<(bool, f64)> {
    let mut v4: bool;
    let mut v5: f64;
    v4 = (v1 > operation_18(v0, v3)?);
    v5 = (if v4 { rumoca_real_min(v2, v3) } else { v2 });
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_20(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = (v0 / (v2 + (v3 * (v1).abs())));
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_21(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    let mut v5: f64;
    v5 = operation_20(v0, v1, v2, v3)?;
    v4 = (v5 * v5);
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_22(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = ((v0 / v1)).sqrt();
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_23(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: i64,
    v4: f64,
) -> Option<f64> {
    if v0.len() != 8usize.checked_mul(d0)? { return None; }
    if v1.len() != d0 { return None; }
    let mut v5: f64;
    let mut v6: f64;
    v6 = (-f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        v6 = (v6 + operation_21((v4 * v0[column(v7, 8usize, d0)?][element((v3).checked_add(2i64)?, 8usize)?]), v0[column(v7, 8usize, d0)?][element(1i64, 8usize)?], v1[element(v7, d0)?], v2)?);
    }
    v5 = operation_22(v6, (i64::try_from(d0).ok()? as f64))?;
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_24(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = operation_13((v0 / (v3 * v3)), v1, v2, f64::from_bits(4607182418800017408))?;
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_25(
    v0: i64,
    v1: f64,
    v2: f64,
    v3: bool,
) -> Option<f64> {
    let mut v4: f64;
    v4 = (if v3 { operation_24(v1, (v0 as f64), f64::from_bits(4617315517961601024), v2)? } else { operation_13(v1, (v0 as f64), f64::from_bits(4617315517961601024), v2)? });
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_26(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = rumoca_real_max(v1, ((((v0 * v0) + (v1 * v1)) / f64::from_bits(4611686018427387904))).sqrt());
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_27(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (if (v1 < f64::from_bits(4607182418800017408)) { v0 } else { (f64::from_bits(4607857958744122982) * v0) });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_28(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: bool,
    v4: f64,
) -> Option<bool> {
    let mut v5: bool;
    let mut v6: f64;
    v6 = operation_27(v0, v1)?;
    v5 = ((v2 > v6) || ((v3 && (v4 > f64::from_bits(0))) && (v2 == v6)));
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_29(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    v5 = rumoca_real_min(v3, rumoca_real_max(f64::from_bits(4607182418800017408), ((v0 - v1) / (v4 * v2))));
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_30(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 * (if (v1 >= f64::from_bits(4608308318706860032)) { v1 } else { f64::from_bits(4607182418800017408) }));
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_31(
    v0: i64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: f64,
    v7: f64,
    v8: bool,
    v9: f64,
    v10: bool,
    v11: f64,
) -> Option<(i64, f64)> {
    let mut v12: i64;
    let mut v13: f64;
    let mut v14: f64;
    let mut v15: f64;
    let mut v16: f64;
    v12 = v0;
    v14 = operation_25(v0, operation_26(v2, v3)?, v7, v8)?;
    if ((v0 > 1i64) && operation_3(v4)?) {
        v15 = operation_25((v0).checked_sub(1i64)?, v4, v7, v8)?;
        v16 = operation_25(v0, v5, v7, v8)?;
        if operation_28(v16, v7, v15, false, v3)? {
            v12 = (v0).checked_sub(1i64)?;
            v14 = v15;
        }
    }
    if ((v0 < 5i64) && operation_3(v6)?) {
        v15 = operation_25((v0).checked_add(1i64)?, v6, v7, v8)?;
        if operation_28(v14, v7, v15, true, v3)? {
            v12 = (v0).checked_add(1i64)?;
            v14 = v15;
        }
    }
    if v10 {
        v14 = operation_29(v9, v11, v1, v14, (v12 as f64))?;
    }
    v13 = operation_30(v1, v14)?;
    Some((v12, v13))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_accepted_grid(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: [f64; 5usize],
    v4: i64,
    v5: i64,
    v6: f64,
    v7: f64,
    v8: f64,
    v9: f64,
    v10: bool,
    v11: f64,
    v12: bool,
    v13: f64,
    v14: bool,
    v15: f64,
) -> Option<(i64, f64, bool)> {
    if v0.len() != 8usize.checked_mul(d0)? { return None; }
    if v1.len() != d0 { return None; }
    let mut v16: i64;
    let mut v17: f64;
    let mut v18: bool;
    let mut v19: f64;
    let mut v20: f64;
    let mut v21: f64;
    v16 = v4;
    v17 = v6;
    if (v5 > v4) {
        v19 = f64::from_bits(0);
        v20 = f64::from_bits(0);
        v21 = f64::from_bits(0);
        if (v4 > 1i64) {
            v19 = operation_23(d0, v0, v1, v2, (v4).checked_sub(1i64)?, v3[element((v4).checked_sub(1i64)?, 5usize)?])?;
            v20 = operation_23(d0, v0, v1, v2, v4, v3[element(v4, 5usize)?])?;
        }
        if (v4 < i64::try_from(5usize).ok()?) {
            v21 = operation_23(d0, v0, v1, v2, (v4).checked_add(1i64)?, v3[element((v4).checked_add(1i64)?, 5usize)?])?;
        }
        let a0 = v4;
        let a1 = v6;
        let a2 = v7;
        let a3 = v8;
        let a4 = v19;
        let a5 = v20;
        let a6 = v21;
        let a7 = v9;
        let a8 = v10;
        let a9 = v11;
        let a10 = v12;
        let a11 = v13;
        (v16, v17) = operation_31(a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11)?;
    }
    v18 = (v14 && (v17 > v15));
    if v18 {
        v17 = v15;
    }
    Some((v16, v17, v18))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_correction_norm(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: f64,
    v4: f64,
) -> Option<f64> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    let mut v5: f64;
    let mut v6: f64;
    v6 = (-f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        v6 = (v6 + operation_21((v4 * v1[element(v7, d0)?]), v0[element(v7, d0)?], v2[element(v7, d0)?], v3)?);
    }
    v5 = operation_22(v6, (i64::try_from(d0).ok()? as f64))?;
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_34(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: f64,
    v7: f64,
) -> Option<[f64; 2usize]> {
    let mut v8: [f64; 2usize];
    let mut v9: f64;
    let mut v10: f64;
    let mut v11: f64;
    let mut v12: f64;
    let mut v13: f64;
    let mut v14: f64;
    let mut v15: f64;
    v9 = ((v1).abs() / (v6).sqrt());
    v10 = rumoca_real_max(v4, v9);
    v11 = rumoca_real_min((v2).abs(), rumoca_real_max(v10, (v7 * (v2).abs())));
    v12 = ((v5 - (v6 * (v3).abs()))).abs();
    v13 = (v7).sqrt();
    v14 = rumoca_real_max((v13 * v5), (v12 + (v6 * rumoca_real_max((v4 / v13), v9))));
    v15 = (v0 / rumoca_real_min((v5 + (v6 * v11)), v14));
    v8 = [(operation_20(v0, v2, v5, v6)?).abs(), (v15 * v15)];
    Some(v8)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_35(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: f64,
    v7: f64,
) -> Option<[f64; 2usize]> {
    let mut v8: [f64; 2usize];
    v8 = operation_34((v1 - (v0 * v2)), (v0 * v2), v3, v4, ((v3 - v4)).abs(), v5, v6, v7)?;
    Some(v8)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_midpoint(
    d0: usize,
    v0: f64,
    v1: &[f64],
    v2: &[f64],
    v3: &[f64],
    v4: &[f64],
    v5: &[f64],
    v6: f64,
    v7: f64,
) -> Option<(f64, bool)> {
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v5.len() != d0 { return None; }
    let mut v8: f64;
    let mut v9: bool;
    let mut v10: [f64; 2usize];
    let mut v11: f64;
    let mut v12: f64;
    v12 = f64::from_bits(0);
    v11 = f64::from_bits(0);
    v9 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v13 = offset + 1i64;
        v10 = operation_35(v0, v2[element(v13, d0)?], v3[element(v13, d0)?], v1[element(v13, d0)?], v4[element(v13, d0)?], v5[element(v13, d0)?], v6, v7)?;
        v9 = (v9 && operation_3(v10[element(1i64, 2usize)?])?);
        v12 = rumoca_real_max(v12, v10[element(1i64, 2usize)?]);
        v11 = (v11 + v10[element(2i64, 2usize)?]);
    }
    v9 = (v9 && operation_3(v11)?);
    v8 = rumoca_real_max(v12, operation_22(v11, (i64::try_from(d0).ok()? as f64))?);
    Some((v8, v9))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_37(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (f64::from_bits(4607182418800017408) / (v1 + (v2 * (v0).abs())));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_38(
    v0: [f64; 2usize],
    v1: [f64; 2usize],
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    v2 = [(v0[element(1i64, 2usize)?] - v1[element(1i64, 2usize)?]), (v1[element(2i64, 2usize)?] - v0[element(2i64, 2usize)?])];
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_39(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = ((v0 * v1) * (v0 * v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_40(
    v0: [f64; 2usize],
    v1: [f64; 2usize],
    v2: f64,
) -> Option<[f64; 2usize]> {
    let mut v3: [f64; 2usize];
    v3 = [(v0[element(1i64, 2usize)?] - (v2 * v1[element(1i64, 2usize)?])), (v0[element(2i64, 2usize)?] - (v2 * v1[element(2i64, 2usize)?]))];
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_41(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (if (v0 > ((f64::from_bits(4634204016564240384) * v2) * v1)) { (f64::from_bits(4607182418800017408) / (v0).sqrt()) } else { f64::from_bits(0) });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_42(
    v0: [f64; 2usize],
    v1: f64,
) -> Option<[f64; 2usize]> {
    let mut v2: [f64; 2usize];
    v2 = [(v1 * v0[element(1i64, 2usize)?]), (v1 * v0[element(2i64, 2usize)?])];
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_record_secant(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: &mut [f64],
    v2: &[f64],
    v3: &[f64],
    v4: f64,
    v5: &[f64],
    v6: &[f64],
    v7: &[f64],
    v8: &[f64],
    v11: &mut [f64],
) -> Option<bool> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v5.len() != d0 { return None; }
    if v6.len() != d0 { return None; }
    if v7.len() != d0 { return None; }
    if v8.len() != d0 { return None; }
    if v11.len() != d0 { return None; }
    let mut v12: bool;
    let mut v13: i64;
    let mut v14: i64;
    let mut v15: f64;
    let mut v16: f64;
    let mut v17: f64;
    let mut v18: f64;
    let mut v19: [f64; 2usize];
    let mut v20: [f64; 2usize];
    v13 = i64::try_from(d0).ok()?;
    v14 = i64::try_from(d1).ok()?;
    if usize::try_from(v13).ok()? != d0 { return None; }
    v11.fill(f64::from_bits(0));
    v12 = ((v14 > 0i64) && (v14 <= v13));
    v15 = (-f64::from_bits(0));
    if v12 {
        for offset in 0i64..v13 {
            let v21 = offset + 1i64;
            v11[element(v21, d0)?] = operation_37(v2[element(v21, d0)?], v3[element(v21, d0)?], v4)?;
            v19 = [v5[element(v21, d0)?], v6[element(v21, d0)?]];
            v20 = [v7[element(v21, d0)?], v8[element(v21, d0)?]];
            v19 = operation_38(v19, v20)?;
            v0[column(v14, d0, d1)?][element(v21, d0)?] = v19[element(1i64, 2usize)?];
            v1[column(v14, d0, d1)?][element(v21, d0)?] = v19[element(2i64, 2usize)?];
            v15 = (v15 + operation_39(v11[element(v21, d0)?], v0[column(v14, d0, d1)?][element(v21, d0)?], v0[column(v14, d0, d1)?][element(v21, d0)?])?);
        }
        for offset in 0i64..(v14).checked_sub(1i64)? {
            let v22 = offset + 1i64;
            v16 = (-f64::from_bits(0));
            for offset in 0i64..v13 {
                let v23 = offset + 1i64;
                v16 = (v16 + operation_39(v11[element(v23, d0)?], v0[column(v22, d0, d1)?][element(v23, d0)?], v0[column(v14, d0, d1)?][element(v23, d0)?])?);
            }
            for offset in 0i64..v13 {
                let v24 = offset + 1i64;
                v19 = [v0[column(v14, d0, d1)?][element(v24, d0)?], v1[column(v14, d0, d1)?][element(v24, d0)?]];
                v20 = [v0[column(v22, d0, d1)?][element(v24, d0)?], v1[column(v22, d0, d1)?][element(v24, d0)?]];
                v19 = operation_40(v19, v20, v16)?;
                v0[column(v14, d0, d1)?][element(v24, d0)?] = v19[element(1i64, 2usize)?];
                v1[column(v14, d0, d1)?][element(v24, d0)?] = v19[element(2i64, 2usize)?];
            }
        }
        v17 = (-f64::from_bits(0));
        for offset in 0i64..v13 {
            let v25 = offset + 1i64;
            v17 = (v17 + operation_39(v11[element(v25, d0)?], v0[column(v14, d0, d1)?][element(v25, d0)?], v0[column(v14, d0, d1)?][element(v25, d0)?])?);
        }
        v18 = operation_41(v17, v15, f64::from_bits(4372995238176751616))?;
        v12 = (operation_3(v18)? && (v18 > f64::from_bits(0)));
        if v12 {
            for offset in 0i64..v13 {
                let v26 = offset + 1i64;
                v19 = [v0[column(v14, d0, d1)?][element(v26, d0)?], v1[column(v14, d0, d1)?][element(v26, d0)?]];
                v19 = operation_42(v19, v18)?;
                v0[column(v14, d0, d1)?][element(v26, d0)?] = v19[element(1i64, 2usize)?];
                v1[column(v14, d0, d1)?][element(v26, d0)?] = v19[element(2i64, 2usize)?];
                v12 = ((v12 && operation_3(v19[element(1i64, 2usize)?])?) && operation_3(v19[element(2i64, 2usize)?])?);
            }
        }
    }
    Some(v12)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_44(
    v0: f64,
    v1: [f64; 2usize],
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 + (v2 * (v1[element(2i64, 2usize)?] - v1[element(1i64, 2usize)?])));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_direction(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: &[f64],
    v4: &mut [f64],
) -> Option<()> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0.checked_mul(d1)? { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    let mut v5: f64;
    let mut v6: [f64; 2usize];
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v4.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        v4[element(v7, d0)?] = v3[element(v7, d0)?];
    }
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v8 = offset + 1i64;
        v5 = (-f64::from_bits(0));
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v9 = offset + 1i64;
            v5 = (v5 + operation_39(v2[element(v9, d0)?], v3[element(v9, d0)?], v0[column(v8, d0, d1)?][element(v9, d0)?])?);
        }
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v10 = offset + 1i64;
            v6 = [v0[column(v8, d0, d1)?][element(v10, d0)?], v1[column(v8, d0, d1)?][element(v10, d0)?]];
            v4[element(v10, d0)?] = operation_44(v4[element(v10, d0)?], v6, v5)?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_46(
    v0: [f64; 2usize],
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<[f64; 2usize]> {
    let mut v4: [f64; 2usize];
    v4 = [(v1 + (v2 * v0[element(1i64, 2usize)?])), ((v3 * v1) + (v2 * v0[element(2i64, 2usize)?]))];
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_47(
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
pub(crate) fn array_series_value(
    d0: usize,
    v0: &[f64],
    v1: f64,
) -> Option<(f64, f64)> {
    if v0.len() != d0 { return None; }
    let mut v2: f64;
    let mut v3: f64;
    let mut v4: [f64; 2usize];
    v4 = [f64::from_bits(0), f64::from_bits(0)];
    for offset in (1i64..i64::try_from(d0).ok()?).rev() {
        let v5 = offset + 1i64;
        v4 = operation_46(v4, v0[element(v5, d0)?], v1, ((v5).checked_sub(1i64)? as f64))?;
    }
    v2 = operation_47(v0[element(1i64, d0)?], v1, v4[element(1i64, 2usize)?])?;
    v3 = v4[element(2i64, 2usize)?];
    Some((v2, v3))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_acceptance(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<(f64, bool)> {
    let mut v3: f64;
    let mut v4: bool;
    v3 = rumoca_real_max(v0, rumoca_real_max(v1, v2));
    v4 = (((operation_3(v0)? && operation_3(v1)?) && operation_3(v2)?) && (v3 <= f64::from_bits(4607182418800017408)));
    Some((v3, v4))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_50(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: f64,
) -> Option<[f64; 3usize]> {
    let mut v7: [f64; 3usize];
    let mut v8: f64;
    let mut v9: f64;
    let mut v10: f64;
    v8 = (v4 * (v2 + (v3 * (v1).abs())));
    v9 = (v5 * v0);
    v10 = (v1 - v6);
    v7 = [rumoca_real_min((v9).abs(), v8), v10, (if (v10 == f64::from_bits(0)) { f64::from_bits(0) } else { (v9 / v10) })];
    Some(v7)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_51(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: f64,
) -> Option<f64> {
    let mut v7: f64;
    let mut v8: f64;
    v8 = ((v4 * v3) - (v6 * v5));
    v7 = (v0 + ((v1).abs() * rumoca_real_min(v2, (v8).abs())));
    Some(v7)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_52(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: f64,
    v7: f64,
) -> Option<f64> {
    let mut v8: f64;
    let mut v9: f64;
    let mut v10: f64;
    let mut v11: f64;
    v9 = ((v3 - v2)).abs();
    v10 = rumoca_real_max((v5 + (v6 * (v3).abs())), (v7 * rumoca_real_max(v9, ((v1 * v4)).abs())));
    v11 = (rumoca_real_min((v1 * v0), v9) / v10);
    v8 = (v11 * v11);
    Some(v8)
}

#[derive(Clone, Debug, Default)]
pub(crate) struct CouplingWorkspace {
    v16: Vec<f64>,
    v17: Vec<f64>,
    v18: Vec<f64>,
    v19: Vec<f64>,
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_coupled_error(
    (d0, d1): (usize, usize),
    scratch: &mut CouplingWorkspace,
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: &[f64],
    v4: &[f64],
    v5: f64,
    v6: f64,
    v7: f64,
    v8: f64,
    v9: &[i64],
    v10: &[i64],
    v11: &[f64],
) -> Option<f64> {
    if v0.len() != 8usize.checked_mul(d0)? { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v9.len() != d1 { return None; }
    if v10.len() != d1 { return None; }
    if v11.len() != d1 { return None; }
    let mut v12: f64;
    let mut v13: i64;
    let mut v14: i64;
    let mut v15: i64;
    let mut v16 = &mut scratch.v16;
    v16.resize(d0, 0.0_f64);
    let mut v17 = &mut scratch.v17;
    v17.resize(d0, 0.0_f64);
    let mut v18 = &mut scratch.v18;
    v18.resize(d0, 0.0_f64);
    let mut v19 = &mut scratch.v19;
    v19.resize(d0, 0.0_f64);
    let mut v20: [f64; 3usize];
    let mut v21: f64;
    v13 = i64::try_from(d0).ok()?;
    if usize::try_from(v13).ok()? != d0 { return None; }
    v16.fill(f64::from_bits(0));
    if usize::try_from(v13).ok()? != d0 { return None; }
    v17.fill(f64::from_bits(0));
    if usize::try_from(v13).ok()? != d0 { return None; }
    v18.fill(f64::from_bits(0));
    if usize::try_from(v13).ok()? != d0 { return None; }
    v19.fill(f64::from_bits(0));
    for offset in 0i64..v13 {
        let v22 = offset + 1i64;
        v20 = operation_50(v2[element(v22, d0)?], v1[element(v22, d0)?], v4[element(v22, d0)?], v5, v6, v8, v0[column(v22, 8usize, d0)?][element(1i64, 8usize)?])?;
        v18[element(v22, d0)?] = v20[element(1i64, 3usize)?];
        v16[element(v22, d0)?] = v20[element(2i64, 3usize)?];
        v17[element(v22, d0)?] = v20[element(3i64, 3usize)?];
    }
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v23 = offset + 1i64;
        v14 = v9[element(v23, d1)?];
        v15 = v10[element(v23, d1)?];
        if (v14 != v15) {
            v19[element(v14, d0)?] = operation_51(v19[element(v14, d0)?], v11[element(v23, d1)?], v18[element(v15, d0)?], v2[element(v15, d0)?], v8, v16[element(v15, d0)?], v17[element(v14, d0)?])?;
        }
    }
    v21 = (-f64::from_bits(0));
    for offset in 0i64..v13 {
        let v24 = offset + 1i64;
        v21 = (v21 + operation_52(v19[element(v24, d0)?], v7, v0[column(v24, 8usize, d0)?][element(1i64, 8usize)?], v1[element(v24, d0)?], v3[element(v24, d0)?], v4[element(v24, d0)?], v5, v8)?);
    }
    v12 = operation_22(v21, (v13 as f64))?;
    Some(v12)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_54(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 * (v1 / v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_series(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: &[i64],
    v4: &[i64],
    v5: &[f64],
    v6: &mut [f64],
    v7: &mut [f64],
) -> Option<()> {
    if v0.len() != 8usize.checked_mul(d0)? { return None; }
    if v1.len() != d0 { return None; }
    if v3.len() != d1 { return None; }
    if v4.len() != d1 { return None; }
    if v5.len() != d1 { return None; }
    if v6.len() != 37usize.checked_mul(d0)? { return None; }
    if v7.len() != d0 { return None; }
    let mut v8: i64;
    let mut v9: i64;
    v8 = i64::try_from(d0).ok()?;
    if usize::try_from(37i64).ok()? != 37usize { return None; }
    if usize::try_from(v8).ok()? != d0 { return None; }
    v6.fill(f64::from_bits(0));
    if usize::try_from(v8).ok()? != d0 { return None; }
    v7.fill(f64::from_bits(0));
    for offset in 0i64..v8 {
        let v10 = offset + 1i64;
        v6[column(v10, 37usize, d0)?][element(1i64, 37usize)?] = v0[column(v10, 8usize, d0)?][element(1i64, 8usize)?];
        v6[column(v10, 37usize, d0)?][element(2i64, 37usize)?] = operation_54(v1[element(v10, d0)?], v2, f64::from_bits(4607182418800017408))?;
    }
    for offset in 1i64..36i64 {
        let v11 = offset + 1i64;
        for offset in 0i64..v8 {
            let v12 = offset + 1i64;
            v7[element(v12, d0)?] = f64::from_bits(0);
        }
        for offset in 0i64..i64::try_from(d1).ok()? {
            let v13 = offset + 1i64;
            v9 = v3[element(v13, d1)?];
            v7[element(v9, d0)?] = operation_47(v7[element(v9, d0)?], v5[element(v13, d1)?], v6[column(v4[element(v13, d1)?], 37usize, d0)?][element(v11, 37usize)?])?;
        }
        for offset in 0i64..v8 {
            let v14 = offset + 1i64;
            v6[column(v14, 37usize, d0)?][element((v11).checked_add(1i64)?, 37usize)?] = operation_54(v7[element(v14, d0)?], v2, (v11 as f64))?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_56(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (if ((v0 * v1) < (v2 + f64::from_bits(4607182418800017408))) { ((v0 * v1) / ((v2 + f64::from_bits(4607182418800017408)) - (v0 * v1))) } else { ((1i64).checked_neg()? as f64) });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_57(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (((v0 / v1)).abs() * v2);
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_tail_resolved(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: f64,
) -> Option<bool> {
    if v0.len() != 37usize.checked_mul(d0)? { return None; }
    if v1.len() != d0 { return None; }
    let mut v4: bool;
    let mut v5: f64;
    v5 = operation_56(v2, v3, f64::from_bits(4630263366890291200))?;
    v4 = (v5 >= f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v6 = offset + 1i64;
        v4 = (v4 && (operation_57(v0[column(v6, 37usize, d0)?][element(37i64, 37usize)?], v1[element(v6, d0)?], v5)? <= f64::from_bits(4607182418800017408)));
    }
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_59(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
    v6: f64,
) -> Option<[f64; 4usize]> {
    let mut v7: [f64; 4usize];
    v7 = [(operation_20((v1 - (v0 * v3)), v4, v5, v6)?).abs(), ((v2 / v5)).abs(), ((v3 / v5)).abs(), (operation_20((v0 * v3), v4, v5, v6)?).abs()];
    Some(v7)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_60(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
) -> Option<f64> {
    let mut v6: f64;
    v6 = (if ((v2 > (v1 / f64::from_bits(4611686018427387904))) || (v1 <= f64::from_bits(0))) { ((1i64).checked_neg()? as f64) } else { (if (v3 > v4) { f64::from_bits(0) } else { (if (v3 > f64::from_bits(0)) { rumoca_real_min(v5, (v0 / v3)) } else { v5 }) }) });
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_handoff(
    d0: usize,
    v0: f64,
    v1: &[f64],
    v2: &[f64],
    v3: &[f64],
    v4: &[f64],
    v5: &[f64],
    v6: f64,
    v7: f64,
    v8: f64,
) -> Option<(f64, bool)> {
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v5.len() != d0 { return None; }
    let mut v9: f64;
    let mut v10: bool;
    let mut v11: [f64; 4usize];
    let mut v12: f64;
    let mut v13: f64;
    let mut v14: f64;
    let mut v15: bool;
    v12 = f64::from_bits(0);
    v13 = f64::from_bits(0);
    v14 = f64::from_bits(0);
    v10 = true;
    v15 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v16 = offset + 1i64;
        v11 = operation_59(v0, v1[element(v16, d0)?], v2[element(v16, d0)?], v4[element(v16, d0)?], v3[element(v16, d0)?], v5[element(v16, d0)?], v6)?;
        v10 = (((operation_3(v11[element(1i64, 4usize)?])? && operation_3(v11[element(2i64, 4usize)?])?) && operation_3(v11[element(3i64, 4usize)?])?) && operation_3(v11[element(4i64, 4usize)?])?);
        v15 = (v10 && (v11[element(1i64, 4usize)?] <= v7));
        if (!v15) {
            break;
        }
        v12 = rumoca_real_max(v12, v11[element(2i64, 4usize)?]);
        v13 = rumoca_real_max(v13, v11[element(3i64, 4usize)?]);
        v14 = rumoca_real_max(v14, v11[element(4i64, 4usize)?]);
    }
    v9 = (if v15 { operation_60(v0, v12, v13, v14, v7, v8)? } else { ((1i64).checked_neg()? as f64) });
    Some((v9, v10))
}
