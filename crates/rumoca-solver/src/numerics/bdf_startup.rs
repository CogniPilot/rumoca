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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_0(
    v0: f64,
    v1: f64,
) -> Option<bool> {
    let mut v2: bool;
    v2 = ((v0 * (v1).sqrt()) < f64::from_bits(4607182418800017408));
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
    v0: f64,
    v1: f64,
    v2: bool,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (if (v2 && (v0 >= (f64::from_bits(4611686018427387904) * v1))) { v0 } else { f64::from_bits(0) });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<[f64; 3usize]> {
    let mut v4: [f64; 3usize];
    let mut v5: bool;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    v5 = operation_0(v1, v2)?;
    v6 = (if v5 { f64::from_bits(4587366580439587226) } else { f64::from_bits(4602678819172646912) });
    v7 = (v0 * ((v6 / rumoca_real_max(v6, v1))).sqrt());
    v8 = (if (v1 > f64::from_bits(0)) { rumoca_real_min(v3, (v0 * rumoca_real_min(f64::from_bits(4627730092099895296), ((v6).portable_powf((f64::from_bits(4607182418800017408) / f64::from_bits(4613937818241073152))) / (((v2).portable_powf((f64::from_bits(4607182418800017408) / f64::from_bits(4613937818241073152))) * v1)).sqrt())))) } else { f64::from_bits(0) });
    v4 = [v7, (if v5 { f64::from_bits(4602678819172646912) } else { f64::from_bits(4607182418800017408) }), operation_1(v8, v7, v5)?];
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_first_grid(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<(f64, f64, f64, f64)> {
    let mut v5: f64;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: [f64; 3usize];
    v9 = operation_2(v0, v1, v2, v3)?;
    v5 = v9[element(1i64, 3usize)?];
    v6 = v9[element(2i64, 3usize)?];
    v7 = v9[element(3i64, 3usize)?];
    v8 = rumoca_real_min(v0, rumoca_real_max(v5, v4));
    Some((v5, v6, v7, v8))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = (if ((v2).abs() > f64::from_bits(0)) { rumoca_real_min(v0, ((f64::from_bits(4576918229304087675) * rumoca_real_max((v1).abs(), v3)) / (v2).abs())) } else { v0 });
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_5(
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
fn operation_6(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_5(v0, v1, f64::from_bits(4636737291354636288))?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_7(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = rumoca_real_max(rumoca_real_min(((f64::from_bits(4616189618054758400) * f64::from_bits(4372995238176751616)) * (v1).abs()), f64::from_bits(4412443251819771522)), (f64::from_bits(4611686018427387904) * operation_6(v0, f64::from_bits(0))?));
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_initial_step(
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
    v5 = v4;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v6 = offset + 1i64;
        v5 = operation_4(v5, v0[element(v6, d0)?], v1[element(v6, d0)?], v2[element(v6, d0)?])?;
    }
    v5 = rumoca_real_max(v5, operation_7(v3, v4)?);
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_9(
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
fn operation_10(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    let mut v5: f64;
    v5 = operation_9(v0, v1, v2, v3)?;
    v4 = (v5 * v5);
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_11(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 * (v1 - v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_12(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = ((v0 / v1)).sqrt();
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_13(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_14(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    let mut v6: f64;
    let mut v7: f64;
    v6 = (v0 / v2);
    v7 = ((v0 - v1) / v2);
    v5 = (v6 * ((v4 * v7) - (v3 * v6)));
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_probe(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: &[f64],
    v4: f64,
    v5: f64,
    v6: f64,
    v7: bool,
) -> Option<(f64, bool)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    let mut v8: f64;
    let mut v9: bool;
    let mut v10: f64;
    let mut v11: f64;
    v10 = (-f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v12 = offset + 1i64;
        v10 = (v10 + operation_10(operation_11(v5, v1[element(v12, d0)?], v2[element(v12, d0)?])?, v0[element(v12, d0)?], v3[element(v12, d0)?], v4)?);
    }
    v8 = operation_12(v10, (i64::try_from(d0).ok()? as f64))?;
    v9 = false;
    if (((!v7) && (v8 > f64::from_bits(4607182418800017408))) && operation_13(v8)?) {
        v11 = (-f64::from_bits(0));
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v13 = offset + 1i64;
            v11 = (v11 + operation_14(v2[element(v13, d0)?], v1[element(v13, d0)?], v3[element(v13, d0)?], v5, v6)?);
        }
        v9 = (operation_13(v11)? && (v11 > f64::from_bits(0)));
    }
    Some((v8, v9))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_16(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = (v0 + ((v1).abs() * (v2 / v3)));
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_jacobian_norm(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[i64],
    v2: &[i64],
    v3: &[f64],
    v4: &mut [f64],
) -> Option<(f64, bool)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d1 { return None; }
    if v4.len() != d0 { return None; }
    let mut v5: f64;
    let mut v6: bool;
    let mut v7: i64;
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v4.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v8 = offset + 1i64;
        v7 = v1[element(v8, d1)?];
        v4[element(v7, d0)?] = operation_16(v4[element(v7, d0)?], v3[element(v8, d1)?], v0[element(v2[element(v8, d1)?], d0)?], v0[element(v7, d0)?])?;
    }
    v5 = f64::from_bits(0);
    v6 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v9 = offset + 1i64;
        v6 = (v6 && operation_13(v4[element(v9, d0)?])?);
        v5 = rumoca_real_max(v5, v4[element(v9, d0)?]);
    }
    Some((v5, v6))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_18(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = (v0 + (v1 * (v2 - v3)));
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_19(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
) -> Option<f64> {
    let mut v6: f64;
    v6 = (operation_9((v0 * (v1 - v2)), v3, v4, v5)?).abs();
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_20(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (if (v0 > f64::from_bits(0)) { rumoca_real_min(v1, (f64::from_bits(4618441417868443648) / v0)) } else { f64::from_bits(0) });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_21(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    v5 = (if ((!operation_0(v1, v2)?) && (((v0 * v4) * v3) > f64::from_bits(4607182418800017408))) { (v0 * v4) } else { f64::from_bits(0) });
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_decay_grid(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: &mut [f64],
    v3: &[f64],
    v4: &[f64],
    v5: f64,
    v6: f64,
    v7: f64,
    v8: f64,
    v9: f64,
    v10: f64,
    v11: f64,
    v12: f64,
    v13: &[i64],
    v14: &[i64],
    v15: &[f64],
) -> Option<(f64, f64)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v13.len() != d1 { return None; }
    if v14.len() != d1 { return None; }
    if v15.len() != d1 { return None; }
    let mut v17: f64;
    let mut v18: f64;
    let mut v19: i64;
    let mut v20: i64;
    let mut v21: bool;
    let mut v22: f64;
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v23 = offset + 1i64;
        v19 = v13[element(v23, d1)?];
        v20 = v14[element(v23, d1)?];
        v2[element(v19, d0)?] = operation_18(v2[element(v19, d0)?], v15[element(v23, d1)?], v1[element(v20, d0)?], v0[element(v20, d0)?])?;
    }
    v21 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v24 = offset + 1i64;
        v21 = (v21 && (operation_19(v7, v3[element(v24, d0)?], v2[element(v24, d0)?], v1[element(v24, d0)?], v4[element(v24, d0)?], v5)? <= v6));
    }
    v22 = operation_20(v9, v10)?;
    v17 = (if ((v21 && (v22 > f64::from_bits(0))) && (v22 >= rumoca_real_max(v11, v12))) { v22 } else { f64::from_bits(0) });
    v22 = operation_21(v11, v8, v5, v9, v6)?;
    v18 = (if (((v17 == f64::from_bits(0)) && (v22 > v12)) && (v22 < v7)) { v22 } else { f64::from_bits(0) });
    Some((v17, v18))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_23(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = (if (((v2 * v3) > f64::from_bits(4607182418800017408)) && (v1 > f64::from_bits(0))) { rumoca_real_min(v2, (v0 * ((f64::from_bits(4611686018427387904) / v1)).sqrt())) } else { v2 });
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_24(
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
    v8 = [(operation_9(v0, v2, v5, v6)?).abs(), (v15 * v15)];
    Some(v8)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_25(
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
    v9 = (((v0 / v1) * ((v0 * v0) / f64::from_bits(4620693217682128896))) * v2);
    v8 = operation_24(v9, (v0 * v4), v3, v3, f64::from_bits(0), v5, v6, v7)?;
    Some(v8)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_26(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<[f64; 2usize]> {
    let mut v4: [f64; 2usize];
    v4 = [rumoca_real_max(v0, v2), (v1 + v3)];
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_27(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    let mut v5: f64;
    v5 = rumoca_real_min(((f64::from_bits(4607182418800017408) / rumoca_real_max(f64::from_bits(4607182418800017408), v1))).portable_powf((f64::from_bits(4607182418800017408) / f64::from_bits(4613937818241073152))), ((f64::from_bits(4607182418800017408) / rumoca_real_max(f64::from_bits(4607182418800017408), v2))).sqrt());
    v4 = operation_1((v0 * v5), v3, true)?;
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_28(
    v0: f64,
    v1: f64,
    v2: bool,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v0 + (if v2 { v1 } else { (v1).abs() }));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_29(
    d0: usize,
    v0: f64,
    v1: f64,
    v2: bool,
    v3: &[f64],
) -> Option<bool> {
    if v3.len() != d0 { return None; }
    let mut v4: bool;
    let mut v5: bool;
    let mut v6: bool;
    v5 = v2;
    v6 = false;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        v5 = (v5 && (v3[element(v7, d0)?] <= f64::from_bits(0)));
        v6 = (v6 || (v3[element(v7, d0)?] < f64::from_bits(0)));
    }
    v4 = ((v0 < v1) || (v5 && v6));
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_quadratic_grid(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[f64],
    v2: &[f64],
    v3: &[f64],
    v4: f64,
    v5: f64,
    v6: f64,
    v7: f64,
    v8: f64,
    v9: f64,
    v10: f64,
    v11: &[i64],
    v12: &[i64],
    v13: &[f64],
    v14: &mut [f64],
) -> Option<(f64, bool)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v11.len() != d1 { return None; }
    if v12.len() != d1 { return None; }
    if v13.len() != d1 { return None; }
    if v14.len() != d0 { return None; }
    let mut v15: f64;
    let mut v16: bool;
    let mut v17: i64;
    let mut v18: i64;
    let mut v19: [f64; 2usize];
    let mut v20: [f64; 2usize];
    let mut v21: bool;
    v15 = operation_23(v6, v7, v10, v8)?;
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v14.fill(f64::from_bits(0));
    if (v15 < v10) {
        for offset in 0i64..i64::try_from(d1).ok()? {
            let v22 = offset + 1i64;
            v17 = v11[element(v22, d1)?];
            v18 = v12[element(v22, d1)?];
            v14[element(v17, d0)?] = operation_18(v14[element(v17, d0)?], v13[element(v22, d1)?], v2[element(v18, d0)?], v1[element(v18, d0)?])?;
        }
        v20 = [f64::from_bits(0), f64::from_bits(0)];
        v21 = true;
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v23 = offset + 1i64;
            v19 = operation_25(v15, v6, v14[element(v23, d0)?], v0[element(v23, d0)?], v1[element(v23, d0)?], v3[element(v23, d0)?], v4, v5)?;
            v21 = (v21 && operation_13(v19[element(1i64, 2usize)?])?);
            v20 = operation_26(v20[element(1i64, 2usize)?], v20[element(2i64, 2usize)?], v19[element(1i64, 2usize)?], v19[element(2i64, 2usize)?])?;
        }
        v15 = (if (v21 && operation_13(v20[element(2i64, 2usize)?])?) { operation_27(v15, v20[element(1i64, 2usize)?], operation_12(v20[element(2i64, 2usize)?], (i64::try_from(d0).ok()? as f64))?, v9)? } else { f64::from_bits(0) });
    }
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v14.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v24 = offset + 1i64;
        v17 = v11[element(v24, d1)?];
        v14[element(v17, d0)?] = operation_28(v14[element(v17, d0)?], v13[element(v24, d1)?], (v17 == v12[element(v24, d1)?]))?;
    }
    v16 = operation_29(d0, v15, v10, true, v14)?;
    Some((v15, v16))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_31(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: bool,
    v5: bool,
    v6: bool,
) -> Option<[f64; 3usize]> {
    let mut v7: [f64; 3usize];
    v7 = [(if (v4 && (!v5)) { (v0 + (v3).abs()) } else { v0 }), (if (v5 && (!v4)) { rumoca_real_max(v1, (v3).abs()) } else { v1 }), (if (v4 || v5) { v2 } else { (v2 + (if v6 { v3 } else { (v3).abs() })) })];
    Some(v7)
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
    let mut v5: f64;
    let mut v6: bool;
    v5 = (f64::from_bits(4602678819172646912) * v0);
    v6 = ((v1 * v2) < (v5 * (v5 - v3)));
    v4 = (if v6 { (f64::from_bits(4602678819172646912) / v0) } else { f64::from_bits(0) });
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_expansion(
    (d0, d1): (usize, usize),
    v0: &[f64],
    v1: &[i64],
    v2: &[i64],
    v3: &[f64],
    v4: &mut [f64],
) -> Option<(i64, f64)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != d1 { return None; }
    if v3.len() != d1 { return None; }
    if v4.len() != d0 { return None; }
    let mut v5: i64;
    let mut v6: f64;
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: f64;
    let mut v10: f64;
    let mut v11: f64;
    let mut v12: [f64; 3usize];
    let mut v13: f64;
    v9 = f64::from_bits(0);
    v5 = 0i64;
    v6 = f64::from_bits(0);
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v4.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v14 = offset + 1i64;
        if (((v1[element(v14, d1)?] == v2[element(v14, d1)?]) && (v3[element(v14, d1)?] > f64::from_bits(0))) && (v3[element(v14, d1)?] >= v9)) {
            v9 = v3[element(v14, d1)?];
            v5 = v1[element(v14, d1)?];
        }
    }
    if (v5 > 0i64) {
        v10 = f64::from_bits(0);
        v11 = f64::from_bits(0);
        for offset in 0i64..i64::try_from(d1).ok()? {
            let v15 = offset + 1i64;
            v7 = v1[element(v15, d1)?];
            v8 = v2[element(v15, d1)?];
            v12 = operation_31(v10, v11, v4[element(v7, d0)?], v3[element(v15, d1)?], (v7 == v5), (v8 == v5), (v7 == v8))?;
            v10 = v12[element(1i64, 3usize)?];
            v11 = v12[element(2i64, 3usize)?];
            v4[element(v7, d0)?] = v12[element(3i64, 3usize)?];
        }
        v13 = f64::from_bits(0);
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v16 = offset + 1i64;
            v13 = rumoca_real_max(v13, v4[element(v16, d0)?]);
        }
        v6 = operation_32(v9, v10, v11, v13)?;
        if (!((v6 > f64::from_bits(0)) && operation_13(v6)?)) {
            v5 = 0i64;
            v6 = f64::from_bits(0);
        }
    }
    Some((v5, v6))
}
