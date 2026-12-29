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
pub(crate) fn array_limits(
) -> Option<(f64, i64, i64)> {
    let mut v0: f64;
    let mut v1: i64;
    let mut v2: i64;
    v0 = f64::from_bits(4427486594234968593);
    v1 = 8i64;
    v2 = 4i64;
    Some((v0, v1, v2))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_stage_times(
    v0: f64,
    v1: f64,
) -> Option<[f64; 6usize]> {
    let mut v2: [f64; 6usize];
    v2 = [(v0 + (v1 * (f64::from_bits(4607182418800017408) / f64::from_bits(4617315517961601024)))), (v0 + (v1 * (f64::from_bits(4613937818241073152) / f64::from_bits(4621819117588971520)))), (v0 + (v1 * (f64::from_bits(4616189618054758400) / f64::from_bits(4617315517961601024)))), (v0 + (v1 * (f64::from_bits(4620693217682128896) / f64::from_bits(4621256167635550208)))), (v0 + v1), (v0 + v1)];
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
    v3 = (v0 + (v1 * v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_3(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    v5 = ((((((f64::from_bits(4630122629401935872) / f64::from_bits(4645463015632666624)) * v0) + ((f64::from_bits(4647503709213818880) / f64::from_bits(4652609841213210624)) * v1)) + ((f64::from_bits(4638496509959077888) / f64::from_bits(4640959416005296128)) * v2)) + ((-(f64::from_bits(4657027678933614592) / f64::from_bits(4664181101583925248))) * v3)) + ((f64::from_bits(4622382067542392832) / f64::from_bits(4635611391447793664)) * v4));
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_stage_point(
    d0: usize,
    v0: &[f64],
    v1: f64,
    v2: &[f64],
    v3: i64,
    v4: &mut [f64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v2.len() != d0.checked_mul(7usize)? { return None; }
    if v4.len() != d0 { return None; }
    if usize::try_from(i64::try_from(d0).ok()?).ok()? != d0 { return None; }
    v4.fill(f64::from_bits(0));
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v5 = offset + 1i64;
        if (v3 == 2i64) {
            v4[element(v5, d0)?] = (v0[element(v5, d0)?] + (v1 * ((f64::from_bits(4607182418800017408) / f64::from_bits(4617315517961601024)) * v2[column(1i64, d0, 7usize)?][element(v5, d0)?])));
        } else if (v3 == 3i64) {
            v4[element(v5, d0)?] = (v0[element(v5, d0)?] + (v1 * (((f64::from_bits(4613937818241073152) / f64::from_bits(4630826316843712512)) * v2[column(1i64, d0, 7usize)?][element(v5, d0)?]) + ((f64::from_bits(4621256167635550208) / f64::from_bits(4630826316843712512)) * v2[column(2i64, d0, 7usize)?][element(v5, d0)?]))));
        } else if (v3 == 4i64) {
            v4[element(v5, d0)?] = (v0[element(v5, d0)?] + (v1 * ((((f64::from_bits(4631389266797133824) / f64::from_bits(4631530004285489152)) * v2[column(1i64, d0, 7usize)?][element(v5, d0)?]) + ((-(f64::from_bits(4633078116657397760) / f64::from_bits(4624633867356078080))) * v2[column(2i64, d0, 7usize)?][element(v5, d0)?])) + ((f64::from_bits(4629700416936869888) / f64::from_bits(4621256167635550208)) * v2[column(3i64, d0, 7usize)?][element(v5, d0)?]))));
        } else if (v3 == 5i64) {
            v4[element(v5, d0)?] = (v0[element(v5, d0)?] + (v1 * (((((f64::from_bits(4671054148769153024) / f64::from_bits(4663935910490931200)) * v2[column(1i64, d0, 7usize)?][element(v5, d0)?]) + ((-(f64::from_bits(4672700117675933696) / f64::from_bits(4657027678933614592))) * v2[column(2i64, d0, 7usize)?][element(v5, d0)?])) + ((f64::from_bits(4679090479256567808) / f64::from_bits(4663935910490931200)) * v2[column(3i64, d0, 7usize)?][element(v5, d0)?])) + ((-(f64::from_bits(4641663103447072768) / f64::from_bits(4649623567632171008))) * v2[column(4i64, d0, 7usize)?][element(v5, d0)?]))));
        } else if (v3 == 6i64) {
            v4[element(v5, d0)?] = (v0[element(v5, d0)?] + (v1 * ((((((f64::from_bits(4666182762502291456) / f64::from_bits(4659184920747311104)) * v2[column(1i64, d0, 7usize)?][element(v5, d0)?]) + ((-(f64::from_bits(4644952842237378560) / f64::from_bits(4629841154425225216))) * v2[column(2i64, d0, 7usize)?][element(v5, d0)?])) + ((f64::from_bits(4676655610756857856) / f64::from_bits(4662491152212033536)) * v2[column(3i64, d0, 7usize)?][element(v5, d0)?])) + ((f64::from_bits(4632092954238910464) / f64::from_bits(4640396466051874816)) * v2[column(4i64, d0, 7usize)?][element(v5, d0)?])) + ((-(f64::from_bits(4662332822537633792) / f64::from_bits(4670857336187781120))) * v2[column(5i64, d0, 7usize)?][element(v5, d0)?]))));
        } else {
            v4[element(v5, d0)?] = operation_2(v0[element(v5, d0)?], v1, operation_3(v2[column(1i64, d0, 7usize)?][element(v5, d0)?], v2[column(3i64, d0, 7usize)?][element(v5, d0)?], v2[column(4i64, d0, 7usize)?][element(v5, d0)?], v2[column(5i64, d0, 7usize)?][element(v5, d0)?], v2[column(6i64, d0, 7usize)?][element(v5, d0)?])?)?;
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_5(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<f64> {
    let mut v4: f64;
    v4 = rumoca_real_max((v2 + (v3 * rumoca_real_max((v0).abs(), (v1).abs()))), f64::from_bits(4503599627370496));
    Some(v4)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (((v0 - v1)).abs() / v2);
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_7(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: f64,
) -> Option<f64> {
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    v7 = ((((v3 - v2)).abs() + ((v4 - v3)).abs()) + ((v5 - v4)).abs());
    v8 = rumoca_real_max(f64::from_bits(0), (((v1 - v2)).abs() - v7));
    v6 = (v0 * operation_3(v8, f64::from_bits(0), f64::from_bits(0), f64::from_bits(0), f64::from_bits(0))?);
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_8(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_estimate(
    d0: usize,
    v0: &[f64],
    v1: &[f64],
    v2: f64,
    v3: &[f64],
    v4: &[f64],
    v5: f64,
    v6: bool,
) -> Option<(f64, f64, bool)> {
    if v0.len() != d0 { return None; }
    if v1.len() != d0 { return None; }
    if v3.len() != d0.checked_mul(7usize)? { return None; }
    if v4.len() != d0 { return None; }
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: bool;
    let mut v10: f64;
    let mut v11: f64;
    let mut v12: f64;
    let mut v13: f64;
    v7 = f64::from_bits(0);
    v8 = f64::from_bits(0);
    v9 = true;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v14 = offset + 1i64;
        v10 = (v0[element(v14, d0)?] + (v2 * (((((((f64::from_bits(4662416385421344768) / f64::from_bits(4678149297303191552)) * v3[column(1i64, d0, 7usize)?][element(v14, d0)?]) + ((f64::from_bits(4665046417234984960) / f64::from_bits(4670318300612263936)) * v3[column(3i64, d0, 7usize)?][element(v14, d0)?])) + ((f64::from_bits(4645621345307066368) / f64::from_bits(4648840715353194496)) * v3[column(4i64, d0, 7usize)?][element(v14, d0)?])) + ((-(f64::from_bits(4681065270859530240) / f64::from_bits(4689571024092528640))) * v3[column(5i64, d0, 7usize)?][element(v14, d0)?])) + ((f64::from_bits(4640783494144851968) / f64::from_bits(4656836363910381568)) * v3[column(6i64, d0, 7usize)?][element(v14, d0)?])) + ((f64::from_bits(4607182418800017408) / f64::from_bits(4630826316843712512)) * v3[column(7i64, d0, 7usize)?][element(v14, d0)?]))));
        v11 = operation_5(v0[element(v14, d0)?], v1[element(v14, d0)?], v4[element(v14, d0)?], v5)?;
        v12 = operation_6(v1[element(v14, d0)?], v10, v11)?;
        v13 = (if v6 { (operation_7(v2, v3[column(1i64, d0, 7usize)?][element(v14, d0)?], v3[column(2i64, d0, 7usize)?][element(v14, d0)?], v3[column(3i64, d0, 7usize)?][element(v14, d0)?], v3[column(4i64, d0, 7usize)?][element(v14, d0)?], v3[column(7i64, d0, 7usize)?][element(v14, d0)?])? / v11) } else { f64::from_bits(0) });
        v9 = ((v9 && operation_8(v12)?) && operation_8(v13)?);
        v7 = rumoca_real_max(v7, v12);
        v8 = rumoca_real_max(v8, v13);
    }
    Some((v7, v8, v9))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_10(
    v0: f64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = (v0 <= f64::from_bits(4607182418800017408));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_11(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
) -> Option<f64> {
    let mut v5: f64;
    let mut v6: f64;
    v6 = (if (v0 > f64::from_bits(0)) { v0 } else { f64::from_bits(4607182418800017408) });
    v5 = (if (v0 > f64::from_bits(0)) { rumoca_real_min(v4, rumoca_real_max(v3, (v2 * (v6).portable_powf(v1)))) } else { v4 });
    Some(v5)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_12(
    v0: f64,
    v1: i64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = operation_11(v0, (-(f64::from_bits(4607182418800017408) / (v1 as f64))), f64::from_bits(4606281698874543309), f64::from_bits(4596373779694328218), f64::from_bits(4617315517961601024))?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_adapt(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<(f64, bool)> {
    let mut v4: f64;
    let mut v5: bool;
    let mut v6: f64;
    v5 = (operation_10(v1)? && operation_10(v2)?);
    v6 = operation_12(v1, 5i64)?;
    if (v2 > f64::from_bits(4607182418800017408)) {
        v6 = rumoca_real_min(v6, operation_12(v2, 1i64)?);
    }
    v4 = rumoca_real_max(v3, (v0 * v6));
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_propose(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<(f64, bool)> {
    let mut v4: f64;
    let mut v5: bool;
    let mut v6: f64;
    v6 = (v1 - v0);
    v4 = rumoca_real_min(v2, v6);
    v5 = (((v4 > f64::from_bits(0)) && ((v0 + v4) > v0)) && ((v4 >= v3) || (v4 >= v6)));
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_discard(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = rumoca_real_min((v2 * f64::from_bits(4598175219545276416)), (v1 - v0));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_retake(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<(f64, bool)> {
    let mut v4: f64;
    let mut v5: bool;
    v4 = rumoca_real_max(v3, (v1 * rumoca_real_min(v2, f64::from_bits(4602678819172646912))));
    v5 = ((v4 < v1) && ((v0 + v4) > v0));
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_17(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    let mut v4: f64;
    v4 = ((v0 - v1) / v2);
    v3 = (v4 * v4);
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_18(
    v0: f64,
    v1: f64,
    v2: f64,
) -> Option<f64> {
    let mut v3: f64;
    v3 = (v1 - ((v0 * v0) * v2));
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_19(
    d0: usize,
    v0: f64,
    v1: &[f64],
    v2: &[f64],
    v3: &[f64],
    v4: &[f64],
    v5: &[f64],
) -> Option<bool> {
    if v1.len() != d0 { return None; }
    if v2.len() != d0 { return None; }
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v5.len() != d0 { return None; }
    let mut v6: bool;
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: f64;
    v7 = f64::from_bits(0);
    v8 = f64::from_bits(0);
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v10 = offset + 1i64;
        v7 = (v7 + operation_17(v1[element(v10, d0)?], v2[element(v10, d0)?], v5[element(v10, d0)?])?);
        v8 = (v8 + operation_17(v3[element(v10, d0)?], v4[element(v10, d0)?], v5[element(v10, d0)?])?);
    }
    v9 = operation_18(v0, v7, v8)?;
    v6 = ((!operation_8(v9)?) || (v9 < f64::from_bits(0)));
    Some(v6)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_observe(
    d0: usize,
    v0: i64,
    v1: i64,
    v2: f64,
    v3: &[f64],
    v4: &[f64],
    v5: &[f64],
    v6: &[f64],
    v7: &[f64],
) -> Option<(i64, i64, bool)> {
    if v3.len() != d0 { return None; }
    if v4.len() != d0 { return None; }
    if v5.len() != d0 { return None; }
    if v6.len() != d0 { return None; }
    if v7.len() != d0 { return None; }
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: bool;
    let mut v11: i64;
    let mut v12: i64;
    v11 = 8i64;
    v12 = 3i64;
    if (v0 > 0i64) {
        v8 = (v0).checked_sub(1i64)?;
        v9 = v1;
    } else if operation_19(d0, v2, v3, v4, v5, v6, v7)? {
        v8 = 0i64;
        v9 = ((v1).checked_add(1i64)?).min(v12);
    } else {
        v8 = (v11).checked_sub(1i64)?;
        v9 = 0i64;
    }
    v10 = (v9 >= v12);
    Some((v8, v9, v10))
}
