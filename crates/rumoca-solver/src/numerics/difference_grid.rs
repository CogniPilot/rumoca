// Generated from Rumoca.DifferentialEquations by numerics_codegen.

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
    v2: [f64; 2usize],
) -> Option<[f64; 2usize]> {
    let mut v3: [f64; 2usize];
    let mut v4: f64;
    v4 = (v0 + (v1 - f64::from_bits(4607182418800017408)));
    v3 = [((v4 * v2[element(1i64, 2usize)?]) / v1), ((v2[element(1i64, 2usize)?] + (v4 * v2[element(2i64, 2usize)?])) / v1)];
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_weights(
    v0: i64,
    v1: f64,
    v2: &mut [f64],
) -> Option<()> {
    if v2.len() != 2usize.checked_mul(5usize)? { return None; }
    let mut v3: [f64; 2usize];
    v3 = [f64::from_bits(4607182418800017408), f64::from_bits(0)];
    if usize::try_from(2i64).ok()? != 2usize { return None; }
    if usize::try_from(5i64).ok()? != 5usize { return None; }
    v2.fill(f64::from_bits(0));
    for offset in 0i64..v0 {
        let v4 = offset + 1i64;
        v3 = operation_0(v1, (v4 as f64), v3)?;
        v2[column(v4, 2usize, 5usize)?][element(1i64, 2usize)?] = v3[element(1i64, 2usize)?];
        v2[column(v4, 2usize, 5usize)?][element(2i64, 2usize)?] = v3[element(2i64, 2usize)?];
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_regrid(
    v0: i64,
    v1: f64,
    v2: f64,
    v3: &mut [f64],
) -> Option<()> {
    if v3.len() != 5usize.checked_mul(5usize)? { return None; }
    let mut v4: f64;
    let mut v5 = vec![0.0_f64; 2usize.checked_mul(5usize)?];
    let mut v6: i64;
    v4 = (v1 / v2);
    if usize::try_from(5i64).ok()? != 5usize { return None; }
    if usize::try_from(5i64).ok()? != 5usize { return None; }
    v3.fill(f64::from_bits(0));
    for offset in 0i64..v0 {
        let v7 = offset + 1i64;
        let a0 = v0;
        let a1 = (-((v7 as f64) * v4));
        array_weights(a0, a1, &mut v5)?;
        for offset in 0i64..v0 {
            let v8 = offset + 1i64;
            v3[column(v8, 5usize, 5usize)?][element(v7, 5usize)?] = v5[column(v8, 2usize, 5usize)?][element(1i64, 2usize)?];
        }
    }
    for offset in 0i64..v0 {
        let v9 = offset + 1i64;
        for offset in -1i64..(v0).checked_sub(v9)? {
            let v10 = offset + 1i64;
            v6 = (v0).checked_sub(v10)?;
            for offset in 0i64..v0 {
                let v11 = offset + 1i64;
                if (v6 == 1i64) {
                    v3[column(v11, 5usize, 5usize)?][element(v6, 5usize)?] = (f64::from_bits(0) - v3[column(v11, 5usize, 5usize)?][element(v6, 5usize)?]);
                } else {
                    v3[column(v11, 5usize, 5usize)?][element(v6, 5usize)?] = (v3[column(v11, 5usize, 5usize)?][element((v6).checked_sub(1i64)?, 5usize)?] - v3[column(v11, 5usize, 5usize)?][element(v6, 5usize)?]);
                }
            }
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_transform_row(
    v0: i64,
    v1: &[f64],
    v2: [f64; 8usize],
) -> Option<[f64; 8usize]> {
    if v1.len() != 5usize.checked_mul(5usize)? { return None; }
    let mut v3: [f64; 8usize];
    if usize::try_from(8i64).ok()? != 8usize { return None; }
    v3 = [f64::from_bits(0); 8usize];
    v3[element(1i64, 8usize)?] = v2[element(1i64, 8usize)?];
    for offset in 0i64..v0 {
        let v4 = offset + 1i64;
        for offset in 0i64..v0 {
            let v5 = offset + 1i64;
            v3[element((v4).checked_add(1i64)?, 8usize)?] = (v3[element((v4).checked_add(1i64)?, 8usize)?] + (v1[column(v5, 5usize, 5usize)?][element(v4, 5usize)?] * v2[element((v5).checked_add(1i64)?, 8usize)?]));
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    v0: [f64; 2usize],
    v1: f64,
    v2: f64,
) -> Option<[f64; 2usize]> {
    let mut v3: [f64; 2usize];
    v3 = [(v0[element(1i64, 2usize)?] + v1), (v0[element(2i64, 2usize)?] + (v2 * v1))];
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_predict(
    v0: i64,
    v1: [f64; 8usize],
    v2: [f64; 5usize],
) -> Option<[f64; 2usize]> {
    let mut v3: [f64; 2usize];
    let mut v4: i64;
    v3 = [f64::from_bits(0), f64::from_bits(0)];
    for offset in 0i64..v0 {
        let v5 = offset + 1i64;
        v4 = ((v0).checked_add(1i64)?).checked_sub(v5)?;
        v3 = operation_4(v3, v1[element((v4).checked_add(1i64)?, 8usize)?], v2[element(v4, 5usize)?])?;
    }
    v3[element(1i64, 2usize)?] = (v1[element(1i64, 8usize)?] + v3[element(1i64, 2usize)?]);
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_interpolate(
    v0: i64,
    v1: f64,
    v2: [f64; 8usize],
    v3: &[f64],
    v4: f64,
) -> Option<f64> {
    if v3.len() != 2usize.checked_mul(5usize)? { return None; }
    let mut v5: f64;
    v5 = (if (v4 < f64::from_bits(4602678819172646912)) { (v1 + (v4 * v2[element(2i64, 8usize)?])) } else { (v2[element(1i64, 8usize)?] + (v3[column(1i64, 2usize, 5usize)?][element(1i64, 2usize)?] * v2[element(2i64, 8usize)?])) });
    for offset in 1i64..v0 {
        let v6 = offset + 1i64;
        v5 = (v5 + (v3[column(v6, 2usize, 5usize)?][element(1i64, 2usize)?] * v2[element((v6).checked_add(1i64)?, 8usize)?]));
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
    v2 = (v0 + v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_extend(
    v0: i64,
    v1: bool,
    v2: [f64; 8usize],
    v3: f64,
    v4: f64,
    v5: &[f64],
) -> Option<([f64; 8usize], f64, f64)> {
    if v5.len() != 2usize.checked_mul(5usize)? { return None; }
    let mut v6: [f64; 8usize];
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: i64;
    v6 = v2;
    v6[element((v0).checked_add(3i64)?, 8usize)?] = (v3 - v6[element((v0).checked_add(2i64)?, 8usize)?]);
    v6[element((v0).checked_add(2i64)?, 8usize)?] = v3;
    for offset in 0i64..v0 {
        let v10 = offset + 1i64;
        v9 = ((v0).checked_add(2i64)?).checked_sub(v10)?;
        v6[element(v9, 8usize)?] = (v6[element(v9, 8usize)?] + v6[element((v9).checked_add(1i64)?, 8usize)?]);
    }
    if v1 {
        v6[element(3i64, 8usize)?] = operation_7(v6[element(3i64, 8usize)?], v3)?;
    }
    v6[element(1i64, 8usize)?] = v4;
    v7 = array_interpolate(v0, v2[element(1i64, 8usize)?], v6, v5, f64::from_bits(4602678819172646912))?;
    v8 = (-f64::from_bits(0));
    for offset in 0i64..v0 {
        let v11 = offset + 1i64;
        v8 = (v8 + (v5[column(v11, 2usize, 5usize)?][element(2i64, 2usize)?] * v6[element((v11).checked_add(1i64)?, 8usize)?]));
    }
    Some((v6, v7, v8))
}
