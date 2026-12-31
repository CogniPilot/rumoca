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
    v0: f64,
    v1: f64,
    v2: f64,
) -> f64 {
    let mut v3: f64;
    v3 = (v0 + (v1 * v2));
    v3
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
            v2[element(v4, d0)?] = operation_0(v2[element(v4, d0)?], v0[column(v3, d0, d1)?][element(v4, d0)?], v1[element(v3, d1)?]);
        }
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_add_outer_product(
    (d0, d1): (usize, usize),
    v0: &mut [f64],
    v1: &[f64],
    v2: &[f64],
) -> Option<()> {
    if v0.len() != d0.checked_mul(d1)? { return None; }
    if v1.len() != d0 { return None; }
    if v2.len() != d1 { return None; }
    for offset in 0i64..i64::try_from(d1).ok()? {
        let v4 = offset + 1i64;
        for offset in 0i64..i64::try_from(d0).ok()? {
            let v5 = offset + 1i64;
            v0[column(v4, d0, d1)?][element(v5, d0)?] = operation_0(v0[column(v4, d0, d1)?][element(v5, d0)?], v1[element(v5, d0)?], v2[element(v4, d1)?]);
        }
    }
    Some(())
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
        v2 = operation_0(v2, v0[element(v3, d0)?], v1[element(v3, d0)?]);
    }
    Some(v2)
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
        v3 = operation_0(v3, v0[element(v2, d0)? + element(v4, d1)? * d0], v1[element(v4, d1)?]);
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_5(
    v0: [f64; 8usize],
    v1: [f64; 8usize],
    v2: [f64; 8usize],
) -> Option<[f64; 8usize]> {
    let mut v3: [f64; 8usize];
    v3 = v0;
    for offset in 0i64..8i64 {
        let v4 = offset + 1i64;
        v3[element(v4, 8usize)?] = operation_0(v3[element(v4, 8usize)?], v1[element(v4, 8usize)?], v2[element(v4, 8usize)?]);
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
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
    v4 = operation_5(v0, <[f64; 8usize]>::try_from(v1.get(usize::try_from(v2).ok()?.checked_sub(1)?..usize::try_from((v2).checked_add(7i64)?).ok()?)?).ok()?, v5)?;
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
        v3 = operation_6(d0, v3, &v0[column(v4, d0, d1)?], v2, v1[element(v4, d1)?])?;
    }
    Some(v3)
}
