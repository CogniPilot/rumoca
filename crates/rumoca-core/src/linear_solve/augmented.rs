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
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0).abs() <= f64::from_bits(9218868437227405311));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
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
fn operation_2(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 / v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_3(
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
        for offset in 0i64..v4 {
            let v9 = offset + 1i64;
            v5 = v9;
            v6 = v0[column(v9, d0, d1)?][element(v9, d0)?];
            for v10 in v9..=v4 {
                if (!operation_0(v0[column(v10, d0, d1)?][element(v9, d0)?])?) {
                    v2 = false;
                } else if operation_1(v0[column(v10, d0, d1)?][element(v9, d0)?], v6, true)? {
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
                v0[column(v9, d0, d1)?][element(v12, d0)?] = operation_2(v0[column(v9, d0, d1)?][element(v12, d0)?], v6)?;
            }
            for offset in 0i64..v4 {
                let v13 = offset + 1i64;
                if (v13 != v9) {
                    v8 = v0[column(v13, d0, d1)?][element(v9, d0)?];
                    for v14 in v9..=v3 {
                        v0[column(v13, d0, d1)?][element(v14, d0)?] = operation_3(v0[column(v13, d0, d1)?][element(v14, d0)?], v8, v0[column(v9, d0, d1)?][element(v14, d0)?])?;
                    }
                }
            }
        }
        for offset in 0i64..v4 {
            let v15 = offset + 1i64;
            for offset in ((v4).checked_add(1i64)?).checked_sub(1i64)?..v3 {
                let v16 = offset + 1i64;
                if (!operation_0(v0[column(v15, d0, d1)?][element(v16, d0)?])?) {
                    v2 = false;
                }
            }
        }
    }
    Some(v2)
}
