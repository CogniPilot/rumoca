// Generated from Rumoca.IO by numerics_codegen.

#[inline]
fn element(index: i64, extent: usize) -> Option<usize> {
    let offset = usize::try_from(index).ok()?.checked_sub(1)?;
    (offset < extent).then_some(offset)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_skip_white_space(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    let mut v3: i64;
    v3 = v1;
    if (((v1 >= 1i64) && ((v1).checked_sub(1i64)? <= v2)) && (v2 <= i64::try_from(d0).ok()?)) {
        for v4 in v1..=v2 {
            if ((v0[element(v4, d0)?] != 32i64) && ((v0[element(v4, d0)?] < 9i64) || (v0[element(v4, d0)?] > 13i64))) {
                break;
            }
            v3 = (v4).checked_add(1i64)?;
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    let mut v3: i64;
    v3 = (if (((v1 >= 1i64) && (v1 <= v2)) && (v1 <= i64::try_from(d0).ok()?)) { v0[element(v1, d0)?] } else { (1i64).checked_neg()? });
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_2(
    v0: i64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0 == 43i64) || (v0 == 45i64));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_3(
    v0: i64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0 >= 48i64) && (v0 <= 57i64));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_4(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
) -> Option<i64> {
    if v0.len() != d0 { return None; }
    let mut v3: i64;
    v3 = v1;
    if (((v1 >= 1i64) && ((v1).checked_sub(1i64)? <= v2)) && (v2 <= i64::try_from(d0).ok()?)) {
        for v4 in v1..=v2 {
            if (!operation_3(v0[element(v4, d0)?])?) {
                break;
            }
            v3 = (v4).checked_add(1i64)?;
        }
    }
    Some(v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_5(
    v0: i64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = ((v0 == 69i64) || (v0 == 101i64));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_6(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
    v3: i64,
) -> Option<(i64, bool)> {
    if v0.len() != d0 { return None; }
    let mut v4: i64;
    let mut v5: bool;
    let mut v6: i64;
    v4 = 0i64;
    v5 = false;
    if (((v1 >= 1i64) && (v1 <= v2)) && (v2 <= i64::try_from(d0).ok()?)) {
        v5 = true;
        for v7 in v1..=v2 {
            v6 = (v0[element(v7, d0)?]).checked_sub(48i64)?;
            if (((!operation_3(v0[element(v7, d0)?])?) || (v6 > v3)) || (v4 > ((v3).checked_sub(v6)?).checked_div(10i64)?)) {
                v5 = false;
                v4 = 0i64;
                break;
            }
            v4 = ((10i64).checked_mul(v4)?).checked_add(v6)?;
        }
    }
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_scan_integer(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: bool,
    v3: i64,
    v4: i64,
) -> Option<(i64, i64, bool)> {
    if v0.len() != d0 { return None; }
    let mut v5: i64;
    let mut v6: i64;
    let mut v7: bool;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: i64;
    let mut v13: i64;
    let mut v14: bool;
    v5 = v1;
    v6 = 0i64;
    v7 = false;
    v8 = array_skip_white_space(d0, v0, v1, v3)?;
    v9 = operation_1(d0, v0, v8, v3)?;
    v10 = (v8).checked_add((if operation_2(v9)? { 1i64 } else { 0i64 }))?;
    v11 = operation_4(d0, v0, v10, v3)?;
    v12 = operation_1(d0, v0, v11, v3)?;
    if (((((!(v2 && operation_2(v9)?)) && (v10 < v11)) && ((v11).checked_sub(v8)? < 100i64)) && (v12 != 46i64)) && (!operation_5(v12)?)) {
        let a0: &[i64] = v0;
        let a1 = v10;
        let a2 = (v11).checked_sub(1i64)?;
        let a3 = v4;
        (v13, v14) = operation_6(d0, a0, a1, a2, a3)?;
        v7 = (!v14);
        if v14 {
            v6 = (if (v9 == 45i64) { (v13).checked_neg()? } else { v13 });
            v5 = v11;
        }
    }
    Some((v5, v6, v7))
}
