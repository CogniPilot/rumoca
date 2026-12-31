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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_8(
    v0: i64,
) -> Option<bool> {
    let mut v1: bool;
    v1 = (((v0 >= 65i64) && (v0 <= 90i64)) || ((v0 >= 97i64) && (v0 <= 122i64)));
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_scan_identifier(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
) -> Option<(i64, i64, i64)> {
    if v0.len() != d0 { return None; }
    let mut v3: i64;
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: i64;
    v3 = v1;
    v4 = v1;
    v5 = 0i64;
    v6 = array_skip_white_space(d0, v0, v1, v2)?;
    if ((((v6 >= 1i64) && (v6 <= v2)) && (v2 <= i64::try_from(d0).ok()?)) && operation_8(operation_1(d0, v0, v6, v2)?)?) {
        v4 = v6;
        v3 = (v6).checked_add(1i64)?;
        for offset in ((v6).checked_add(1i64)?).checked_sub(1i64)?..v2 {
            let v7 = offset + 1i64;
            if (!((operation_8(v0[element(v7, d0)?])? || operation_3(v0[element(v7, d0)?])?) || (v0[element(v7, d0)?] == 95i64))) {
                break;
            }
            v3 = (v7).checked_add(1i64)?;
        }
        v5 = (v3).checked_sub(v4)?;
    }
    Some((v3, v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_scan_string(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
) -> Option<(i64, i64, i64)> {
    if v0.len() != d0 { return None; }
    let mut v3: i64;
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: i64;
    v3 = v1;
    v4 = v1;
    v5 = 0i64;
    v6 = array_skip_white_space(d0, v0, v1, v2)?;
    if ((((v6 >= 1i64) && (v6 <= v2)) && (v2 <= i64::try_from(d0).ok()?)) && (operation_1(d0, v0, v6, v2)? == 34i64)) {
        for offset in ((v6).checked_add(1i64)?).checked_sub(1i64)?..v2 {
            let v7 = offset + 1i64;
            if ((v0[element(v7, d0)?] == 0i64) || ((v7 == (v6).checked_add(1i64)?) && (v0[element(v7, d0)?] == 34i64))) {
                break;
            }
            if ((v0[element(v7, d0)?] == 34i64) && (v0[element((v7).checked_sub(1i64)?, d0)?] != 92i64)) {
                v4 = (v6).checked_add(1i64)?;
                v5 = (v7).checked_sub(v4)?;
                v3 = (v7).checked_add(1i64)?;
                break;
            }
        }
    }
    Some((v3, v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_11(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
) -> Option<(i64, i64)> {
    if v0.len() != d0 { return None; }
    let mut v3: i64;
    let mut v4: i64;
    let mut v5: i64;
    let mut v6: i64;
    v4 = 0i64;
    v5 = operation_1(d0, v0, v1, v2)?;
    v6 = (v1).checked_add((if operation_2(v5)? { 1i64 } else { 0i64 }))?;
    v3 = 0i64;
    if (((v6 >= 1i64) && ((v6).checked_sub(1i64)? <= v2)) && (v2 <= i64::try_from(d0).ok()?)) {
        for v7 in v6..=v2 {
            if (!operation_3(v0[element(v7, d0)?])?) {
                break;
            }
            v4 = (1000i64).min((((10i64).checked_mul(v4)?).checked_add(v0[element(v7, d0)?])?).checked_sub(48i64)?);
            v3 = (v7).checked_add(1i64)?;
        }
    }
    if (v5 == 45i64) {
        v4 = (v4).checked_neg()?;
    }
    Some((v3, v4))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_12(
    v0: [i64; 54usize],
    v1: [i64; 54usize],
) -> Option<i64> {
    let mut v2: i64;
    v2 = 0i64;
    for offset in (0i64..54i64).rev() {
        let v3 = offset + 1i64;
        if (v0[element(v3, 54usize)?] != v1[element(v3, 54usize)?]) {
            v2 = (if (v0[element(v3, 54usize)?] > v1[element(v3, 54usize)?]) { 1i64 } else { (1i64).checked_neg()? });
            break;
        }
    }
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_13(
    v0: [i64; 54usize],
) -> Option<([i64; 54usize], bool)> {
    let mut v1: [i64; 54usize];
    let mut v2: bool;
    let mut v3: i64;
    let mut v4: i64;
    if usize::try_from(54i64).ok()? != 54usize { return None; }
    v1 = [0i64; 54usize];
    v3 = 0i64;
    for offset in 0i64..54i64 {
        let v5 = offset + 1i64;
        v4 = ((2i64).checked_mul(v0[element(v5, 54usize)?])?).checked_add(v3)?;
        v3 = (if (v4 >= 100000000i64) { 1i64 } else { 0i64 });
        v1[element(v5, 54usize)?] = (v4).checked_sub((v3).checked_mul(100000000i64)?)?;
    }
    v2 = (v3 == 0i64);
    Some((v1, v2))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_14(
    v0: [i64; 54usize],
    v1: [i64; 54usize],
) -> Option<([i64; 54usize], bool)> {
    let mut v2: [i64; 54usize];
    let mut v3: bool;
    let mut v4: i64;
    let mut v5: i64;
    if usize::try_from(54i64).ok()? != 54usize { return None; }
    v2 = [0i64; 54usize];
    v4 = 0i64;
    for offset in 0i64..54i64 {
        let v6 = offset + 1i64;
        v5 = ((v0[element(v6, 54usize)?]).checked_sub(v1[element(v6, 54usize)?])?).checked_sub(v4)?;
        v4 = (if (v5 < 0i64) { 1i64 } else { 0i64 });
        v2[element(v6, 54usize)?] = (v5).checked_add((v4).checked_mul(100000000i64)?)?;
    }
    v3 = (v4 == 0i64);
    Some((v2, v3))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_15(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
    v3: i64,
) -> Option<(f64, bool)> {
    if v0.len() != d0 { return None; }
    let mut v4: f64;
    let mut v5: bool;
    let mut v7: [i64; 54usize];
    let mut v8: [i64; 54usize];
    let mut v9: [i64; 54usize];
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: i64;
    let mut v13: i64;
    let mut v14: bool;
    let mut v15: bool;
    let mut v16: f64;
    v4 = f64::from_bits(0);
    v5 = false;
    let v6: &'static [i64; 8usize] = &const { [1i64, 10i64, 100i64, 1000i64, 10000i64, 100000i64, 1000000i64, 10000000i64] };
    if usize::try_from(54i64).ok()? != 54usize { return None; }
    v7 = [0i64; 54usize];
    if usize::try_from(54i64).ok()? != 54usize { return None; }
    v8 = [0i64; 54usize];
    v10 = (0i64).max(v3);
    v12 = 0i64;
    v14 = false;
    v15 = true;
    v16 = f64::from_bits(0);
    if (((v1 >= 1i64) && (v1 < v2)) && (v2 <= (i64::try_from(d0).ok()?).checked_add(1i64)?)) {
        for v17 in (v1..=(v2).checked_sub(1i64)?).rev() {
            if (v0[element(v17, d0)?] != 46i64) {
                v11 = (1i64).checked_add((v10).checked_div(8i64)?)?;
                v7[element(v11, 54usize)?] = (v7[element(v11, 54usize)?]).checked_add(((v0[element(v17, d0)?]).checked_sub(48i64)?).checked_mul(v6[element(((1i64).checked_add(v10)?).checked_sub((8i64).checked_mul((v10).checked_div(8i64)?)?)?, 8usize)?])?)?;
                v10 = (v10).checked_add(1i64)?;
            }
        }
    }
    v10 = (0i64).max((v3).checked_neg()?);
    v8[element((1i64).checked_add((v10).checked_div(8i64)?)?, 54usize)?] = v6[element(((1i64).checked_add(v10)?).checked_sub((8i64).checked_mul((v10).checked_div(8i64)?)?)?, 8usize)?];
    if (operation_12(v7, v8)? < 0i64) {
        for offset in 0i64..1022i64 {
            let v18 = offset + 1i64;
            let a0 = v7;
            (v7, v15) = operation_13(a0)?;
            if (!v15) {
                break;
            }
            v12 = (v12).checked_sub(1i64)?;
            if (operation_12(v7, v8)? >= 0i64) {
                break;
            }
        }
    } else {
        for offset in 0i64..1024i64 {
            let v19 = offset + 1i64;
            let a0 = v8;
            (v9, v15) = operation_13(a0)?;
            if (!v15) {
                break;
            }
            if (operation_12(v7, v9)? < 0i64) {
                break;
            }
            v8 = v9;
            v12 = (v12).checked_add(1i64)?;
        }
    }
    if (v15 && (v12 <= 1023i64)) {
        for offset in 0i64..53i64 {
            let v20 = offset + 1i64;
            v14 = (operation_12(v7, v8)? >= 0i64);
            if v14 {
                let a0 = v7;
                let a1 = v8;
                (v7, v15) = operation_14(a0, a1)?;
            }
            if (!v15) {
                break;
            }
            v16 = ((f64::from_bits(4611686018427387904) * v16) + (if v14 { f64::from_bits(4607182418800017408) } else { f64::from_bits(0) }));
            let a0 = v7;
            (v7, v15) = operation_13(a0)?;
            if (!v15) {
                break;
            }
        }
        v13 = operation_12(v7, v8)?;
        if ((v13 > 0i64) || ((v13 == 0i64) && v14)) {
            v16 = (f64::from_bits(4607182418800017408) + v16);
        }
        if (v15 && (!((v12 == 1023i64) && (v16 == f64::from_bits(4845873199050653696))))) {
            v4 = ((v16 / f64::from_bits(4841369599423283200)) * { let n = v12; match n {
    -1022..=1023 => f64::from_bits(((n + 1023) as u64) << 52),
    -1074..=-1023 => f64::from_bits(1u64 << (n + 1074)),
    ..=-1075 => 0.0,
    _ => f64::INFINITY,
} });
            v5 = true;
        }
    }
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_16(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
    v3: i64,
) -> Option<(f64, bool)> {
    if v0.len() != d0 { return None; }
    let mut v4: f64;
    let mut v5: bool;
    let mut v6: i64;
    let mut v7: i64;
    let mut v8: f64;
    let mut v9: f64;
    v4 = f64::from_bits(0);
    v5 = true;
    v6 = 0i64;
    v7 = (v3).checked_abs()?;
    v8 = f64::from_bits(0);
    v9 = f64::from_bits(4607182418800017408);
    if (((v1 >= 1i64) && (v1 < v2)) && (v2 <= (i64::try_from(d0).ok()?).checked_add(1i64)?)) {
        for v10 in v1..=(v2).checked_sub(1i64)? {
            if ((v0[element(v10, d0)?] != 46i64) && (v6 < 15i64)) {
                v8 = ((f64::from_bits(4621819117588971520) * v8) + ((v0[element(v10, d0)?]).checked_sub(48i64)? as f64));
            }
            if ((v0[element(v10, d0)?] != 46i64) && ((v6 > 0i64) || (v0[element(v10, d0)?] != 48i64))) {
                v6 = (v6).checked_add(1i64)?;
            }
        }
    }
    if ((v6 == 0i64) || (((v6).checked_sub(1i64)?).checked_add(v3)? < (324i64).checked_neg()?)) {
        v4 = f64::from_bits(0);
    } else if (((v6).checked_sub(1i64)?).checked_add(v3)? > 308i64) {
        v5 = false;
    } else if ((v6 <= 15i64) && (v7 <= 22i64)) {
        for offset in 0i64..v7 {
            let v11 = offset + 1i64;
            v9 = (f64::from_bits(4621819117588971520) * v9);
        }
        v4 = (if (v3 < 0i64) { (v8 / v9) } else { (v8 * v9) });
    } else {
        let a0: &[i64] = v0;
        let a1 = v1;
        let a2 = v2;
        let a3 = v3;
        (v4, v5) = operation_15(d0, a0, a1, a2, a3)?;
    }
    Some((v4, v5))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_scan_real(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: bool,
    v3: i64,
) -> Option<(i64, f64, bool)> {
    if v0.len() != d0 { return None; }
    let mut v4: i64;
    let mut v5: f64;
    let mut v6: bool;
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: i64;
    let mut v10: i64;
    let mut v11: i64;
    let mut v12: i64;
    let mut v13: i64;
    let mut v14: bool;
    let mut v15: f64;
    v4 = v1;
    v5 = f64::from_bits(0);
    v6 = false;
    v7 = array_skip_white_space(d0, v0, v1, v3)?;
    v8 = operation_1(d0, v0, v7, v3)?;
    v9 = (v7).checked_add((if operation_2(v8)? { 1i64 } else { 0i64 }))?;
    v12 = 0i64;
    v13 = 0i64;
    v10 = operation_4(d0, v0, v9, v3)?;
    v11 = (if (operation_1(d0, v0, v10, v3)? == 46i64) { operation_4(d0, v0, (v10).checked_add(1i64)?, v3)? } else { v10 });
    if ((!(v2 && operation_2(v8)?)) && ((v10 > v9) || (v11 > (v10).checked_add(1i64)?))) {
        v12 = v11;
        if operation_5(operation_1(d0, v0, v12, v3)?)? {
            let a0: &[i64] = v0;
            let a1 = (v12).checked_add(1i64)?;
            let a2 = v3;
            (v12, v13) = operation_11(d0, a0, a1, a2)?;
        }
    }
    if ((v12 > 0i64) && ((v12).checked_sub(v7)? < 100i64)) {
        let a0: &[i64] = v0;
        let a1 = v9;
        let a2 = v11;
        let a3 = (v13).checked_sub((0i64).max(((v11).checked_sub(v10)?).checked_sub(1i64)?))?;
        (v15, v14) = operation_16(d0, a0, a1, a2, a3)?;
        v6 = (!v14);
        if v14 {
            v4 = v12;
            v5 = (if (v8 == 45i64) { (-v15) } else { v15 });
        }
    }
    Some((v4, v5, v6))
}
