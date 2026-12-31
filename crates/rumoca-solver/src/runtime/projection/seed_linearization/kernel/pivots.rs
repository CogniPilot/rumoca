// Generated from Rumoca.LinearAlgebra by numerics_codegen.

#[inline]
fn element(index: i64, extent: usize) -> Option<usize> {
    let offset = usize::try_from(index).ok()?.checked_sub(1)?;
    (offset < extent).then_some(offset)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_singleton_pivots(
    (d0, d1): (usize, usize),
    v0: &[i64],
    v1: &[i64],
    v2: &mut [i64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v1.len() != d1 { return None; }
    if v2.len() != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    let mut v3: i64;
    let mut v4 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v5 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v6 = vec![0i64; usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?];
    let mut v7: i64;
    let mut v8: i64;
    let mut v9: i64;
    v3 = (i64::try_from(d0).ok()?).checked_sub(1i64)?;
    v9 = 0i64;
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v2.fill(0i64);
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v4.fill(0i64);
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v5.fill(0i64);
    if usize::try_from(v3).ok()? != usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()? { return None; }
    v6.fill(0i64);
    for offset in 0i64..v3 {
        let v10 = offset + 1i64;
        for offset in ((1i64).max(v0[element(v10, d0)?])).checked_sub(1i64)?..((v0[element((v10).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
            let v11 = offset + 1i64;
            v7 = v1[element(v11, d1)?];
            v4[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v4[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?]).checked_add(1i64)?;
            v5[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v5[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?]).checked_add(v10)?;
        }
    }
    for offset in 0i64..v3 {
        let v12 = offset + 1i64;
        if (v4[element(v12, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] == 1i64) {
            v9 = (v9).checked_add(1i64)?;
            v6[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v12;
        }
    }
    for offset in 0i64..v3 {
        let v13 = offset + 1i64;
        if (v13 > v9) {
            break;
        }
        v7 = v6[element(v13, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?];
        if (v4[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] == 1i64) {
            v8 = v5[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?];
            v2[element(v8, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v7;
            for offset in ((1i64).max(v0[element(v8, d0)?])).checked_sub(1i64)?..((v0[element((v8).checked_add(1i64)?, d0)?]).checked_sub(1i64)?).min(i64::try_from(d1).ok()?) {
                let v14 = offset + 1i64;
                v7 = v1[element(v14, d1)?];
                v4[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v4[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?]).checked_sub(1i64)?;
                v5[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = (v5[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?]).checked_sub(v8)?;
                if (v4[element(v7, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] == 1i64) {
                    v9 = (v9).checked_add(1i64)?;
                    v6[element(v9, usize::try_from((i64::try_from(d0).ok()?).checked_sub(1i64)?).ok()?)?] = v7;
                }
            }
        }
    }
    Some(())
}
