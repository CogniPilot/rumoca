// Generated from Rumoca.IO by numerics_codegen.

#[inline]
fn element(index: i64, extent: usize) -> Option<usize> {
    let offset = usize::try_from(index).ok()?.checked_sub(1)?;
    (offset < extent).then_some(offset)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_0(
    v0: i64,
    v1: i64,
) -> Option<i64> {
    let mut v2: i64;
    let mut v3: i64;
    let mut v4: i64;
    v4 = (if (v1 == 1i64) { 1i64 } else { (if (v1 == 2i64) { 256i64 } else { (if (v1 == 3i64) { 65536i64 } else { 16777216i64 }) }) });
    v3 = (v0).checked_div(v4)?;
    v2 = (v3).checked_sub((256i64).checked_mul((v3).checked_div(256i64)?)?)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_level4_prefix(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
    v3: &mut [i64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v3.len() != usize::try_from((21i64).checked_add(i64::try_from(d0).ok()?)?).ok()? { return None; }
    if usize::try_from((21i64).checked_add(i64::try_from(d0).ok()?)?).ok()? != usize::try_from((21i64).checked_add(i64::try_from(d0).ok()?)?).ok()? { return None; }
    v3.fill(0i64);
    for offset in 0i64..4i64 {
        let v4 = offset + 1i64;
        v3[element((4i64).checked_add(v4)?, usize::try_from((21i64).checked_add(i64::try_from(d0).ok()?)?).ok()?)?] = operation_0(v1, v4)?;
        v3[element((8i64).checked_add(v4)?, usize::try_from((21i64).checked_add(i64::try_from(d0).ok()?)?).ok()?)?] = operation_0(v2, v4)?;
        v3[element((16i64).checked_add(v4)?, usize::try_from((21i64).checked_add(i64::try_from(d0).ok()?)?).ok()?)?] = operation_0((i64::try_from(d0).ok()?).checked_add(1i64)?, v4)?;
    }
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v5 = offset + 1i64;
        v3[element((20i64).checked_add(v5)?, usize::try_from((21i64).checked_add(i64::try_from(d0).ok()?)?).ok()?)?] = v0[element(v5, d0)?];
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_level5_prefix(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
    v3: &mut [i64],
) -> Option<()> {
    if v0.len() != d0 { return None; }
    if v3.len() != usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()? { return None; }
    let mut v4: i64;
    let mut v5: i64;
    v4 = (8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?;
    v5 = ((8i64).checked_mul(v1)?).checked_mul(v2)?;
    if usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()? != usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()? { return None; }
    v3.fill(0i64);
    v3[element(1i64, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = 14i64;
    v3[element(9i64, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = 6i64;
    v3[element(13i64, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = 8i64;
    v3[element(17i64, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = 6i64;
    v3[element(25i64, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = 5i64;
    v3[element(29i64, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = 8i64;
    v3[element(41i64, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = 1i64;
    v3[element((49i64).checked_add(v4)?, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = 9i64;
    for offset in 0i64..4i64 {
        let v6 = offset + 1i64;
        v3[element((4i64).checked_add(v6)?, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = operation_0(((48i64).checked_add(v4)?).checked_add(v5)?, v6)?;
        v3[element((32i64).checked_add(v6)?, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = operation_0(v1, v6)?;
        v3[element((36i64).checked_add(v6)?, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = operation_0(v2, v6)?;
        v3[element((44i64).checked_add(v6)?, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = operation_0(i64::try_from(d0).ok()?, v6)?;
        v3[element(((52i64).checked_add(v4)?).checked_add(v6)?, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = operation_0(v5, v6)?;
    }
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v7 = offset + 1i64;
        v3[element((48i64).checked_add(v7)?, usize::try_from((56i64).checked_add((8i64).checked_mul(((i64::try_from(d0).ok()?).checked_add(7i64)?).checked_div(8i64)?)?)?).ok()?)?] = v0[element(v7, d0)?];
    }
    Some(())
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_level5_header(
) -> Option<[i64; 128usize]> {
    let mut v0: [i64; 128usize];
    let v1: &'static [i64; 38usize] = &const { [77i64, 65i64, 84i64, 76i64, 65i64, 66i64, 32i64, 53i64, 46i64, 48i64, 32i64, 77i64, 65i64, 84i64, 45i64, 102i64, 105i64, 108i64, 101i64, 44i64, 32i64, 67i64, 114i64, 101i64, 97i64, 116i64, 101i64, 100i64, 32i64, 98i64, 121i64, 32i64, 82i64, 117i64, 109i64, 111i64, 99i64, 97i64] };
    if usize::try_from(128i64).ok()? != 128usize { return None; }
    v0 = [0i64; 128usize];
    for offset in 0i64..38i64 {
        let v2 = offset + 1i64;
        v0[element(v2, 128usize)?] = v1[element(v2, 38usize)?];
    }
    for offset in 38i64..116i64 {
        let v3 = offset + 1i64;
        v0[element(v3, 128usize)?] = 32i64;
    }
    v0[element(126i64, 128usize)?] = 1i64;
    v0[element(127i64, 128usize)?] = 73i64;
    v0[element(128i64, 128usize)?] = 77i64;
    Some(v0)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_compressed_tag(
    v0: i64,
) -> Option<[i64; 8usize]> {
    let mut v1: [i64; 8usize];
    if usize::try_from(8i64).ok()? != 8usize { return None; }
    v1 = [0i64; 8usize];
    v1[element(1i64, 8usize)?] = 15i64;
    for offset in 0i64..4i64 {
        let v2 = offset + 1i64;
        v1[element((4i64).checked_add(v2)?, 8usize)?] = operation_0(v0, v2)?;
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_stored_block(
    v0: i64,
    v1: bool,
) -> Option<[i64; 5usize]> {
    let mut v2: [i64; 5usize];
    if usize::try_from(5i64).ok()? != 5usize { return None; }
    v2 = [0i64; 5usize];
    v2[element(1i64, 5usize)?] = (if v1 { 1i64 } else { 0i64 });
    v2[element(2i64, 5usize)?] = operation_0(v0, 1i64)?;
    v2[element(3i64, 5usize)?] = operation_0(v0, 2i64)?;
    v2[element(4i64, 5usize)?] = operation_0((65535i64).checked_sub(v0)?, 1i64)?;
    v2[element(5i64, 5usize)?] = operation_0((65535i64).checked_sub(v0)?, 2i64)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_adler32(
    d0: usize,
    v0: &[i64],
    v1: i64,
    v2: i64,
) -> Option<(i64, i64)> {
    if v0.len() != d0 { return None; }
    let mut v3: i64;
    let mut v4: i64;
    v3 = v1;
    v4 = v2;
    for offset in 0i64..i64::try_from(d0).ok()? {
        let v5 = offset + 1i64;
        v3 = (v3).checked_add(v0[element(v5, d0)?])?;
        v3 = (v3).checked_sub((65521i64).checked_mul((v3).checked_div(65521i64)?)?)?;
        v4 = (v4).checked_add(v3)?;
        v4 = (v4).checked_sub((65521i64).checked_mul((v4).checked_div(65521i64)?)?)?;
    }
    Some((v3, v4))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_checksum(
    v0: i64,
    v1: i64,
) -> Option<[i64; 4usize]> {
    let mut v2: [i64; 4usize];
    if usize::try_from(4i64).ok()? != 4usize { return None; }
    v2 = [0i64; 4usize];
    v2[element(1i64, 4usize)?] = operation_0(v1, 2i64)?;
    v2[element(2i64, 4usize)?] = operation_0(v1, 1i64)?;
    v2[element(3i64, 4usize)?] = operation_0(v0, 2i64)?;
    v2[element(4i64, 4usize)?] = operation_0(v0, 1i64)?;
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_zlib_header(
) -> Option<[i64; 2usize]> {
    let mut v0: [i64; 2usize];
    v0 = [120i64, 1i64];
    Some(v0)
}
