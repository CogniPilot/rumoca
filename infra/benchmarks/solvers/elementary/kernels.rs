// Generated from ElementaryBench.exponential by numerics_codegen.

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_0(
    v0: f64,
    v1: f64,
) -> Option<i64> {
    let mut v2: i64;
    let mut v3: i64;
    v3 = (if (v1 >= f64::from_bits(4599914934703226880)) { { let x = ((f64::from_bits(4609176140021203710) * v1) + f64::from_bits(4602678819172646912));
if !(-9223372036854775808.0..9223372036854775808.0).contains(&x) { return None; }
let n = x as i64;
n - i64::from((n as f64) > x) } } else { 0i64 });
    v2 = (if (v0 < f64::from_bits(0)) { (v3).checked_neg()? } else { v3 });
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
    v0: f64,
    v1: i64,
) -> Option<f64> {
    let mut v2: f64;
    let mut v3: f64;
    let mut v4: f64;
    let mut v5: f64;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    v3 = (v0 - ((v1 as f64) * f64::from_bits(4604418534311723008)));
    v4 = ((v1 as f64) * f64::from_bits(4461442080421002358));
    v5 = (v3 - v4);
    v6 = (v5 * v5);
    v7 = (v5 - (v6 * (f64::from_bits(4595172819793696062) + (v6 * ((-f64::from_bits(4568551541996174739)) + (v6 * (f64::from_bits(4544508515198557740) + (v6 * ((-f64::from_bits(4520414741185850353)) + (v6 * f64::from_bits(4496342204012209360)))))))))));
    v8 = ((((v5 * v7) / (f64::from_bits(4611686018427387904) - v7)) - v4) + v3);
    v2 = (f64::from_bits(4607182418800017408) + v8);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_exponential(
    v0: f64,
) -> Option<f64> {
    let mut v1: f64;
    let mut v2: f64;
    let mut v3: i64;
    v2 = (v0).abs();
    if ((v2 >= f64::from_bits(4481081633528610816)) && (v2 < f64::from_bits(4649438849678704640))) {
        v3 = operation_0(v0, v2)?;
        v1 = (operation_1(v0, v3)? * { let n = v3; match n {
    -1022..=1023 => f64::from_bits(((n + 1023) as u64) << 52),
    -1074..=-1023 => f64::from_bits(1u64 << (n + 1074)),
    ..=-1075 => 0.0,
    _ => f64::INFINITY,
} });
    } else if (v0 > f64::from_bits(4649454530587146735)) {
        v1 = (v0 * f64::from_bits(9214364837600034816));
    } else if (v0 < (-f64::from_bits(4649765476928139345))) {
        v1 = f64::from_bits(0);
    } else if (v2 >= f64::from_bits(4649438849678704640)) {
        v3 = operation_0(v0, v2)?;
        v1 = operation_1(v0, v3)?;
        if (v0 < f64::from_bits(0)) {
            v1 = ((v1 * f64::from_bits(2301339409586323456)) * { let n = (v3).checked_add(512i64)?; match n {
    -1022..=1023 => f64::from_bits(((n + 1023) as u64) << 52),
    -1074..=-1023 => f64::from_bits(1u64 << (n + 1074)),
    ..=-1075 => 0.0,
    _ => f64::INFINITY,
} });
        } else {
            v1 = ((v1 * f64::from_bits(6913025428013711360)) * { let n = (v3).checked_sub(512i64)?; match n {
    -1022..=1023 => f64::from_bits(((n + 1023) as u64) << 52),
    -1074..=-1023 => f64::from_bits(1u64 << (n + 1074)),
    ..=-1075 => 0.0,
    _ => f64::INFINITY,
} });
        }
    } else {
        v1 = (f64::from_bits(4607182418800017408) + v0);
    }
    Some(v1)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_3(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    let mut v3: f64;
    let mut v4: f64;
    let mut v5: f64;
    v3 = (v0 * f64::from_bits(4728779608772575232));
    v4 = ((v0 - v3) + v3);
    v5 = (v0 - v4);
    v2 = ((((v4 * v4) - v1) + ((f64::from_bits(4611686018427387904) * v4) * v5)) + (v5 * v5));
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_hypotenuse(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    let mut v3: f64;
    let mut v4: f64;
    let mut v5: f64;
    let mut v6: f64;
    let mut v7: f64;
    let mut v8: f64;
    let mut v9: f64;
    let mut v10: f64;
    v3 = (v0).abs();
    v4 = (v1).abs();
    v5 = (if (v3 >= v4) { v3 } else { v4 });
    v6 = (if (v3 >= v4) { v4 } else { v3 });
    if (v3 > f64::from_bits(9218868437227405311)) {
        v2 = v3;
    } else if (v4 > f64::from_bits(9218868437227405311)) {
        v2 = v4;
    } else if ((v6 == f64::from_bits(0)) || (v6 < (v5 * f64::from_bits(4318952042648305664)))) {
        v2 = v5;
    } else {
        v10 = f64::from_bits(4607182418800017408);
        if (v5 >= f64::from_bits(6908521828386340864)) {
            v10 = f64::from_bits(7759702157959364608);
            v5 = (v5 * f64::from_bits(1454662679640670208));
            v6 = (v6 * f64::from_bits(1454662679640670208));
        } else if (v6 < f64::from_bits(2580562586483294208)) {
            v10 = f64::from_bits(1454662679640670208);
            v5 = (v5 * f64::from_bits(7759702157959364608));
            v6 = (v6 * f64::from_bits(7759702157959364608));
        }
        v7 = (v5 * v5);
        v8 = (v6 * v6);
        v9 = ((operation_3(v6, v8)? + operation_3(v5, v7)?) + v8);
        v2 = (v10 * ((v9 + v7)).sqrt());
    }
    Some(v2)
}
