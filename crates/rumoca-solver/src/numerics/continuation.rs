// Generated from Rumoca.DifferentialEquations by numerics_codegen.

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

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_limits(
) -> Option<(f64, f64, i64)> {
    let mut v0: f64;
    let mut v1: f64;
    let mut v2: i64;
    v0 = f64::from_bits(4593671619917905920);
    v1 = (f64::from_bits(4607182418800017408) / f64::from_bits(4670232813583204352));
    v2 = 256i64;
    Some((v0, v1, v2))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_propose(
    v0: f64,
    v1: f64,
) -> f64 {
    let mut v2: f64;
    v2 = rumoca_real_min(f64::from_bits(4607182418800017408), (v0 + v1));
    v2
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_advance(
    v0: f64,
    v1: f64,
    v2: bool,
    v3: f64,
) -> f64 {
    let mut v4: f64;
    let mut v5: f64;
    let mut v6: f64;
    let mut v7: f64;
    v5 = (f64::from_bits(4607182418800017408) - v0);
    if (v2 && (v5 >= (f64::from_bits(4611686018427387904) * v3))) {
        v6 = rumoca_real_min(v1, (f64::from_bits(4602678819172646912) * v5));
        v7 = (v5 - v3);
    } else {
        v6 = v1;
        v7 = v5;
    }
    v4 = rumoca_real_min(v7, rumoca_real_max(v3, (f64::from_bits(4609434218613702656) * v6)));
    v4
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_retry(
    v0: f64,
    v1: f64,
) -> (f64, bool) {
    let mut v2: f64;
    let mut v3: bool;
    v2 = (f64::from_bits(4602678819172646912) * v0);
    v3 = (v2 < v1);
    (v2, v3)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_interior_start(
    v0: f64,
    v1: f64,
    v2: f64,
) -> (f64, bool) {
    let mut v3: f64;
    let mut v4: bool;
    let mut v5: f64;
    let a0 = (v1 - v0);
    let a1 = v2;
    (v5, v4) = array_retry(a0, a1);
    v3 = array_propose(v0, v5);
    (v3, v4)
}
