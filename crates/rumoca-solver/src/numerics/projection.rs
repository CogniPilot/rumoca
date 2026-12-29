// Generated from Rumoca.DifferentialEquations by numerics_codegen.

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_chart_keep(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v1 * v0);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
fn operation_1(
    v0: f64,
    v1: f64,
) -> Option<f64> {
    let mut v2: f64;
    v2 = (v0 * v1);
    Some(v2)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_chart_assess(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
) -> Option<(f64, bool, bool)> {
    let mut v4: f64;
    let mut v5: bool;
    let mut v6: bool;
    v4 = operation_1(v1, v3)?;
    v5 = (v0 < v4);
    v6 = ((v0 >= v2) && (v0 >= v4));
    Some((v4, v5, v6))
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_chart_prefer(
    v0: f64,
    v1: f64,
    v2: f64,
    v3: f64,
    v4: f64,
    v5: bool,
    v6: f64,
) -> Option<bool> {
    let mut v7: bool;
    v7 = (((v1 > (v4 * v0)) && (v1 >= operation_1(v2, v3)?)) && ((!v5) || (v1 > v6)));
    Some(v7)
}
