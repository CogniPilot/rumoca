// Generated from Rumoca.Simulation by numerics_codegen.

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_iteration_limit(
) -> Option<i64> {
    let mut v0: i64;
    v0 = 256i64;
    Some(v0)
}

#[allow(unused_parens, unused_mut, unused_variables)]
#[inline]
pub(crate) fn array_event_iteration(
    v0: bool,
    v1: bool,
    v2: bool,
    v3: bool,
    v4: bool,
    v5: bool,
) -> Option<(bool, bool, bool)> {
    let mut v6: bool;
    let mut v7: bool;
    let mut v8: bool;
    v6 = (v2 && (!v3));
    v7 = (v0 || v4);
    v8 = (v1 || v5);
    Some((v6, v7, v8))
}
