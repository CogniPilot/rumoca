use super::template_partition::SolveNativeFamilyValue;
use super::*;

/// Refine Solve's checked address range to the target index width.
pub(in crate::codegen) fn solve_affine_loop(family: Value) -> Result<Value, minijinja::Error> {
    let family = family
        .downcast_object_ref::<SolveNativeFamilyValue>()
        .ok_or_else(|| render_err("solve_affine_loop expects a native family from solve_blocks"))?
        .family();
    let plan = solve::AffineFamily {
        kind: family.node_kind,
        domain: &family.domain,
        output_map: &family.output_map,
        base_ops: &family.base_ops,
        load_strides: &family.load_strides,
        const_strides: &family.const_strides,
        span: family.span,
    }
    .checked_loop()
    .map_err(|error| render_err(error.to_string()))?;
    let maximum = plan.maximum_index();
    i64::try_from(maximum).map_err(|_| {
        render_err(format!(
            "native-family maximum index {maximum} exceeds MLIR i64 index range"
        ))
    })?;
    Ok(Value::from_serialize(plan))
}
