use super::template_partition::SolveNativeFamilyValue;
use super::*;

#[derive(serde::Serialize)]
struct AffineLoop<'a> {
    count: usize,
    coordinates: Vec<(usize, usize)>,
    ops: Vec<AffineOp<'a>>,
    output_start: usize,
    output_terms: Vec<solve::AffineStencilIndexStrideTerm>,
}

#[derive(serde::Serialize)]
struct AffineOp<'a> {
    op: &'a solve::LinearOp,
    load_terms: Vec<solve::AffineStencilIndexStrideTerm>,
    const_terms: Vec<&'a solve::AffineStencilConstStrideTerm>,
    last_offset: Option<usize>,
}

/// Keep the issued operations intact. Attach checked addressing facts once
/// per operation, independent of the number of rows in the family.
pub(in crate::codegen) fn solve_affine_loop(family: Value) -> Result<Value, minijinja::Error> {
    let family = family
        .downcast_object_ref::<SolveNativeFamilyValue>()
        .ok_or_else(|| render_err("solve_affine_loop expects a native family from solve_blocks"))?
        .family();
    let extents = validate_mlir_family(family)?;
    mlir_i64_index(family.count, "native-family row count")?;
    let strides = family
        .domain
        .ordinal_strides()
        .map_err(|error| render_err(format!("invalid native-family domain: {error}")))?;
    let mut coordinates = render_vec_with_capacity(extents.len(), "native-family coordinates")?;
    for (&extent, stride) in extents.iter().zip(strides) {
        mlir_i64_index(extent, "native-family binder extent")?;
        mlir_i64_index(stride, "native-family row-major stride")?;
        coordinates.push((extent, stride));
    }
    let mut ops = render_vec_with_capacity(family.base_ops.len(), "native-family operations")?;
    for op in &family.base_ops {
        let last_offset = match op {
            solve::LinearOp::LoadIndexedP { base, count, .. } => {
                checked_last_offset(*base, *count)?
            }
            _ => None,
        };
        ops.push(AffineOp {
            op,
            load_terms: Vec::new(),
            const_terms: Vec::new(),
            last_offset,
        });
    }
    attach_strides(family, &mut ops, &extents)?;
    let plan = AffineLoop {
        count: family.count,
        coordinates,
        ops,
        output_start: family.output_map.start,
        output_terms: combined_affine_index_terms(&family.output_map.strides, &family.domain)?,
    };
    Ok(Value::from_serialize(plan))
}

fn checked_last_offset(base: usize, count: usize) -> Result<Option<usize>, minijinja::Error> {
    mlir_i64_index(base, "native-family indexed parameter base")?;
    let Some(last) = count.checked_sub(1) else {
        return Ok(None);
    };
    mlir_i64_index(last, "native-family indexed parameter upper offset")?;
    let absolute_last = base.checked_add(last).ok_or_else(|| {
        render_err("native-family indexed parameter absolute index overflows host range")
    })?;
    mlir_i64_index(
        absolute_last,
        "native-family indexed parameter absolute upper index",
    )?;

    Ok(Some(last))
}

fn mlir_i64_index(value: usize, context: &str) -> Result<i64, minijinja::Error> {
    i64::try_from(value)
        .map_err(|_| render_err(format!("{context} {value} exceeds MLIR i64 index range")))
}

fn validate_mlir_family(family: &RenderNativeAffineFamily) -> Result<Vec<usize>, minijinja::Error> {
    let scalar_count = family
        .domain
        .scalar_count()
        .map_err(|error| render_err(format!("invalid native-family domain: {error}")))?;
    if family.count != scalar_count {
        return Err(render_err(format!(
            "MLIR native-family row count {} does not match domain cardinality {scalar_count}",
            family.count
        )));
    }
    let extents = family
        .domain
        .extents()
        .map_err(|error| render_err(format!("invalid native-family domain: {error}")))?;
    validate_mlir_output_map(family, &extents)?;
    Ok(extents)
}

fn validate_mlir_output_map(
    family: &RenderNativeAffineFamily,
    extents: &[usize],
) -> Result<(), minijinja::Error> {
    let output_count = family
        .output_map
        .output_count(&family.domain)
        .map_err(|error| render_err(format!("invalid MLIR native-family output map: {error:?}")))?;
    if let Some(maximum) = output_count.checked_sub(1) {
        mlir_i64_index(maximum, "native-family maximum output index")?;
    }
    validate_mlir_affine_index_bounds(
        family.output_map.start,
        &family.output_map.strides,
        extents,
        "native-family output map",
    )
}

fn attach_strides<'a>(
    family: &'a RenderNativeAffineFamily,
    ops: &mut [AffineOp<'a>],
    extents: &[usize],
) -> Result<(), minijinja::Error> {
    for stride in &family.load_strides {
        let item = ops.get_mut(stride.op_position).ok_or_else(|| {
            render_err(format!(
                "MLIR native-family load stride targets missing op {} of {}",
                stride.op_position,
                family.base_ops.len()
            ))
        })?;
        if !matches!(
            item.op,
            solve::LinearOp::LoadY { .. } | solve::LinearOp::LoadP { .. }
        ) {
            return Err(render_err(format!(
                "MLIR native-family load stride at op {} targets {}, not LoadY or LoadP",
                stride.op_position,
                item.op.kind_name()
            )));
        }
        item.load_terms
            .try_reserve(stride.terms.len())
            .map_err(|_| render_err("native-family load stride count overflows"))?;
        item.load_terms.extend_from_slice(&stride.terms);
    }
    for item in ops.iter_mut() {
        if let solve::LinearOp::LoadY { index, .. } | solve::LinearOp::LoadP { index, .. } = item.op
        {
            mlir_i64_index(*index, "native-family affine index base")?;
            if !item.load_terms.is_empty() {
                validate_mlir_affine_index_bounds(
                    *index,
                    &item.load_terms,
                    extents,
                    "native-family load",
                )?;
                item.load_terms = combined_affine_index_terms(&item.load_terms, &family.domain)?;
            }
        }
    }
    for stride in &family.const_strides {
        let Some(item) = ops.get_mut(stride.op_position) else {
            return Err(render_err(format!(
                "MLIR native-family constant stride targets missing op {} of {}",
                stride.op_position,
                family.base_ops.len()
            )));
        };
        let op = item.op;
        if !matches!(op, solve::LinearOp::Const { .. }) {
            return Err(render_err(format!(
                "MLIR native-family constant stride at op {} targets `{}`, not Const",
                stride.op_position,
                op.kind_name()
            )));
        }
        item.const_terms
            .try_reserve(stride.terms.len())
            .map_err(|_| render_err("native-family constant stride count overflows"))?;
        for term in &stride.terms {
            item.const_terms.push(term);
            if term.dimension >= extents.len() {
                return Err(render_err(format!(
                    "MLIR native-family constant stride dimension {} exceeds domain rank {}",
                    term.dimension,
                    extents.len()
                )));
            }
            if !term.stride.is_finite() {
                return Err(render_err(
                    "MLIR native-family constant stride must be finite",
                ));
            }
        }
    }
    Ok(())
}

fn validate_mlir_affine_index_bounds(
    base: usize,
    terms: &[solve::AffineStencilIndexStrideTerm],
    extents: &[usize],
    context: &str,
) -> Result<(), minijinja::Error> {
    let start = i128::try_from(base)
        .map_err(|_| render_err(format!("{context} base exceeds MLIR integer range")))?;
    let mut dimension_strides =
        render_vec_with_capacity(extents.len(), "MLIR native-family affine dimension strides")?;
    dimension_strides.resize(extents.len(), 0i128);
    for term in terms {
        let Some(stride) = dimension_strides.get_mut(term.dimension) else {
            return Err(render_err(format!(
                "{context} stride dimension {} exceeds domain rank {}",
                term.dimension,
                extents.len()
            )));
        };
        *stride = stride
            .checked_add(term.stride as i128)
            .ok_or_else(|| render_err(format!("{context} stride accumulation overflows")))?;
    }
    let mut minimum = start;
    let mut maximum = start;
    for (&extent, stride) in extents.iter().zip(dimension_strides) {
        let last = i128::try_from(extent.saturating_sub(1))
            .map_err(|_| render_err(format!("{context} extent exceeds MLIR integer range")))?;
        let offset = last
            .checked_mul(stride)
            .ok_or_else(|| render_err(format!("{context} stride multiplication overflows")))?;
        if offset < 0 {
            minimum = minimum
                .checked_add(offset)
                .ok_or_else(|| render_err(format!("{context} minimum index overflows")))?;
        } else {
            maximum = maximum
                .checked_add(offset)
                .ok_or_else(|| render_err(format!("{context} maximum index overflows")))?;
        }
    }
    if minimum < 0 {
        return Err(render_err(format!(
            "{context} produces negative index {minimum}"
        )));
    }
    if maximum > i128::from(i64::MAX) {
        return Err(render_err(format!(
            "{context} maximum index {maximum} exceeds MLIR i64 index range"
        )));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::super::super::mlir_real_text;

    /// binary64 prints its value as is; binary32 prints the exact bit pattern of
    /// a value Solve IR issued as binary32 and refuses one that is not.
    #[test]
    fn a_literal_is_printed_in_the_issued_type_or_refused() {
        let binary64 = |value| mlir_real_text(value, 64);
        assert_eq!(binary64(0.1).unwrap(), "0.1");
        // MLIR float literals need a `.`; Rust's shortest text for these has none.
        assert_eq!(binary64(1e-7).unwrap(), "0.0000001");
        assert_eq!(binary64(1e20).unwrap(), "100000000000000000000.0");
        assert_eq!(binary64(2.0).unwrap(), "2.0");
        let binary32 = |value| mlir_real_text(value, 32);
        assert_eq!(binary32(f64::from(0.1_f32)).unwrap(), "0x3DCCCCCD");
        assert_eq!(binary32(-2.0).unwrap(), "0xC0000000");
        assert!(binary32(f64::NAN).unwrap().starts_with("0x7F"));
        let error = binary32(0.1).expect_err("0.1 is not a binary32 value");
        assert!(
            error
                .to_string()
                .contains("mlir.real-constant: 0.1 is not a binary32 value"),
            "{error}"
        );
    }
}
