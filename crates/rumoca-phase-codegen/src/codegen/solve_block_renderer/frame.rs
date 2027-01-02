//! Mechanical projection of Solve-issued array placements.

use super::CodegenError;

/// Copy an owner's issued frame (Solve IR's `TypedProgram::frame_layout`) onto
/// its serialized form, where the templates read it: `pools` and
/// `frame_members` on the owner, and `pool_of` on the owner and on every
/// program nested in it. Nothing is decided here.
pub(super) fn place_frame(
    owner: &mut serde_json::Value,
    issued: &rumoca_ir_solve::SolveFrameLayout,
    compact: bool,
) -> Result<(), CodegenError> {
    let form = |error: serde_json::Error| CodegenError::template(format!("frame layout: {error}"));
    for pooled in issued.programs() {
        let pointer: String = pooled
            .path()
            .iter()
            .map(|step| {
                format!(
                    "/operations/{}/operation/{}/body",
                    step.operation(),
                    step.region().field()
                )
            })
            .collect();
        let nested = owner
            .pointer_mut(&pointer)
            .and_then(serde_json::Value::as_object_mut)
            .ok_or_else(|| {
                CodegenError::template(format!("frame pools: no program at {pointer}"))
            })?;
        nested.insert(
            "pool_of".to_owned(),
            serde_json::to_value(pooled.pool_of()).map_err(form)?,
        );
        super::pass_through::place(nested, pooled)?;
    }
    if let Some(fields) = owner.as_object_mut() {
        if compact {
            let witness = serde_json::to_string(&issued.workspace()).map_err(form)?;
            fields.insert("workspace_json".to_owned(), wrap_witness(&witness).into());
            fields.insert(
                "workspace".to_owned(),
                serde_json::to_value(issued.workspace()).map_err(form)?,
            );
        }
        fields.insert(
            "pools".to_owned(),
            serde_json::to_value(issued.pools()).map_err(form)?,
        );
        fields.insert(
            "frame_members".to_owned(),
            serde_json::to_value(issued.members()).map_err(form)?,
        );
    }
    Ok(())
}

/// Keep even long register tables within C99 logical line limits. The
/// witness consists only of fixed field names, scalar tags and numbers,
/// booleans or null. A comma always separates fields or array elements.
fn wrap_witness(json: &str) -> String {
    let mut text = String::with_capacity(json.len());
    let mut column = 0;
    for part in json.split_inclusive(',') {
        if column + part.len() > 100 {
            text.push('\n');
            column = 0;
        }
        text.push_str(part);
        column += part.len();
    }
    text
}
