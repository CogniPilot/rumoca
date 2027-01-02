//! Project Solve-issued scalar names and store flags at their frame paths.
use super::CodegenError;
use rumoca_ir_solve::SolvePooledProgram;
use serde_json::{Map, Value};

pub(super) fn place(
    program: &mut Map<String, Value>,
    issued: &SolvePooledProgram,
) -> Result<(), CodegenError> {
    if program
        .get("register_types")
        .and_then(Value::as_array)
        .map(Vec::len)
        != Some(issued.pass_of().len())
    {
        return Err(CodegenError::template(
            "frame pass-through: register count mismatch",
        ));
    }
    program.insert(
        "pass_of".to_owned(),
        serde_json::to_value(issued.pass_of())
            .map_err(|error| CodegenError::template(format!("frame pass-through: {error}")))?,
    );
    let ops = program
        .get_mut("operations")
        .and_then(Value::as_array_mut)
        .ok_or_else(|| CodegenError::template("frame pass-through: missing operations"))?;
    for &index in issued.redundant_stores() {
        mark(ops.get_mut(index), "redundant", index)?;
    }
    for &(index, yes, no) in issued.pass_through_stores() {
        for (arm, store) in [("if_true", yes), ("otherwise", no)] {
            let target = ops.get_mut(index).and_then(|op| {
                op.pointer_mut(&format!("/operation/{arm}/body/operations/{store}"))
            });
            mark(target, "passthrough", store)?;
        }
    }
    Ok(())
}

fn mark(issued: Option<&mut Value>, flag: &str, index: usize) -> Result<(), CodegenError> {
    let op = issued
        .and_then(|v| v.get_mut("operation"))
        .and_then(Value::as_object_mut)
        .filter(|op| op.get("operation").and_then(Value::as_str) == Some("store"))
        .ok_or_else(|| {
            CodegenError::template(format!("frame {flag}: expected store at operation {index}"))
        })?;
    op.insert(flag.to_owned(), Value::Bool(true));
    Ok(())
}
