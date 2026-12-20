//! Source `when`/`elsewhen` equations of the flat model (MLS §8.3.5).
//!
//! The chain is printed as the source wrote it: each branch condition and
//! its equations in priority order, so compiling the printed class issues
//! the same event semantics again.

use super::render_expr::{get_field, render_expression, render_serialized_name, render_subscript};
use super::{ExprConfig, RenderResult};
use crate::errors::render_err;
use minijinja::Value;

/// Render one flat `when` chain, every line prefixed with `indent`.
pub(crate) fn render_when_chain(chain: &Value, cfg: &ExprConfig, indent: &str) -> RenderResult {
    let mut lines = Vec::new();
    let first = field(chain, "first", "when chain")?;
    push_branch(&mut lines, "when", &first, cfg, indent)?;
    for branch in items(&field(chain, "else_when", "when chain")?)? {
        push_branch(&mut lines, "elsewhen", &branch, cfg, indent)?;
    }
    lines.push(format!("{indent}end when;"));
    Ok(lines.join("\n"))
}

fn push_branch(
    lines: &mut Vec<String>,
    keyword: &str,
    branch: &Value,
    cfg: &ExprConfig,
    indent: &str,
) -> Result<(), minijinja::Error> {
    let condition = render_expression(&field(branch, "condition", "when branch")?, cfg)?;
    lines.push(format!("{indent}{keyword} {condition} then"));
    let inner = format!("{indent}  ");
    for equation in items(&field(branch, "equations", "when branch")?)? {
        lines.push(render_when_equation(&equation, cfg, &inner)?);
    }
    Ok(())
}

fn render_when_equation(equation: &Value, cfg: &ExprConfig, indent: &str) -> RenderResult {
    if let Ok(assign) = get_field(equation, "Assign") {
        let target = target_name(&field(&assign, "target", "when assignment")?, cfg)?;
        let value = expression(&assign, "value", cfg)?;
        return Ok(format!("{indent}{target} = {value};"));
    }
    if let Ok(assign) = get_field(equation, "AssignElement") {
        return render_element_assignment(&assign, cfg, indent);
    }
    if let Ok(reinit) = get_field(equation, "Reinit") {
        let state = target_name(&field(&reinit, "state", "reinit")?, cfg)?;
        let value = expression(&reinit, "value", cfg)?;
        return Ok(format!("{indent}reinit({state}, {value});"));
    }
    if let Ok(assert) = get_field(equation, "Assert") {
        return render_assert(&assert, cfg, indent);
    }
    if let Ok(terminate) = get_field(equation, "Terminate") {
        let message = expression(&terminate, "message", cfg)?;
        return Ok(format!("{indent}terminate({message});"));
    }
    if let Ok(conditional) = get_field(equation, "Conditional") {
        return render_conditional(&conditional, cfg, indent);
    }
    if let Ok(call) = get_field(equation, "FunctionCallOutputs") {
        return render_call_outputs(&call, cfg, indent);
    }
    Err(render_err(format!(
        "unhandled flat when-equation variant: {equation}"
    )))
}

fn render_element_assignment(assign: &Value, cfg: &ExprConfig, indent: &str) -> RenderResult {
    let target = target_name(&field(assign, "target", "when element assignment")?, cfg)?;
    let subscripts = items(&field(assign, "subscripts", "when element assignment")?)?
        .iter()
        .map(|subscript| render_subscript(subscript, cfg))
        .collect::<Result<Vec<_>, _>>()?;
    let value = expression(assign, "value", cfg)?;
    Ok(format!(
        "{indent}{target}[{}] = {value};",
        subscripts.join(", ")
    ))
}

fn render_assert(assert: &Value, cfg: &ExprConfig, indent: &str) -> RenderResult {
    let condition = expression(assert, "condition", cfg)?;
    let message = expression(assert, "message", cfg)?;
    let level = match assert.get_attr("level") {
        Ok(level) if !level.is_none() && !level.is_undefined() => {
            format!(", {}", render_expression(&level, cfg)?)
        }
        _ => String::new(),
    };
    Ok(format!("{indent}assert({condition}, {message}{level});"))
}

fn render_conditional(conditional: &Value, cfg: &ExprConfig, indent: &str) -> RenderResult {
    let mut lines = Vec::new();
    let inner = format!("{indent}  ");
    let branches = items(&field(conditional, "branches", "when if-equation")?)?;
    for (ordinal, branch) in branches.iter().enumerate() {
        let keyword = if ordinal == 0 { "if" } else { "elseif" };
        let condition = branch
            .get_item(&Value::from(0))
            .map_err(|err| render_err(format!("when if-branch condition: {err}")))?;
        let condition = render_expression(&condition, cfg)?;
        lines.push(format!("{indent}{keyword} {condition} then"));
        let body = branch
            .get_item(&Value::from(1))
            .map_err(|err| render_err(format!("when if-branch body: {err}")))?;
        for equation in items(&body)? {
            lines.push(render_when_equation(&equation, cfg, &inner)?);
        }
    }
    // `Some([])` is a source `else` with no equations; keep it.
    if let Ok(fallback) = conditional.get_attr("else_branch")
        && !fallback.is_none()
        && !fallback.is_undefined()
    {
        lines.push(format!("{indent}else"));
        for equation in items(&fallback)? {
            lines.push(render_when_equation(&equation, cfg, &inner)?);
        }
    }
    lines.push(format!("{indent}end if;"));
    Ok(lines.join("\n"))
}

fn render_call_outputs(call: &Value, cfg: &ExprConfig, indent: &str) -> RenderResult {
    let outputs = items(&field(call, "outputs", "when multi-output call")?)?
        .iter()
        .map(|output| target_name(output, cfg))
        .collect::<Result<Vec<_>, _>>()?;
    let function = expression(call, "function", cfg)?;
    Ok(format!("{indent}({}) = {function};", outputs.join(", ")))
}

fn target_name(target: &Value, cfg: &ExprConfig) -> RenderResult {
    super::emitted_variable_symbol(&render_serialized_name(target), cfg)
}

fn expression(node: &Value, attr: &'static str, cfg: &ExprConfig) -> RenderResult {
    render_expression(&field(node, attr, "when equation")?, cfg)
}

fn field(
    node: &Value,
    attr: &'static str,
    context: &'static str,
) -> Result<Value, minijinja::Error> {
    let value = node
        .get_attr(attr)
        .map_err(|err| render_err(format!("{context} is missing `{attr}`: {err}")))?;
    if value.is_undefined() {
        return Err(render_err(format!("{context} is missing `{attr}`")));
    }
    Ok(value)
}

fn items(list: &Value) -> Result<Vec<Value>, minijinja::Error> {
    list.try_iter()
        .map(Iterator::collect)
        .map_err(|err| render_err(format!("expected a sequence: {err}")))
}
