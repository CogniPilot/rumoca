//! Expression rendering for the DAE IR expression tree.
//!
//! This module handles recursive rendering of `Expression` variants
//! (Binary, Unary, VarRef, BuiltinCall, FunctionCall, Literal, If,
//! Array, Tuple, Range, ArrayComprehension, Index, FieldAccess).

use super::{ExprConfig, IfStyle, RenderResult, render_vec_with_capacity};
use crate::errors::render_err;
use minijinja::Value;

/// Access a named field from a Value, checking that it exists (not undefined/none).
///
/// Serialized Rust enums produce map-like Values where variant names are keys.
/// minijinja maps return `Ok(undefined)` for missing keys instead of `Err`,
/// so we must check that the returned value is not undefined/none.
/// We try both `get_attr` and `get_item` — `get_attr` may return `Ok(undefined)`
/// for map-like Values even when `get_item` would succeed.
pub(crate) fn get_field(value: &Value, name: &str) -> Result<Value, minijinja::Error> {
    // Try get_attr first
    if let Ok(result) = value.get_attr(name)
        && !result.is_undefined()
        && !result.is_none()
    {
        return Ok(result);
    }
    // Fall back to get_item (maps, sequences)
    if let Ok(result) = value.get_item(&Value::from(name))
        && !result.is_undefined()
        && !result.is_none()
    {
        return Ok(result);
    }
    Err(minijinja::Error::new(
        minijinja::ErrorKind::UndefinedError,
        format!("field '{}' not found", name),
    ))
}

pub(crate) fn is_variant(value: &Value, name: &str) -> bool {
    get_field(value, name).is_ok() || super::value_to_string(value) == name
}

/// Recursively render an expression to a string.
pub(crate) fn render_expression(expr: &Value, cfg: &ExprConfig) -> RenderResult {
    if let Ok(binary) = get_field(expr, "Binary") {
        return render_binary(&binary, cfg);
    }
    if let Ok(unary) = get_field(expr, "Unary") {
        return render_unary(&unary, cfg);
    }
    if let Ok(var_ref) = get_field(expr, "VarRef") {
        return render_var_ref(&var_ref, cfg);
    }
    if let Ok(builtin) = get_field(expr, "BuiltinCall") {
        return render_builtin(&builtin, cfg);
    }
    if let Ok(func_call) = get_field(expr, "FunctionCall") {
        return render_function_call(&func_call, cfg);
    }
    if let Ok(literal) = get_field(expr, "Literal") {
        return render_literal(&literal, cfg);
    }
    if let Ok(if_expr) = get_field(expr, "If") {
        return render_if(&if_expr, cfg);
    }
    if let Ok(array) = get_field(expr, "Array") {
        return render_array(&array, cfg);
    }
    if let Ok(tuple) = get_field(expr, "Tuple") {
        return render_tuple(&tuple, cfg);
    }
    if let Ok(range) = get_field(expr, "Range") {
        return render_range(&range, cfg);
    }
    if let Ok(array_comp) = get_field(expr, "ArrayComprehension") {
        return render_array_comprehension(&array_comp, cfg);
    }
    if let Ok(index) = get_field(expr, "Index") {
        return render_index(&index, cfg);
    }
    if let Ok(field_access) = get_field(expr, "FieldAccess") {
        return render_field_access(&field_access, cfg);
    }
    if let Ok(conversion) = get_field(expr, "StringConversion") {
        return render_string_conversion(&conversion, cfg);
    }
    // Unit variants (e.g. Empty) serialize as plain strings, not objects,
    // so get_field() won't match them — check string representation instead.
    let s = expr.to_string();
    if s == "Empty" {
        return Ok("0".to_string());
    }
    Err(render_err(format!("unhandled Expression variant: {expr}")))
}

fn render_binary(binary: &Value, cfg: &ExprConfig) -> RenderResult {
    let lhs = get_field(binary, "lhs")
        .map_err(|_| render_err("Binary expression missing 'lhs' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    let rhs = get_field(binary, "rhs")
        .map_err(|_| render_err("Binary expression missing 'rhs' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    let op_value =
        get_field(binary, "op").map_err(|_| render_err("Binary expression missing 'op' field"))?;
    if is_mul_elem_op(&op_value)
        && let Some(func) = &cfg.mul_elem_fn
    {
        return Ok(format!("{func}({lhs}, {rhs})"));
    }
    // Use function-call form for power when power_fn is configured
    // (avoids CasADi MX __pow__ SystemError with integer exponents),
    // or when the power config starts with an alphabetic character
    // (e.g., "pow" for C targets).
    if is_exp_op(&op_value) {
        if let Some(ref power_fn) = cfg.power_fn {
            return Ok(format!("{power_fn}({lhs}, {rhs})"));
        }
        if cfg
            .power
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_alphabetic())
        {
            return Ok(format!("{}({lhs}, {rhs})", cfg.power));
        }
    }
    // Use function-call form for logical operators when the op string
    // looks like a qualified function name (e.g. "ca.logic_and").
    if is_variant(&op_value, "And") && rumoca_core::has_top_level_dot(&cfg.and_op) {
        return Ok(format!("{}({}, {})", cfg.and_op, lhs, rhs));
    }
    if is_variant(&op_value, "Or") && rumoca_core::has_top_level_dot(&cfg.or_op) {
        return Ok(format!("{}({}, {})", cfg.or_op, lhs, rhs));
    }
    let op_str = get_binop_string(&op_value, cfg)?;
    Ok(format!("({lhs} {op_str} {rhs})"))
}

pub(crate) fn is_exp_op(op: &Value) -> bool {
    is_variant(op, "Exp") || is_variant(op, "ExpElem")
}

pub(crate) fn is_mul_elem_op(op: &Value) -> bool {
    is_variant(op, "MulElem")
}

pub(crate) fn get_binop_string(op: &Value, cfg: &ExprConfig) -> RenderResult {
    // Modelica output keeps the source operator: an elementwise `.*` between
    // two vectors is not the scalar product `*` (MLS §10.6.5), and `<>` is
    // Modelica's inequality.
    if cfg.modelica_builtins {
        for (variant, text) in [
            ("AddElem", ".+"),
            ("SubElem", ".-"),
            ("MulElem", ".*"),
            ("DivElem", "./"),
            ("ExpElem", ".^"),
            ("Neq", "<>"),
        ] {
            if is_variant(op, variant) {
                return Ok(text.to_string());
            }
        }
    }
    if is_variant(op, "Add") || is_variant(op, "AddElem") {
        return Ok("+".to_string());
    }
    if is_variant(op, "Sub") || is_variant(op, "SubElem") {
        return Ok("-".to_string());
    }
    if is_variant(op, "Mul") || is_variant(op, "MulElem") {
        return Ok("*".to_string());
    }
    if is_variant(op, "Div") || is_variant(op, "DivElem") {
        return Ok("/".to_string());
    }
    if is_variant(op, "Exp") || is_variant(op, "ExpElem") {
        return Ok(cfg.power.clone());
    }
    if is_variant(op, "And") {
        return Ok(cfg.and_op.clone());
    }
    if is_variant(op, "Or") {
        return Ok(cfg.or_op.clone());
    }
    if is_variant(op, "Lt") {
        return Ok("<".to_string());
    }
    if is_variant(op, "Le") {
        return Ok("<=".to_string());
    }
    if is_variant(op, "Gt") {
        return Ok(">".to_string());
    }
    if is_variant(op, "Ge") {
        return Ok(">=".to_string());
    }
    if is_variant(op, "Eq") {
        return Ok("==".to_string());
    }
    if is_variant(op, "Neq") {
        return Ok("!=".to_string());
    }
    Err(render_err(format!(
        "unhandled binary operator variant: {op}"
    )))
}

fn render_unary(unary: &Value, cfg: &ExprConfig) -> RenderResult {
    let rhs = get_field(unary, "rhs")
        .map_err(|_| render_err("Unary expression missing 'rhs' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    let op =
        get_field(unary, "op").map_err(|_| render_err("Unary expression missing 'op' field"))?;
    // Use function-call form for Not when not_op is a qualified function name.
    if is_variant(&op, "Not") && rumoca_core::has_top_level_dot(&cfg.not_op) {
        return Ok(format!("{}({})", cfg.not_op, rhs));
    }
    let op_str = get_unop_string(&op, cfg)?;
    Ok(format!("({op_str}{rhs})"))
}

pub(crate) fn get_unop_string(op: &Value, cfg: &ExprConfig) -> RenderResult {
    if is_variant(op, "Minus") || is_variant(op, "DotMinus") {
        return Ok("-".to_string());
    }
    if is_variant(op, "Plus") || is_variant(op, "DotPlus") {
        return Ok("+".to_string());
    }
    if is_variant(op, "Not") {
        return Ok(cfg.not_op.clone());
    }
    Err(render_err(format!(
        "unhandled unary operator variant: {op}"
    )))
}

fn render_var_ref(var_ref: &Value, cfg: &ExprConfig) -> RenderResult {
    let raw_name = render_name_field(var_ref, "name", "VarRef")?;
    if let Some(aliases) = cfg.condition_aliases.as_ref()
        && let Some(relation) =
            condition_alias_relation(aliases, &var_ref_source_ref(&raw_name, var_ref)?)?
    {
        return render_expression(&relation, cfg);
    }

    let subscripts = render_subscripts(var_ref, cfg)?;
    if subscripts.is_empty() {
        if let Some((_, value)) = cfg
            .substitutions
            .iter()
            .rev()
            .find(|(name, _)| name == &raw_name)
        {
            return Ok(value.clone());
        }
        if let Some(literal) =
            super::symbol_alloc::lookup_indexed_symbol(cfg.literal_symbols.as_ref(), &raw_name)?
        {
            return Ok(literal);
        }
        super::emitted_variable_symbol(&raw_name, cfg)
    } else if cfg.subscript_underscore {
        // Underscore style: x[1] -> x_1, x[1,2] -> x_1_2.
        let compact_subscripts = subscripts.replace(' ', "");
        let source_ref = format!("{raw_name}[{compact_subscripts}]");
        if let Some(symbol) = super::lookup_symbol_value(cfg.symbols.as_ref(), &source_ref) {
            return Ok(symbol);
        }
        let name = super::emitted_symbol(&raw_name, cfg)?;
        Ok(format!("{}_{}", name, compact_subscripts.replace(',', "_")))
    } else {
        let name = super::emitted_variable_symbol(&raw_name, cfg)?;
        Ok(format!("{}[{}]", name, subscripts))
    }
}

fn var_ref_source_ref(raw_name: &str, var_ref: &Value) -> RenderResult {
    let subscripts = render_source_subscripts(var_ref)?;
    if subscripts.is_empty() {
        Ok(raw_name.to_string())
    } else {
        Ok(format!("{raw_name}[{subscripts}]"))
    }
}

fn render_source_subscripts(var_ref: &Value) -> RenderResult {
    let Some(subs) = get_field(var_ref, "subscripts").ok() else {
        return Ok(String::new());
    };
    let len = subs
        .len()
        .ok_or_else(|| render_err("VarRef subscripts field is not a sequence"))?;
    if len == 0 {
        return Ok(String::new());
    }

    // Alias keys describe Modelica source references in both templates and IR.
    let cfg = ExprConfig {
        one_based_index: true,
        sanitize_dots: false,
        modelica_builtins: true,
        ..Default::default()
    };
    let mut sub_strs = render_vec_with_capacity(len, "VarRef rendered subscript count")?;
    for i in 0..len {
        let sub = subs
            .get_item(&Value::from(i))
            .map_err(|err| render_err(format!("VarRef subscript {i} is inaccessible: {err}")))?;
        if sub.is_undefined() || sub.is_none() {
            return Err(render_err(format!("VarRef subscript {i} is missing")));
        }
        sub_strs.push(render_subscript(&sub, &cfg)?);
    }
    Ok(sub_strs.join(","))
}

fn condition_alias_relation(
    aliases: &Value,
    source_ref: &str,
) -> Result<Option<Value>, minijinja::Error> {
    let len = aliases
        .len()
        .ok_or_else(|| render_err("condition_aliases field is not a sequence"))?;
    for i in 0..len {
        let alias = aliases.get_item(&Value::from(i)).map_err(|err| {
            render_err(format!(
                "condition_aliases entry {i} is inaccessible: {err}"
            ))
        })?;
        if alias.is_undefined() || alias.is_none() {
            return Err(render_err(format!(
                "condition_aliases entry {i} is missing"
            )));
        }
        let condition = get_field(&alias, "condition").map_err(|err| {
            render_err(format!(
                "condition_aliases entry {i} missing condition: {err}"
            ))
        })?;
        let condition_ref = condition_source_ref(&condition)?;
        if condition_ref == source_ref {
            return get_field(&alias, "relation").map(Some).map_err(|err| {
                render_err(format!(
                    "condition_aliases entry {i} missing relation: {err}"
                ))
            });
        }
    }
    no_condition_alias_relation()
}

fn no_condition_alias_relation() -> Result<Option<Value>, minijinja::Error> {
    Ok(Option::None)
}

fn condition_source_ref(condition: &Value) -> Result<String, minijinja::Error> {
    let var_ref = get_field(condition, "VarRef")
        .map_err(|err| render_err(format!("condition alias is not a VarRef: {err}")))?;
    let raw_name = render_name_field(&var_ref, "name", "condition alias VarRef")?;
    var_ref_source_ref(&raw_name, &var_ref)
}

fn render_name_field(value: &Value, field: &str, context: &str) -> RenderResult {
    let name = get_field(value, field)
        .map_err(|err| render_err(format!("{context} missing '{field}' field: {err}")))?;
    let rendered = render_serialized_name(&name);
    if rendered.is_empty() {
        return Err(render_err(format!(
            "{context} '{field}' field resolved to an empty name"
        )));
    }
    Ok(rendered)
}

pub(crate) fn render_serialized_name(value: &Value) -> String {
    if let Ok(name) = get_field(value, "name") {
        return render_serialized_name(&name);
    }
    if let Ok(name) = get_field(value, "0") {
        return super::value_to_string(&name);
    }
    super::value_to_string(value)
}

fn render_subscripts(var_ref: &Value, cfg: &ExprConfig) -> RenderResult {
    let Some(subs) = get_field(var_ref, "subscripts").ok() else {
        return Ok(String::new());
    };
    let len = subs
        .len()
        .ok_or_else(|| render_err("VarRef subscripts field is not a sequence"))?;
    if len == 0 {
        return Ok(String::new());
    }

    let mut sub_strs = Vec::new();
    for i in 0..len {
        match subs.get_item(&Value::from(i)) {
            Ok(sub) if !sub.is_undefined() && !sub.is_none() => {
                sub_strs.push(render_subscript(&sub, cfg)?);
            }
            Ok(_) => return Err(render_err(format!("VarRef subscript {i} is missing"))),
            Err(err) => {
                return Err(render_err(format!(
                    "VarRef subscript {i} is inaccessible: {err}"
                )));
            }
        }
    }

    Ok(sub_strs.join(", "))
}

pub(crate) fn render_subscript(sub: &Value, cfg: &ExprConfig) -> RenderResult {
    if let Ok(idx) = get_field(sub, "Index") {
        let val = subscript_index_value(&idx)?;
        return if cfg.one_based_index || cfg.subscript_underscore {
            Ok(format!("{}", val))
        } else {
            Ok(format!("{}", val - 1))
        };
    }
    if get_field(sub, "Colon").is_ok() {
        return Ok(":".to_string());
    }
    if let Ok(expr) = get_field(sub, "Expr") {
        let expr = get_field(&expr, "expr").unwrap_or(expr);
        return render_expression(&expr, cfg);
    }
    Err(render_err(format!("unhandled Subscript variant: {sub}")))
}

pub(crate) fn subscript_index_value(index: &Value) -> Result<i64, minijinja::Error> {
    let mut value = index.clone();
    for _ in 0..4 {
        if let Some(index) = value.as_i64() {
            return Ok(index);
        }
        let Ok(nested) = get_field(&value, "value") else {
            break;
        };
        value = nested;
    }
    Err(render_err("subscript Index value is not an integer"))
}

fn render_builtin(builtin: &Value, cfg: &ExprConfig) -> RenderResult {
    let func_name = render_builtin_name(builtin)?;

    // Strip semantic wrappers that don't map to any runtime function.
    // These must be handled before render_args() to avoid rendering the
    // wrapper arguments as a flat list.
    match func_name.as_str() {
        "Smooth" | "NoEvent" | "Homotopy" if !cfg.modelica_builtins => {
            let args_val = get_field(builtin, "args")?;
            // Smooth: arg[1] is the expression (arg[0] is smoothness order)
            // Homotopy: arg[0] is the actual expression (arg[1] is simplified)
            // NoEvent: arg[0] is the expression
            //
            // Homotopy renders as `actual`: MLS 3.6 §3.7.4.3 defines the
            // operator through `lambda*actual + (1 - lambda)*simplified` and
            // explicitly permits the trivial implementation
            // `homotopy(actual, simplified) = actual`. A rendered backend has no
            // initialization continuation to sweep lambda with, so `actual` is
            // the whole of its semantics.
            //
            // This is the same reading the Solve runtime gives at simulation
            // time: it allocates a hidden `P` slot for lambda and seeds it to
            // 1.0, and `lambda*actual + (1 - lambda)*simplified` at lambda = 1
            // is exactly `actual`. The one place the two differ is
            // *initialization* of a multi-rooted system, where the Solve runtime
            // additionally walks lambda from 0 to 1 and so may select a
            // different root than a cold solve from `actual` alone would. Both
            // are conforming; the continuation is rumoca policy for the Solve
            // runtime, not an MLS requirement on every backend.
            let idx = if func_name == "Smooth" { 1 } else { 0 };
            let inner = required_arg(&args_val, idx, &format!("BuiltinCall {func_name}"))?;
            return render_expression(&inner, cfg);
        }
        // A Modelica text dump prints the operator as written (MLS 3.7 §16).
        "Sample" | "Clock" | "Previous" | "Hold" | "FirstTick" | "NoClock" | "SubSample"
        | "SuperSample" | "ShiftSample" | "BackSample"
            if cfg.modelica_builtins => {}
        "Sample" => {
            return Err(render_err(
                "BuiltinCall Sample must be lowered into clock/event metadata and ordinary equations before template rendering",
            ));
        }
        "Clock" | "Previous" | "Hold" | "FirstTick" | "NoClock" | "SubSample" | "SuperSample"
        | "ShiftSample" | "BackSample" => {
            return Err(render_err(format!(
                "BuiltinCall {func_name} must be lowered with its clock schedule before template rendering"
            )));
        }
        _ => {}
    }

    // Handle Min/Max/Sum with single Array argument: expand to chained calls.
    // Modelica `min({a,b,c})` → C `fmin(fmin(a,b),c)` (not `fmin((double[]){a,b,c})`)
    if !cfg.modelica_builtins
        && matches!(func_name.as_str(), "Min" | "Max" | "Sum")
        && let args_val = get_field(builtin, "args")?
        && args_val.len() == Some(1)
        && let Ok(first_arg) = args_val.get_item(&Value::from(0))
    {
        // Direct Array argument: expand inline
        if let Ok(array) = get_field(&first_arg, "Array")
            && let Ok(elements) = get_field(&array, "elements")
        {
            let len = elements.len().unwrap_or(0);
            if len > 0 {
                return render_chained_minmaxsum(&func_name, &elements, len, cfg);
            }
        }
        // ArrayComprehension argument for C targets: unroll to chained sum
        if func_name == "Sum"
            && matches!(cfg.if_style, super::IfStyle::Ternary)
            && let Ok(comprehension) = get_field(&first_arg, "ArrayComprehension")
            && let Ok(elements) = try_unroll_c_comprehension_elements(&comprehension, cfg)
        {
            return render_chained_minmaxsum_elements(&func_name, elements, cfg);
        }
    }

    let args = render_args(builtin, cfg)?;

    if cfg.modelica_builtins {
        return Ok(render_builtin_modelica(&func_name, &args, cfg));
    }
    render_builtin_python(&func_name, &args, cfg)
}

fn render_builtin_name(builtin: &Value) -> RenderResult {
    let name = get_field(builtin, "function")
        .map_err(|err| render_err(format!("BuiltinCall missing 'function' field: {err}")))?;
    let rendered = super::value_to_string(&name);
    if rendered.is_empty() {
        return Err(render_err(
            "BuiltinCall 'function' field resolved to an empty name",
        ));
    }
    Ok(rendered)
}

fn required_arg(args: &Value, index: usize, context: &str) -> Result<Value, minijinja::Error> {
    let len = args
        .len()
        .ok_or_else(|| render_err(format!("{context} args is not a sequence")))?;
    if index >= len {
        return Err(render_err(format!(
            "{context} missing required argument {index}"
        )));
    }
    let arg = args
        .get_item(&Value::from(index))
        .map_err(|err| render_err(format!("{context} argument {index} is inaccessible: {err}")))?;
    if arg.is_undefined() || arg.is_none() {
        return Err(render_err(format!(
            "{context} missing required argument {index}"
        )));
    }
    Ok(arg)
}

/// Render builtins using Modelica names (abs, min, max, etc.).
fn render_builtin_modelica(func_name: &str, args: &str, _cfg: &ExprConfig) -> String {
    match func_name {
        "Der" => format!("der({})", args),
        "Pre" => format!("pre({})", args),
        "Abs" => format!("abs({})", args),
        "Sign" => format!("sign({})", args),
        "Sqrt" => format!("sqrt({})", args),
        "Sin" => format!("sin({})", args),
        "Cos" => format!("cos({})", args),
        "Tan" => format!("tan({})", args),
        "Asin" => format!("asin({})", args),
        "Acos" => format!("acos({})", args),
        "Atan" => format!("atan({})", args),
        "Atan2" => format!("atan2({})", args),
        "Sinh" => format!("sinh({})", args),
        "Cosh" => format!("cosh({})", args),
        "Tanh" => format!("tanh({})", args),
        "Exp" => format!("exp({})", args),
        "Log" => format!("log({})", args),
        "Log10" => format!("log10({})", args),
        "Floor" => format!("floor({})", args),
        "Integer" => format!("integer({})", args),
        "Ceil" => format!("ceil({})", args),
        "Min" => format!("min({})", args),
        "Max" => format!("max({})", args),
        "Sum" => format!("sum({})", args),
        "Transpose" => format!("transpose({})", args),
        "Zeros" => format!("zeros({})", args),
        "Ones" => format!("ones({})", args),
        "Identity" => format!("identity({})", args),
        "Cross" => format!("cross({})", args),
        "Div" => format!("div({})", args),
        "Mod" => format!("mod({})", args),
        "Rem" => format!("rem({})", args),
        // MLS §3.7.4.5 spells the operator in camel case; the lowercase fallback
        // below would emit Modelica that no longer names the builtin.
        "SemiLinear" => format!("semiLinear({})", args),
        "NoEvent" => format!("noEvent({})", args),
        // The clock operators of MLS 3.7 §16 are spelled in camel case, and
        // the clock constructor is `Clock`.
        "Clock" => format!("Clock({})", args),
        "FirstTick" => format!("firstTick({})", args),
        "NoClock" => format!("noClock({})", args),
        "SubSample" => format!("subSample({})", args),
        "SuperSample" => format!("superSample({})", args),
        "ShiftSample" => format!("shiftSample({})", args),
        "BackSample" => format!("backSample({})", args),
        _ => format!("{}({})", func_name.to_lowercase(), args),
    }
}

/// Render builtins using Python/CasADi names (fabs, fmin, fmax, etc.).
fn render_builtin_python(func_name: &str, args: &str, cfg: &ExprConfig) -> RenderResult {
    Ok(match func_name {
        "Der" => format!("der({})", args),
        "Pre" => format!("pre({})", args),
        "Abs" => format!("{}fabs({})", cfg.prefix, args),
        "Sign" => format!("{}sign({})", cfg.prefix, args),
        "Sqrt" => format!("{}sqrt({})", cfg.prefix, args),
        "Sin" => format!("{}sin({})", cfg.prefix, args),
        "Cos" => format!("{}cos({})", cfg.prefix, args),
        "Tan" => format!("{}tan({})", cfg.prefix, args),
        "Asin" => format!("{}asin({})", cfg.prefix, args),
        "Acos" => format!("{}acos({})", cfg.prefix, args),
        "Atan" => format!("{}atan({})", cfg.prefix, args),
        "Atan2" => format!("{}atan2({})", cfg.prefix, args),
        "Sinh" => format!("{}sinh({})", cfg.prefix, args),
        "Cosh" => format!("{}cosh({})", cfg.prefix, args),
        "Tanh" => format!("{}tanh({})", cfg.prefix, args),
        "Exp" => format!("{}exp({})", cfg.prefix, args),
        "Log" => format!("{}log({})", cfg.prefix, args),
        "Log10" => format!("{}log10({})", cfg.prefix, args),
        "Floor" => format!("{}floor({})", cfg.prefix, args),
        "Integer" => format!("{}floor({})", cfg.prefix, args),
        "Ceil" => format!("{}ceil({})", cfg.prefix, args),
        "Min" => format!("{}fmin({})", cfg.prefix, args),
        "Max" => format!("{}fmax({})", cfg.prefix, args),
        "Sum" => {
            if cfg.sum_fn == "sum1" {
                // Default: use prefix (e.g., ca.sum1 for CasADi, sum1 for others)
                format!("{}sum1({})", cfg.prefix, args)
            } else {
                // Template-configured: use sum_fn as-is (e.g., __rumoca_sum, _sum)
                format!("{}({})", cfg.sum_fn, args)
            }
        }
        // MLS transpose exchanges only axes zero and one. Python's `.T`
        // reverses every axis for rank greater than two, so emit the exact
        // permutation explicitly for tensor-capable targets.
        "Transpose" => format!("{}swapaxes({}, 0, 1)", cfg.prefix, args),
        "Zeros" => format!("{}zeros({})", cfg.prefix, args),
        "Ones" => format!("{}ones({})", cfg.prefix, args),
        "Identity" => format!("{}eye({})", cfg.prefix, args),
        "Cross" => format!("{}cross({})", cfg.prefix, args),
        "Div" => format!("{}div({})", cfg.prefix, args),
        "Mod" => format!("{}fmod({})", cfg.prefix, args),
        "Rem" => format!("{}remainder({})", cfg.prefix, args),
        "Fill" => {
            return Err(render_err(format!(
                "fill({args}) is not lowerable on this expression path"
            )));
        }
        "Size" => {
            return Err(render_err(format!(
                "size({args}) is not lowerable on this expression path"
            )));
        }
        "Interval" => {
            // interval(u) — clocked partition intrinsic (MLS §16.10)
            // In continuous simulation, return the clock period if known
            "0.0".to_string()
        }
        _ => format!("{}({})", func_name.to_lowercase(), args),
    })
}

/// Expand `min({a,b,c})` → `fmin(fmin(a,b),c)` (or `fmax`, or `((a)+(b)+(c))` for sum).
fn render_chained_minmaxsum(
    func_name: &str,
    elements: &Value,
    len: usize,
    cfg: &ExprConfig,
) -> RenderResult {
    let mut elem_strs = Vec::new();
    for i in 0..len {
        match elements.get_item(&Value::from(i)) {
            Ok(elem) if !elem.is_undefined() && !elem.is_none() => {
                elem_strs.push(render_expression(&elem, cfg)?);
            }
            Ok(_) => {
                return Err(render_err(format!(
                    "{func_name} array argument missing element {i}"
                )));
            }
            Err(err) => {
                return Err(render_err(format!(
                    "{func_name} array argument element {i} is inaccessible: {err}"
                )));
            }
        }
    }
    render_chained_minmaxsum_elements(func_name, elem_strs, cfg)
}

fn render_chained_minmaxsum_elements(
    func_name: &str,
    mut elem_strs: Vec<String>,
    cfg: &ExprConfig,
) -> RenderResult {
    if elem_strs.is_empty() {
        if func_name == "Sum" {
            return Ok("REAL_C(0.0)".to_string());
        }
        return Err(render_err(format!("{func_name} array argument is empty")));
    }
    if elem_strs.len() == 1 {
        return Ok(elem_strs.remove(0));
    }
    match func_name {
        "Sum" => {
            // sum({a,b,c}) → ((a) + (b) + (c))
            let parts: Vec<String> = elem_strs.iter().map(|s| format!("({})", s)).collect();
            Ok(format!("({})", parts.join(" + ")))
        }
        _ => {
            // Min/Max: chain fmin/fmax calls
            let fn_name = if func_name == "Min" {
                if cfg.modelica_builtins { "min" } else { "fmin" }
            } else {
                if cfg.modelica_builtins { "max" } else { "fmax" }
            };
            let prefix = &cfg.prefix;
            let mut result = elem_strs[0].clone();
            for elem in &elem_strs[1..] {
                result = format!("{prefix}{fn_name}({result}, {elem})");
            }
            Ok(result)
        }
    }
}

fn render_function_call(func_call: &Value, cfg: &ExprConfig) -> RenderResult {
    let raw_name = render_name_field(func_call, "name", "FunctionCall")?;

    if !cfg.modelica_builtins
        && matches!(
            raw_name.as_str(),
            "Clock"
                | "previous"
                | "hold"
                | "firstTick"
                | "noClock"
                | "subSample"
                | "superSample"
                | "shiftSample"
                | "backSample"
        )
    {
        return Err(render_err(format!(
            "FunctionCall {raw_name} must be lowered with its clock schedule before template rendering"
        )));
    }

    // Map Modelica standard library math functions to builtins
    if let Some(builtin) = resolve_modelica_math_function(&raw_name) {
        let args = render_args(func_call, cfg)?;
        return render_builtin_python(builtin, &args, cfg);
    }

    let name = quoted_function_name(super::emitted_symbol(&raw_name, cfg)?, cfg);

    let args = render_args(func_call, cfg)?;
    Ok(format!("{}({})", name, args))
}

/// The name of a called function, as one quoted identifier when it is dotted
/// and the target asks for that (`quote_function_names`).
pub(crate) fn quoted_function_name(name: String, cfg: &ExprConfig) -> String {
    if cfg.quote_function_names {
        super::modelica_flat_name(name)
    } else {
        name
    }
}

/// Map Modelica.Math.* function names to their BuiltinCall equivalents.
/// Returns the builtin function name (e.g., "Sin", "Cos") if recognized.
fn resolve_modelica_math_function(name: &str) -> Option<&'static str> {
    match name {
        "Modelica.Math.sin" => Some("Sin"),
        "Modelica.Math.cos" => Some("Cos"),
        "Modelica.Math.tan" => Some("Tan"),
        "Modelica.Math.asin" => Some("Asin"),
        "Modelica.Math.acos" => Some("Acos"),
        "Modelica.Math.atan" => Some("Atan"),
        "Modelica.Math.atan2" => Some("Atan2"),
        "Modelica.Math.sinh" => Some("Sinh"),
        "Modelica.Math.cosh" => Some("Cosh"),
        "Modelica.Math.tanh" => Some("Tanh"),
        "Modelica.Math.exp" => Some("Exp"),
        "Modelica.Math.log" => Some("Log"),
        "Modelica.Math.log10" => Some("Log10"),
        _ => None,
    }
}

pub(crate) fn render_args(call: &Value, cfg: &ExprConfig) -> RenderResult {
    let Some(args) = get_field(call, "args").ok() else {
        return Ok(String::new());
    };
    let len = args
        .len()
        .ok_or_else(|| render_err("function arguments field is not a sequence"))?;

    let mut arg_strs = Vec::new();
    for i in 0..len {
        match args.get_item(&Value::from(i)) {
            Ok(arg) if !arg.is_undefined() && !arg.is_none() => {
                arg_strs.push(render_expression(&arg, cfg)?);
            }
            Ok(_) => return Err(render_err(format!("function argument {i} is missing"))),
            Err(err) => {
                return Err(render_err(format!(
                    "function argument {i} is inaccessible: {err}"
                )));
            }
        }
    }

    Ok(arg_strs.join(", "))
}

fn render_literal(literal: &Value, cfg: &ExprConfig) -> RenderResult {
    let literal_value = get_field(literal, "value").unwrap_or_else(|_| literal.clone());
    if let Ok(real) = get_field(&literal_value, "Real") {
        let real = spanned_literal_value(real);
        if cfg.float_literals {
            let s = real.to_string();
            return Ok(render_c_float_literal(&s));
        }
        return Ok(real.to_string());
    }
    if let Ok(int) = get_field(&literal_value, "Integer") {
        let int = spanned_literal_value(int);
        if cfg.float_literals {
            return Ok(format!("{}.0f", int));
        }
        return Ok(int.to_string());
    }
    if let Ok(b) = get_field(&literal_value, "Boolean") {
        let b = spanned_literal_value(b);
        return Ok(if b.is_true() {
            cfg.true_val.clone()
        } else {
            cfg.false_val.clone()
        });
    }
    if let Ok(s) = get_field(&literal_value, "String") {
        let s = spanned_literal_value(s);
        if cfg.modelica_builtins {
            return Ok(super::modelica_string_filter(s.to_string()));
        }
        return Ok(format!("\"{}\"", s));
    }
    Err(render_err(format!(
        "unhandled literal variant: {literal_value}"
    )))
}

fn spanned_literal_value(value: Value) -> Value {
    get_field(&value, "value").unwrap_or(value)
}

fn render_c_float_literal(literal_text: &str) -> String {
    if literal_text.contains(['.', 'e', 'E']) {
        format!("{literal_text}f")
    } else {
        format!("{literal_text}.0f")
    }
}

fn render_if(if_expr: &Value, cfg: &ExprConfig) -> RenderResult {
    let else_branch = get_field(if_expr, "else_branch")
        .and_then(|v| render_expression(&v, cfg))
        .map_err(|err| render_err(format!("If expression invalid else_branch: {err}")))?;

    let branches = get_field(if_expr, "branches")
        .map_err(|err| render_err(format!("If expression missing branches: {err}")))?;
    let len = branches
        .len()
        .ok_or_else(|| render_err("If expression branches is not a sequence"))?;

    render_if_branches(&branches, len, &else_branch, cfg)
}

fn render_if_branches(
    branches: &Value,
    len: usize,
    else_branch: &str,
    cfg: &ExprConfig,
) -> RenderResult {
    let mut result = else_branch.to_string();

    for i in (0..len).rev() {
        let branch = branches
            .get_item(&Value::from(i))
            .map_err(|err| render_err(format!("If expression branch {i} missing: {err}")))?;
        if branch.is_undefined() || branch.is_none() {
            return Err(render_err(format!("If expression branch {i} missing")));
        }
        let cond = branch.get_item(&Value::from(0)).map_err(|err| {
            render_err(format!("If expression branch {i} missing condition: {err}"))
        })?;
        if cond.is_undefined() || cond.is_none() {
            return Err(render_err(format!(
                "If expression branch {i} missing condition"
            )));
        }
        let then = branch
            .get_item(&Value::from(1))
            .map_err(|err| render_err(format!("If expression branch {i} missing value: {err}")))?;
        if then.is_undefined() || then.is_none() {
            return Err(render_err(format!(
                "If expression branch {i} missing value"
            )));
        }

        let cond_str = render_expression(&cond, cfg)?;
        let then_str = render_expression(&then, cfg)?;

        result = match cfg.if_style {
            IfStyle::Function => {
                let fn_name = cfg.if_else_fn.as_deref().unwrap_or("if_else");
                format!(
                    "{}{}({}, {}, {})",
                    cfg.prefix, fn_name, cond_str, then_str, result
                )
            }
            IfStyle::Ternary => {
                format!("({} ? {} : {})", cond_str, then_str, result)
            }
            IfStyle::Modelica => {
                format!("(if {} then {} else {})", cond_str, then_str, result)
            }
        };
    }

    Ok(result)
}

fn render_array(array: &Value, cfg: &ExprConfig) -> RenderResult {
    let Some(elements) = get_field(array, "elements").ok() else {
        return Ok(format!("{}{}", cfg.array_start, cfg.array_end));
    };
    let Some(len) = elements.len() else {
        return Ok(format!("{}{}", cfg.array_start, cfg.array_end));
    };

    let mut elem_strs = Vec::new();
    for i in 0..len {
        if let Ok(elem) = elements.get_item(&Value::from(i)) {
            elem_strs.push(render_expression(&elem, cfg)?);
        }
    }

    // Modelica output keeps the source matrix constructor: `[a, b]` and
    // `[a; b]` concatenate along a dimension (a 1x2 row stays 1x2), whereas
    // `{a, b}` builds a vector. Rendering a row as braces drops a dimension.
    if cfg.modelica_builtins {
        let kind = get_field(array, "kind").ok();
        match kind.as_ref().and_then(|kind| kind.as_str()) {
            Some("Horizontal") => return Ok(format!("[{}]", elem_strs.join(", "))),
            Some("Vertical") => return Ok(format!("[{}]", elem_strs.join("; "))),
            _ => {}
        }
    }

    Ok(format!(
        "{}{}{}",
        cfg.array_start,
        elem_strs.join(", "),
        cfg.array_end
    ))
}

/// Render a tuple expression as `(e1, e2, ...)` (MLS §8.3.1 multi-output function calls).
fn render_tuple(tuple: &Value, cfg: &ExprConfig) -> RenderResult {
    let elements =
        get_field(tuple, "elements").map_err(|_| render_err("Tuple missing 'elements' field"))?;
    let len = elements
        .len()
        .ok_or_else(|| render_err("Tuple 'elements' has no length"))?;

    let mut elem_strs = Vec::new();
    for i in 0..len {
        if let Ok(elem) = elements.get_item(&Value::from(i)) {
            elem_strs.push(render_expression(&elem, cfg)?);
        }
    }

    Ok(format!("({})", elem_strs.join(", ")))
}

/// Render a range expression as `start:step:end` or `start:end`.
/// For Python targets (`python_range = true`), renders as `range(start, end + 1)`
/// or `range(start, end + 1, step)` since Modelica ranges are 1-based inclusive.
fn render_range(range: &Value, cfg: &ExprConfig) -> RenderResult {
    let start = get_field(range, "start")
        .map_err(|_| render_err("Range missing 'start' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    let end = get_field(range, "end")
        .map_err(|_| render_err("Range missing 'end' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    if cfg.python_range {
        let end_plus1 = python_range_end(&end);
        if let Ok(step) = get_field(range, "step") {
            let step_str = render_expression(&step, cfg)?;
            Ok(format!("range({start}, {end_plus1}, {step_str})"))
        } else {
            Ok(format!("range({start}, {end_plus1})"))
        }
    } else if let Ok(step) = get_field(range, "step") {
        let step_str = render_expression(&step, cfg)?;
        Ok(format!("{start}:{step_str}:{end}"))
    } else {
        Ok(format!("{start}:{end}"))
    }
}

/// Compute `end + 1` for Python range (Modelica ranges are inclusive).
/// If end is a simple integer literal, fold it at render time.
fn python_range_end(end: &str) -> String {
    if let Ok(n) = end.parse::<i64>() {
        format!("{}", n + 1)
    } else {
        format!("{end} + 1")
    }
}

/// Render an array-comprehension expression as `{expr for i in range ... if filter}`.
///
/// For C targets (`IfStyle::Ternary`), attempts to unroll the comprehension
/// into an array literal when the range has statically-known integer bounds.
/// Falls back to rendering a 0 literal for empty ranges.
fn render_array_comprehension(array_comp: &Value, cfg: &ExprConfig) -> RenderResult {
    let indices = get_field(array_comp, "indices")
        .map_err(|_| render_err("ArrayComprehension missing 'indices' field"))?;
    let len = indices.len().unwrap_or(0);

    // For C targets, try to unroll the comprehension at render time
    if matches!(cfg.if_style, super::IfStyle::Ternary)
        && len == 1
        && let Ok(elements) = try_unroll_c_comprehension_elements(array_comp, cfg)
    {
        if elements.is_empty() {
            return Ok("REAL_C(0.0)".to_string());
        }
        return Ok(format!(
            "{}{}{}",
            cfg.array_start,
            elements.join(", "),
            cfg.array_end
        ));
    }

    let body = get_field(array_comp, "expr")
        .map_err(|_| render_err("ArrayComprehension missing 'expr' field"))
        .and_then(|v| render_expression(&v, cfg))?;

    let mut index_clauses = Vec::new();
    for i in 0..len {
        let index = indices
            .get_item(&Value::from(i))
            .map_err(|_| render_err("ArrayComprehension index entry missing"))?;
        let name = get_field(&index, "name")
            .map(|v| v.to_string())
            .map_err(|_| render_err("ArrayComprehension index missing 'name' field"))?;
        let range = get_field(&index, "range")
            .map_err(|_| render_err("ArrayComprehension index missing 'range' field"))
            .and_then(|v| render_expression(&v, cfg))?;
        let name = if cfg.quote_dotted && name.contains('$') && !name.starts_with('\'') {
            format!("'{name}'")
        } else {
            name.to_string()
        };
        index_clauses.push(format!("{name} in {range}"));
    }

    let for_clause = if index_clauses.is_empty() {
        String::new()
    } else {
        format!(" for {}", index_clauses.join(", "))
    };
    let filter_clause = if let Ok(filter) = get_field(array_comp, "filter") {
        let cond = render_expression(&filter, cfg)?;
        format!(" if {cond}")
    } else {
        String::new()
    };

    if cfg.python_range {
        Ok(format!("[{body}{for_clause}{filter_clause}]"))
    } else {
        Ok(format!("{{{body}{for_clause}{filter_clause}}}"))
    }
}

/// Try to unroll an array comprehension for C targets.
/// Returns the unrolled expression if the range is statically known,
/// or Err if unrolling is not possible.
fn try_unroll_c_comprehension_elements(
    array_comp: &Value,
    cfg: &ExprConfig,
) -> Result<Vec<String>, minijinja::Error> {
    let indices = get_field(array_comp, "indices")?;
    let index = indices.get_item(&Value::from(0))?;
    let var_name = get_field(&index, "name")
        .map(|v| v.to_string())
        .unwrap_or_else(|_| "i".to_string());

    let range_val = get_field(&index, "range")?;
    let range_str = render_expression(&range_val, cfg)?;
    let parts: Vec<&str> = range_str.splitn(2, ':').collect();
    if parts.len() != 2 {
        return Err(render_err("cannot unroll: non-simple range"));
    }
    let start: i64 = parts[0]
        .trim()
        .parse()
        .map_err(|_| render_err("cannot unroll: non-integer start"))?;
    let end: i64 = parts[1]
        .trim()
        .parse()
        .map_err(|_| render_err("cannot unroll: non-integer end"))?;

    // Empty range
    if start > end {
        return Ok(Vec::new());
    }

    // Get the body expression node (not yet rendered — we need to re-render per iteration)
    let body_node = get_field(array_comp, "expr")?;

    let mut elements = Vec::new();
    for val in start..=end {
        let mut iter_cfg = cfg.clone();
        iter_cfg
            .substitutions
            .push((var_name.clone(), val.to_string()));
        elements.push(render_expression(&body_node, &iter_cfg)?);
    }

    Ok(elements)
}

/// Render an index expression as `base[subscripts]`.
/// For C targets (subscript_underscore=true), bracket subscripts are 0-based
/// since they access via pointer/array (unlike VarRef underscore subscripts
/// which are 1-based naming).
fn render_index(index: &Value, cfg: &ExprConfig) -> RenderResult {
    let base = get_field(index, "base")
        .map_err(|_| render_err("Index missing 'base' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    let subs = get_field(index, "subscripts")
        .map_err(|_| render_err("Index missing 'subscripts' field"))?;
    let len = subs.len().unwrap_or(0);
    let mut sub_strs = Vec::new();
    // For bracket-style Index access on C targets, use 0-based subscripts
    let index_cfg = if cfg.subscript_underscore {
        ExprConfig {
            one_based_index: false,
            subscript_underscore: false, // don't trigger 1-based override
            ..cfg.clone()
        }
    } else {
        cfg.clone()
    };
    for i in 0..len {
        if let Ok(sub) = subs.get_item(&Value::from(i)) {
            sub_strs.push(render_subscript(&sub, &index_cfg)?);
        }
    }
    Ok(format!("{}[{}]", base, sub_strs.join(", ")))
}

/// Render a field access expression as `base.field`.
fn render_field_access(fa: &Value, cfg: &ExprConfig) -> RenderResult {
    let base = get_field(fa, "base")
        .map_err(|_| render_err("FieldAccess missing 'base' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    let field = get_field(fa, "field")
        .map(|v| v.to_string())
        .map_err(|_| render_err("FieldAccess missing 'field'"))?;
    Ok(format!("{base}.{field}"))
}

/// `String(value, ...)` (MLS 3.7 §3.7.1.2). Only a Modelica text dump prints
/// it, with its named options or its format string; every other target is
/// refused by name, since it has no string runtime to print to.
fn render_string_conversion(conversion: &Value, cfg: &ExprConfig) -> RenderResult {
    if !cfg.modelica_builtins {
        return Err(render_err(
            "String conversion has no rendering for this target; only Modelica text prints it",
        ));
    }
    let value = get_field(conversion, "value")
        .map_err(|_| render_err("String conversion missing 'value' field"))?;
    let mut args = vec![render_expression(&value, cfg)?];
    let format = get_field(conversion, "format")
        .map_err(|_| render_err("String conversion missing 'format' field"))?;
    if let Ok(options) = get_field(&format, "Options") {
        for (field, name) in [
            ("minimum_length", "minimumLength"),
            ("left_justified", "leftJustified"),
            ("significant_digits", "significantDigits"),
        ] {
            if let Ok(option) = get_field(&options, field) {
                args.push(format!("{name} = {}", render_expression(&option, cfg)?));
            }
        }
    } else if let Ok(format) = get_field(&format, "Format") {
        let value = get_field(&format, "value")
            .map_err(|_| render_err("String conversion format missing 'value' field"))?;
        args.push(format!("format = {}", render_expression(&value, cfg)?));
    } else {
        return Err(render_err("String conversion has an unknown format"));
    }
    Ok(format!("String({})", args.join(", ")))
}

#[cfg(test)]
mod tests {
    use super::{quoted_function_name, render_c_float_literal, render_expression};
    use crate::codegen::{ExprConfig, IfStyle};
    use minijinja::Value;

    fn c_sum_comprehension(start: i64, end: i64) -> rumoca_core::Expression {
        let integer = |value| rumoca_core::Expression::Literal {
            value: rumoca_core::Literal::Integer(value),
            span: rumoca_core::Span::DUMMY,
        };
        rumoca_core::Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Sum,
            args: vec![rumoca_core::Expression::ArrayComprehension {
                expr: Box::new(rumoca_core::Expression::VarRef {
                    name: rumoca_core::Reference::new("i"),
                    subscripts: Vec::new(),
                    span: rumoca_core::Span::DUMMY,
                }),
                indices: vec![rumoca_core::ComprehensionIndex {
                    binder: rumoca_core::IndexBinderProvenance::Generated,
                    name: "i".to_string(),
                    range: rumoca_core::Expression::Range {
                        start: Box::new(integer(start)),
                        step: None,
                        end: Box::new(integer(end)),
                        span: rumoca_core::Span::DUMMY,
                    },
                }],
                filter: None,
                span: rumoca_core::Span::DUMMY,
            }],
            span: rumoca_core::Span::DUMMY,
        }
    }

    #[test]
    fn test_quoted_function_name_quotes_a_dotted_name_on_request() {
        let mut cfg = ExprConfig::default();
        assert_eq!(quoted_function_name("Lib.f".to_string(), &cfg), "Lib.f");
        cfg.quote_function_names = true;
        assert_eq!(quoted_function_name("Lib.f".to_string(), &cfg), "'Lib.f'");
        assert_eq!(quoted_function_name("'Lib.f'".to_string(), &cfg), "'Lib.f'");
        assert_eq!(quoted_function_name("f".to_string(), &cfg), "f");
    }

    #[test]
    fn test_render_c_float_literal_preserves_scientific_notation() {
        assert_eq!(render_c_float_literal("1e-6"), "1e-6f");
        assert_eq!(render_c_float_literal("1E-6"), "1E-6f");
    }

    #[test]
    fn test_render_c_float_literal_adds_fraction_to_integer_text() {
        assert_eq!(render_c_float_literal("1"), "1.0f");
        assert_eq!(render_c_float_literal("1.25"), "1.25f");
    }

    #[test]
    fn test_render_expr_can_inline_condition_aliases_at_backend_boundary() {
        let condition_ref = rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::generated("c"),
            subscripts: vec![rumoca_core::Subscript::index(1, rumoca_core::Span::DUMMY)],
            span: rumoca_core::Span::DUMMY,
        };
        let relation = rumoca_core::Expression::Binary {
            op: rumoca_core::OpBinary::Lt,
            lhs: Box::new(rumoca_core::Expression::VarRef {
                name: rumoca_core::Reference::generated("time"),
                subscripts: Vec::new(),
                span: rumoca_core::Span::DUMMY,
            }),
            rhs: Box::new(rumoca_core::Expression::Literal {
                value: rumoca_core::Literal::Integer(1),
                span: rumoca_core::Span::DUMMY,
            }),
            span: rumoca_core::Span::DUMMY,
        };
        let aliases = serde_json::json!([
            {
                "condition": {
                    "VarRef": {
                        "name": {
                            "name": "c[1]",
                            "generated": true
                        }
                    }
                },
                "relation": relation
            }
        ]);
        let cfg = ExprConfig {
            condition_aliases: Some(Value::from_serialize(aliases)),
            ..ExprConfig::default()
        };

        let rendered = render_expression(&Value::from_serialize(&condition_ref), &cfg).unwrap();
        assert_eq!(rendered, "(time < 1)");
    }

    #[test]
    fn modelica_dimension_call_inside_a_variable_subscript_retains_its_dialect() {
        use rumoca_core::{BuiltinFunction, Expression, Literal, Reference, Span, Subscript};
        let span = Span::DUMMY;
        let a = Expression::VarRef {
            name: Reference::new("profile"),
            subscripts: Vec::new(),
            span,
        };
        let dim = Expression::BuiltinCall {
            function: BuiltinFunction::Size,
            args: vec![
                a,
                Expression::Literal {
                    value: Literal::Integer(1),
                    span,
                },
            ],
            span,
        };
        let indexed = Expression::VarRef {
            name: Reference::new("profile"),
            subscripts: vec![Subscript::expr(Box::new(dim), span)],
            span,
        };
        for aliases in [None, Some(Value::from_serialize(Vec::<Value>::new()))] {
            let cfg = ExprConfig {
                modelica_builtins: true,
                one_based_index: true,
                condition_aliases: aliases,
                ..ExprConfig::default()
            };
            let result = render_expression(&Value::from_serialize(&indexed), &cfg).unwrap();
            assert_eq!(result, "profile[size(profile, 1)]");
        }
    }

    #[test]
    fn a_string_conversion_prints_as_modelica_text_and_is_refused_elsewhere() {
        use rumoca_core::{DefId, Expression, Literal, Reference, Span, StringConversionFormat};
        let span = Span::DUMMY;
        let literal = |value| Expression::Literal {
            value: Literal::Integer(value),
            span,
        };
        let options = Expression::StringConversion {
            declaration: DefId::new(1),
            value: Box::new(Expression::VarRef {
                name: Reference::new("x"),
                subscripts: Vec::new(),
                span,
            }),
            format: StringConversionFormat::Options {
                minimum_length: Some(Box::new(literal(6))),
                left_justified: None,
                significant_digits: Some(Box::new(literal(3))),
            },
            span,
        };
        let formatted = Expression::StringConversion {
            declaration: DefId::new(1),
            value: Box::new(literal(1)),
            format: StringConversionFormat::Format {
                value: Box::new(Expression::Literal {
                    value: Literal::String("d".to_string()),
                    span,
                }),
            },
            span,
        };
        let modelica = ExprConfig {
            modelica_builtins: true,
            ..ExprConfig::default()
        };
        assert_eq!(
            render_expression(&Value::from_serialize(&options), &modelica).unwrap(),
            "String(x, minimumLength = 6, significantDigits = 3)"
        );
        assert_eq!(
            render_expression(&Value::from_serialize(&formatted), &modelica).unwrap(),
            "String(1, format = \"d\")"
        );
        let error = render_expression(&Value::from_serialize(&options), &ExprConfig::default())
            .expect_err("a target without strings refuses the conversion");
        assert!(
            error.to_string().contains("only Modelica text prints it"),
            "{error}"
        );
    }

    #[test]
    fn test_render_expr_rejects_unlowered_clock_semantics() {
        let expression = rumoca_core::Expression::FunctionCall {
            name: rumoca_core::Reference::new("Clock"),
            args: Vec::new(),
            is_constructor: false,
            span: rumoca_core::Span::DUMMY,
        };
        let error = render_expression(&Value::from_serialize(&expression), &ExprConfig::default())
            .expect_err("clock constructors must never render as numeric stubs");
        assert!(
            error
                .to_string()
                .contains("must be lowered with its clock schedule")
        );
    }

    #[test]
    fn test_render_expr_rejects_unlowered_fill_and_size() {
        // `fill(v, n)` used to render as its first argument and `size(a, d)`
        // as the literal `0` — silent wrong code on any expression that
        // reaches this path unlowered. Both must fail closed instead.
        let array_ref = rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::new("arr"),
            subscripts: Vec::new(),
            span: rumoca_core::Span::DUMMY,
        };
        let one = rumoca_core::Expression::Literal {
            value: rumoca_core::Literal::Integer(1),
            span: rumoca_core::Span::DUMMY,
        };
        for (function, args) in [
            (
                rumoca_core::BuiltinFunction::Fill,
                vec![one.clone(), one.clone()],
            ),
            (rumoca_core::BuiltinFunction::Size, vec![array_ref, one]),
        ] {
            let expression = rumoca_core::Expression::BuiltinCall {
                function,
                args,
                span: rumoca_core::Span::DUMMY,
            };
            let error =
                render_expression(&Value::from_serialize(&expression), &ExprConfig::default())
                    .expect_err("unlowered fill/size must never render as numeric stubs");
            assert!(
                error.to_string().contains("not lowerable"),
                "unexpected error text: {error}"
            );
        }
    }

    #[test]
    fn test_render_python_transpose_swaps_only_the_first_two_axes() {
        let expression = rumoca_core::Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Transpose,
            args: vec![rumoca_core::Expression::VarRef {
                name: rumoca_core::Reference::new("tensor"),
                subscripts: Vec::new(),
                span: rumoca_core::Span::DUMMY,
            }],
            span: rumoca_core::Span::DUMMY,
        };
        let cfg = ExprConfig {
            prefix: "jnp.".to_owned(),
            ..ExprConfig::default()
        };

        assert_eq!(
            render_expression(&Value::from_serialize(&expression), &cfg).unwrap(),
            "jnp.swapaxes(tensor, 0, 1)"
        );
    }

    #[test]
    fn c_sum_of_static_comprehension_is_a_scalar_expression() {
        let cfg = ExprConfig {
            if_style: IfStyle::Ternary,
            array_start: "{".to_string(),
            array_end: "}".to_string(),
            ..ExprConfig::default()
        };

        let rendered = render_expression(&Value::from_serialize(c_sum_comprehension(1, 3)), &cfg)
            .expect("render static comprehension sum");

        assert_eq!(rendered, "((1) + (2) + (3))");
        assert!(
            !rendered.contains('{'),
            "a scalar sum must not be an initializer"
        );
    }

    #[test]
    fn c_sum_of_empty_static_comprehension_is_the_additive_identity() {
        let cfg = ExprConfig {
            if_style: IfStyle::Ternary,
            array_start: "{".to_string(),
            array_end: "}".to_string(),
            ..ExprConfig::default()
        };

        let rendered = render_expression(&Value::from_serialize(c_sum_comprehension(3, 1)), &cfg)
            .expect("render empty comprehension sum");

        assert_eq!(rendered, "REAL_C(0.0)");
    }
}
