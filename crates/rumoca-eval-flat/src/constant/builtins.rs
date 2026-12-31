//! Built-in function implementations for constant evaluation.
//!
//! This module provides implementations of Modelica built-in functions
//! that can be evaluated at compile time (MLS §3.7).
//!
//! Implemented functions:
//! - Mathematical functions (MLS §3.7.3): sin, cos, tan, asin, acos, atan, etc.
//! - Array functions (MLS §10.3): size, ndims, sum, product, fill, zeros, ones, linspace, cat,
//!   and the matrix functions implemented in `array_builtins`
//! - Event-free value functions (MLS §3.7.4): smooth, noEvent
//! - Conversion functions (MLS §3.7.2): integer, div, mod, rem

use super::errors::EvalError;
use super::value::Value;
use rumoca_core::{BuiltinFunction, Span, apply_scalar_binary_math, apply_scalar_unary_math};

/// Evaluate a built-in function call under the default evaluation limits.
pub fn eval_builtin(name: &str, args: &[Value], span: Span) -> Result<Value, EvalError> {
    eval_builtin_within(
        name,
        args,
        span,
        super::EvalLimits::default().max_iterations,
    )
}

/// Evaluate a built-in function call that builds at most `budget` array
/// elements (the evaluator's element budget, [`super::EvalLimits`]).
pub(super) fn eval_builtin_within(
    name: &str,
    args: &[Value],
    span: Span,
    budget: usize,
) -> Result<Value, EvalError> {
    if let Some(result) = eval_vectorized_call(name, args, span) {
        return result;
    }
    if let Some(result) = eval_scalar_math_builtin(name, args, span) {
        return result;
    }
    if let Some(result) = super::array_builtins::eval_array_builtin(name, args, span, budget) {
        return result;
    }
    match name {
        "sqrt" => eval_math_1(args, f64::sqrt, span),
        "abs" => eval_abs(args, span),
        "sign" => eval_sign(args, span),
        "floor" => eval_floor(args, span),
        "ceil" => eval_ceil(args, span),

        // Math functions (two arguments)
        "atan2" => eval_math_2(args, rumoca_core::real_math::atan2, span),
        "min" => eval_min_max(args, true, span),
        "max" => eval_min_max(args, false, span),
        "mod" => eval_mod(args, span),
        "rem" => eval_rem(args, span),

        // Array functions
        "size" => eval_size(args, span),
        "ndims" => eval_ndims(args, span),
        "sum" => eval_sum(args, span),
        "product" => eval_product(args, span),
        "fill" => eval_fill(args, span),
        "zeros" => eval_zeros(args, span),
        "ones" => eval_ones(args, span),
        "linspace" => eval_linspace(args, span),
        "cat" => eval_cat(args, span),

        // Conversion functions
        "integer" => eval_integer(args, span),
        "div" => eval_div(args, span),

        // String functions
        "String" => eval_string_convert(args, span),

        // MLS 3.7 §3.7.4.1 `noEvent(expr)` and §3.7.4.2 `smooth(p, expr)` only
        // govern event generation; their value is the value of `expr`.
        "noEvent" => eval_value_argument(args, 1, 0, span),
        "smooth" => eval_value_argument(args, 2, 1, span),

        _ => Err(EvalError::unknown_function(name, span)),
    }
}

/// Apply a one-argument scalar builtin element-wise to an array actual.
///
/// MLS 3.6 §12.4.6 (referenced from §10.6.12): "Functions with one scalar
/// return value can be applied to arrays element-wise, e.g., if `A` is a vector
/// of reals, then `sin(A)` is a vector where each element is the result of
/// applying the function `sin` to the corresponding element in `A`" —
/// `sin({a, b, c}) = {sin(a), sin(b), sin(c)}`. The array actual is the
/// *foreach argument* of that rule, and the result has its dimension sizes; the
/// recursion carries the rule through a matrix row by row.
///
/// Only the one-argument scalar functions of MLS §3.7.3 (elementary
/// mathematical), §3.7.1 (numeric `abs`/`sign`/`sqrt`) and §3.7.2
/// (event-triggering `floor`/`ceil`/`integer`) are vectorized here, because
/// those are exactly the builtins whose formal parameter is a scalar — an array
/// actual can only be a foreach argument. `size`, `ndims`, `sum`, `product`,
/// `fill`, `cat`, `linspace` and the reduction forms of `min`/`max`
/// declare array formals, so an array actual there is the ordinary call and
/// vectorizing it would change what the model means.
fn eval_vectorized_call(
    name: &str,
    args: &[Value],
    span: Span,
) -> Option<Result<Value, EvalError>> {
    if !is_scalar_argument_builtin(name) {
        return None;
    }
    let [Value::Array(elements)] = args else {
        return None;
    };
    Some(
        elements
            .iter()
            .map(|element| eval_builtin(name, std::slice::from_ref(element), span))
            .collect::<Result<Vec<_>, _>>()
            .map(Value::Array),
    )
}

/// The builtins whose single formal parameter is a scalar (MLS §3.7.1, §3.7.2,
/// §3.7.3), so an array actual is a foreach argument under MLS §12.4.6.
fn is_scalar_argument_builtin(name: &str) -> bool {
    matches!(
        name,
        "sin"
            | "cos"
            | "tan"
            | "asin"
            | "acos"
            | "atan"
            | "sinh"
            | "cosh"
            | "tanh"
            | "exp"
            | "log"
            | "log10"
            | "sqrt"
            | "abs"
            | "sign"
            | "floor"
            | "ceil"
            | "integer"
    )
}

fn eval_scalar_math_builtin(
    name: &str,
    args: &[Value],
    span: Span,
) -> Option<Result<Value, EvalError>> {
    let function = BuiltinFunction::from_name(name)?;
    if !function.is_unary_real_math() {
        return None;
    }
    Some((|| {
        check_arg_count(args, 1, span)?;
        let arg = to_real(&args[0], span)?;
        let value = apply_scalar_unary_math(function, arg)
            .ok_or_else(|| EvalError::function_error("unsupported scalar math builtin", span))?;
        Ok(Value::Real(value))
    })())
}

/// A call instantiation resolved to a function the evaluation does not hold,
/// spelled like a built-in. It names that function (MLS 3.7 §5.3), so the
/// built-in of the same spelling never stands in for it.
pub(super) fn unheld_resolved_call(name: &str, span: Span) -> EvalError {
    EvalError::not_constant(
        format!("`{name}` resolves to a function this evaluation does not hold, not the built-in"),
        span,
    )
}

/// Check if a function name is a known built-in.
pub fn is_builtin(name: &str) -> bool {
    matches!(
        name,
        "sin"
            | "cos"
            | "tan"
            | "asin"
            | "acos"
            | "atan"
            | "sinh"
            | "cosh"
            | "tanh"
            | "exp"
            | "log"
            | "log10"
            | "sqrt"
            | "abs"
            | "sign"
            | "floor"
            | "ceil"
            | "atan2"
            | "min"
            | "max"
            | "mod"
            | "rem"
            | "size"
            | "ndims"
            | "sum"
            | "product"
            | "fill"
            | "zeros"
            | "ones"
            | "linspace"
            | "cat"
            | "integer"
            | "div"
            | "String"
            | "noEvent"
            | "smooth"
    ) || super::array_builtins::ARRAY_BUILTINS.contains(&name)
}

/// Argument `index` of a builtin taking `count` arguments whose value is that
/// argument's value.
fn eval_value_argument(
    args: &[Value],
    count: usize,
    index: usize,
    span: Span,
) -> Result<Value, EvalError> {
    check_arg_count(args, count, span)?;
    Ok(args[index].clone())
}

// Helper: single-argument math function
fn eval_math_1<F>(args: &[Value], f: F, span: Span) -> Result<Value, EvalError>
where
    F: Fn(f64) -> f64,
{
    check_arg_count(args, 1, span)?;
    let x = to_real(&args[0], span)?;
    Ok(Value::Real(f(x)))
}

// Helper: two-argument math function
fn eval_math_2<F>(args: &[Value], f: F, span: Span) -> Result<Value, EvalError>
where
    F: Fn(f64, f64) -> f64,
{
    check_arg_count(args, 2, span)?;
    let x = to_real(&args[0], span)?;
    let y = to_real(&args[1], span)?;
    Ok(Value::Real(f(x, y)))
}

// abs: works on both Real and Integer
fn eval_abs(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    match &args[0] {
        Value::Real(x) => Ok(Value::Real(x.abs())),
        Value::Integer(x) => x
            .checked_abs()
            .map(Value::Integer)
            .ok_or_else(|| integer_overflow_error("abs(...)", span)),
        other => Err(EvalError::type_mismatch(
            "Real or Integer",
            other.type_name(),
            span,
        )),
    }
}

// MLS §3.7.1: sign returns Integer -1, 0, or 1 for either numeric operand.
fn eval_sign(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    match &args[0] {
        Value::Real(x) => Ok(Value::Integer(rumoca_core::modelica_sign(*x) as i64)),
        Value::Integer(x) => {
            let s = if *x > 0 {
                1
            } else if *x < 0 {
                -1
            } else {
                0
            };
            Ok(Value::Integer(s))
        }
        other => Err(EvalError::type_mismatch(
            "Real or Integer",
            other.type_name(),
            span,
        )),
    }
}

// floor: returns Integer (MLS §3.7.2)
fn eval_floor(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    match &args[0] {
        Value::Real(x) => checked_real_to_i64(x.floor(), span, "floor(...)").map(Value::Integer),
        Value::Integer(x) => Ok(Value::Integer(*x)),
        other => Err(EvalError::type_mismatch(
            "Real or Integer",
            other.type_name(),
            span,
        )),
    }
}

// ceil: returns Integer (MLS §3.7.2)
fn eval_ceil(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    match &args[0] {
        Value::Real(x) => checked_real_to_i64(x.ceil(), span, "ceil(...)").map(Value::Integer),
        Value::Integer(x) => Ok(Value::Integer(*x)),
        other => Err(EvalError::type_mismatch(
            "Real or Integer",
            other.type_name(),
            span,
        )),
    }
}

/// Collect the scalar elements of an array of any rank in row-major order.
///
/// MLS §3.7.2.4 defines `min(A)`/`max(A)` over an array expression with any
/// number of dimensions, so a matrix such as `[a; b]` (a `Value::Array` of
/// row `Value::Array`s) must be reduced element-wise, not row-wise.
fn collect_array_scalars<'a>(value: &'a Value, out: &mut Vec<&'a Value>) {
    match value.as_array() {
        Some(elements) => {
            for element in elements {
                collect_array_scalars(element, out);
            }
        }
        None => out.push(value),
    }
}

/// Both forms have the same scalar ordering (MLS §10.3.4).
fn eval_min_max(args: &[Value], is_min: bool, span: Span) -> Result<Value, EvalError> {
    if let [array] = args {
        if array.as_array().is_none() {
            return Err(EvalError::type_mismatch("Array", array.type_name(), span));
        }
        let mut elements = Vec::new();
        collect_array_scalars(array, &mut elements);
        return reduce_extremum(elements.into_iter(), is_min, span);
    }
    check_arg_count(args, 2, span)?;
    reduce_extremum(args.iter(), is_min, span)
}

fn reduce_extremum<'a>(
    mut values: impl Iterator<Item = &'a Value> + Clone,
    is_min: bool,
    span: Span,
) -> Result<Value, EvalError> {
    let first = values
        .next()
        .ok_or_else(|| EvalError::function_error("min/max on empty array", span))?;
    if let Value::Bool(start) = first {
        let result = values.try_fold(*start, |acc, value| {
            let next = value
                .as_bool()
                .ok_or_else(|| EvalError::type_mismatch("Boolean", value.type_name(), span))?;
            Ok(ordered_extremum(acc, next, is_min))
        })?;
        return Ok(Value::Bool(result));
    }
    if let Value::Integer(start) = first
        && values
            .clone()
            .all(|value| matches!(value, Value::Integer(_)))
    {
        let result = values.try_fold(*start, |acc, value| {
            Ok(ordered_extremum(acc, integer_value(value, span)?, is_min))
        })?;
        return Ok(Value::Integer(result));
    }
    let function = if is_min {
        BuiltinFunction::Min
    } else {
        BuiltinFunction::Max
    };
    let result = values.try_fold(to_real(first, span)?, |acc, value| {
        apply_scalar_binary_math(function, acc, to_real(value, span)?)
            .ok_or_else(|| EvalError::function_error("min/max evaluation failed", span))
    })?;
    Ok(Value::Real(result))
}

fn ordered_extremum<T: Ord>(a: T, b: T, is_min: bool) -> T {
    if is_min { a.min(b) } else { a.max(b) }
}

// mod: x - floor(x/y) * y
fn eval_mod(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 2, span)?;
    if let (Value::Integer(x), Value::Integer(y)) = (&args[0], &args[1]) {
        if *y == 0 {
            return Err(EvalError::DivisionByZero { span });
        }
        return rumoca_core::eval_integer_mod_builtin(*x, *y)
            .map(Value::Integer)
            .ok_or_else(|| integer_overflow_error("mod(...)", span));
    }
    let x = to_real(&args[0], span)?;
    let y = to_real(&args[1], span)?;
    if y == 0.0 {
        return Err(EvalError::DivisionByZero { span });
    }
    apply_scalar_binary_math(BuiltinFunction::Mod, x, y)
        .map(Value::Real)
        .ok_or(EvalError::DivisionByZero { span })
}

// rem: x - div(x,y) * y (truncated division)
fn eval_rem(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 2, span)?;
    if let (Value::Integer(x), Value::Integer(y)) = (&args[0], &args[1]) {
        if *y == 0 {
            return Err(EvalError::DivisionByZero { span });
        }
        return rumoca_core::eval_integer_rem_builtin(*x, *y)
            .map(Value::Integer)
            .ok_or_else(|| integer_overflow_error("rem(...)", span));
    }
    let x = to_real(&args[0], span)?;
    let y = to_real(&args[1], span)?;
    if y == 0.0 {
        return Err(EvalError::DivisionByZero { span });
    }
    apply_scalar_binary_math(BuiltinFunction::Rem, x, y)
        .map(Value::Real)
        .ok_or(EvalError::DivisionByZero { span })
}

// div: integer division truncated toward zero
fn eval_div(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 2, span)?;
    match (&args[0], &args[1]) {
        (Value::Integer(x), Value::Integer(y)) => {
            if *y == 0 {
                return Err(EvalError::DivisionByZero { span });
            }
            rumoca_core::eval_integer_div_builtin(*x, *y)
                .map(Value::Integer)
                .ok_or_else(|| integer_overflow_error("div(...)", span))
        }
        (a, b) => {
            let x = to_real(a, span)?;
            let y = to_real(b, span)?;
            if y == 0.0 {
                return Err(EvalError::DivisionByZero { span });
            }
            let result = (x / y).trunc();
            if result.is_finite() {
                Ok(Value::Real(result))
            } else {
                Err(EvalError::function_error(
                    "div(...) produced a non-finite Real",
                    span,
                ))
            }
        }
    }
}

// integer: convert Real to Integer by floor (MLS §3.7.2)
fn eval_integer(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    match &args[0] {
        Value::Integer(x) => Ok(Value::Integer(*x)),
        Value::Real(x) => checked_real_to_i64(
            rumoca_core::modelica_integer_value(*x),
            span,
            "integer(...)",
        )
        .map(Value::Integer),
        other => Err(EvalError::type_mismatch(
            "Real or Integer",
            other.type_name(),
            span,
        )),
    }
}

// size: get array dimension
fn eval_size(args: &[Value], span: Span) -> Result<Value, EvalError> {
    if args.is_empty() || args.len() > 2 {
        return Err(EvalError::WrongArgCount {
            expected: 1,
            actual: args.len(),
            span,
        });
    }

    let arr = args[0]
        .as_array()
        .ok_or_else(|| EvalError::type_mismatch("Array", args[0].type_name(), span))?;

    if args.len() == 1 {
        // MLS §10.3.1 gives one Integer per dimension, including a vector's
        // single dimension. Validate the whole value before reducing its shape.
        let dimensions = super::array_construction::dimensions(&args[0], span)?;
        Ok(Value::Array(
            dimensions
                .into_iter()
                .map(|extent| Value::Integer(extent as i64))
                .collect(),
        ))
    } else {
        let dim = args[1]
            .as_integer()
            .ok_or_else(|| EvalError::type_mismatch("Integer", args[1].type_name(), span))?;
        if dim == 1 {
            Ok(Value::Integer(arr.len() as i64))
        } else if dim > 1 {
            // For nested arrays, get the size of the nested dimension
            get_nested_dim_size(arr, dim, span)
        } else {
            Err(EvalError::function_error("dimension must be >= 1", span))
        }
    }
}

// ndims: number of dimensions
fn eval_ndims(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    fn count_dims(v: &Value) -> i64 {
        match v {
            Value::Array(arr) => {
                if let Some(first) = arr.first() {
                    1 + count_dims(first)
                } else {
                    1
                }
            }
            _ => 0,
        }
    }
    Ok(Value::Integer(count_dims(&args[0])))
}

// sum: sum of array elements
fn eval_sum(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    let arr = args[0]
        .as_array()
        .ok_or_else(|| EvalError::type_mismatch("Array", args[0].type_name(), span))?;

    // Check if all Integer
    let all_int = arr.iter().all(|v| matches!(v, Value::Integer(_)));
    if all_int {
        let sum = arr.iter().try_fold(0_i64, |acc, value| {
            let value = integer_value(value, span)?;
            acc.checked_add(value)
                .ok_or_else(|| integer_overflow_error("sum(...)", span))
        })?;
        return Ok(Value::Integer(sum));
    }

    let mut sum = 0.0;
    for v in arr {
        sum += to_real(v, span)?;
    }
    Ok(Value::Real(sum))
}

// product: product of array elements
fn eval_product(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    let arr = args[0]
        .as_array()
        .ok_or_else(|| EvalError::type_mismatch("Array", args[0].type_name(), span))?;

    // Check if all Integer
    let all_int = arr.iter().all(|v| matches!(v, Value::Integer(_)));
    if all_int {
        let prod = arr.iter().try_fold(1_i64, |acc, value| {
            let value = integer_value(value, span)?;
            acc.checked_mul(value)
                .ok_or_else(|| integer_overflow_error("product(...)", span))
        })?;
        return Ok(Value::Integer(prod));
    }

    let mut prod = 1.0;
    for v in arr {
        prod *= to_real(v, span)?;
    }
    Ok(Value::Real(prod))
}

// fill: create array filled with value
fn eval_fill(args: &[Value], span: Span) -> Result<Value, EvalError> {
    if args.len() < 2 {
        return Err(EvalError::WrongArgCount {
            expected: 2,
            actual: args.len(),
            span,
        });
    }

    let value = args[0].clone();

    // Handle multi-dimensional fill: fill(v, n1, n2, ...)
    let dims: Vec<usize> = args[1..]
        .iter()
        .map(|a| {
            a.as_integer()
                .ok_or_else(|| EvalError::type_mismatch("Integer", a.type_name(), span))
                .map(|v| v as usize)
        })
        .collect::<Result<_, _>>()?;

    fn fill_recursive(value: &Value, dims: &[usize]) -> Value {
        if dims.is_empty() {
            value.clone()
        } else {
            let size = dims[0];
            let rest = &dims[1..];
            Value::Array((0..size).map(|_| fill_recursive(value, rest)).collect())
        }
    }

    Ok(fill_recursive(&value, &dims))
}

// zeros: create array of Integer zeros
fn eval_zeros(args: &[Value], span: Span) -> Result<Value, EvalError> {
    if args.is_empty() {
        return Err(EvalError::WrongArgCount {
            expected: 1,
            actual: 0,
            span,
        });
    }

    let dims: Vec<usize> = args
        .iter()
        .map(|a| {
            a.as_integer()
                .ok_or_else(|| EvalError::type_mismatch("Integer", a.type_name(), span))
                .map(|v| v as usize)
        })
        .collect::<Result<_, _>>()?;

    fn zeros_recursive(dims: &[usize]) -> Value {
        if dims.is_empty() {
            Value::Integer(0)
        } else {
            let size = dims[0];
            let rest = &dims[1..];
            Value::Array((0..size).map(|_| zeros_recursive(rest)).collect())
        }
    }

    Ok(zeros_recursive(&dims))
}

// ones: create array of Integer ones
fn eval_ones(args: &[Value], span: Span) -> Result<Value, EvalError> {
    if args.is_empty() {
        return Err(EvalError::WrongArgCount {
            expected: 1,
            actual: 0,
            span,
        });
    }

    let dims: Vec<usize> = args
        .iter()
        .map(|a| {
            a.as_integer()
                .ok_or_else(|| EvalError::type_mismatch("Integer", a.type_name(), span))
                .map(|v| v as usize)
        })
        .collect::<Result<_, _>>()?;

    fn ones_recursive(dims: &[usize]) -> Value {
        if dims.is_empty() {
            Value::Integer(1)
        } else {
            let size = dims[0];
            let rest = &dims[1..];
            Value::Array((0..size).map(|_| ones_recursive(rest)).collect())
        }
    }

    Ok(ones_recursive(&dims))
}

// linspace: linearly spaced vector from x1 to x2 with n points
fn eval_linspace(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 3, span)?;
    let x1 = to_real(&args[0], span)?;
    let x2 = to_real(&args[1], span)?;
    let n = args[2]
        .as_integer()
        .ok_or_else(|| EvalError::type_mismatch("Integer", args[2].type_name(), span))?;

    if n < 2 {
        return Err(EvalError::function_error("linspace requires n >= 2", span));
    }

    let n_usize = n as usize;
    let step = (x2 - x1) / ((n_usize - 1) as f64);
    let mut out = Vec::with_capacity(n_usize);
    for i in 0..n_usize {
        out.push(Value::Real(x1 + step * (i as f64)));
    }
    if let Some(last) = out.last_mut() {
        *last = Value::Real(x2);
    }
    Ok(Value::Array(out))
}

// cat: concatenate arrays along a dimension
fn eval_cat(args: &[Value], span: Span) -> Result<Value, EvalError> {
    if args.len() < 2 {
        return Err(EvalError::WrongArgCount {
            expected: 2,
            actual: args.len(),
            span,
        });
    }

    let dim = args[0]
        .as_integer()
        .ok_or_else(|| EvalError::type_mismatch("Integer", args[0].type_name(), span))?
        as usize;

    if dim != 1 {
        return Err(EvalError::function_error(
            "only cat with dimension 1 is currently supported",
            span,
        ));
    }

    // Concatenate all arrays
    let mut result = Vec::new();
    for arg in &args[1..] {
        let arr = arg
            .as_array()
            .ok_or_else(|| EvalError::type_mismatch("Array", arg.type_name(), span))?;
        result.extend(arr.iter().cloned());
    }

    Ok(Value::Array(result))
}

/// MLS §3.7.1. The first argument retains its own scalar type. Explicit
/// formats and Real precision require a formatter, so leave them to their owner.
pub(super) fn predefined_string(
    declaration: rumoca_core::DefId,
    format: &rumoca_core::StringConversionFormat,
    ctx: &dyn super::EvalEnvironment,
    span: Span,
    operand: impl FnOnce() -> Result<Value, EvalError>,
) -> Result<Value, EvalError> {
    let unsupported = || EvalError::UnsupportedExpression {
        kind: "predefined String conversion".into(),
        span,
    };
    if ctx.translation().and_then(|t| t.predefined_string) != Some(declaration)
        || format.operands().next().is_some()
    {
        return Err(unsupported());
    }
    let value = operand()?;
    if matches!(value, Value::Real(_)) {
        return Err(unsupported());
    }
    eval_string_convert(&[value], span)
}

// String: convert a scalar non-String value to String (MLS §3.7.1).
fn eval_string_convert(args: &[Value], span: Span) -> Result<Value, EvalError> {
    check_arg_count(args, 1, span)?;
    let value = match &args[0] {
        Value::Real(value) => value.to_string(),
        Value::Integer(value) => value.to_string(),
        Value::Bool(value) => value.to_string(),
        Value::Enum(_, literal) => literal.clone(),
        Value::String(_) => return Err(EvalError::type_mismatch("non-String", "String", span)),
        Value::Array(_) | Value::Record(_) => {
            return Err(EvalError::type_mismatch(
                "scalar non-String",
                args[0].type_name(),
                span,
            ));
        }
    };
    Ok(Value::String(value))
}
// Helper: check argument count
fn check_arg_count(args: &[Value], expected: usize, span: Span) -> Result<(), EvalError> {
    if args.len() != expected {
        Err(EvalError::WrongArgCount {
            expected,
            actual: args.len(),
            span,
        })
    } else {
        Ok(())
    }
}

// Helper: convert value to f64
fn to_real(v: &Value, span: Span) -> Result<f64, EvalError> {
    v.to_real()
        .ok_or_else(|| EvalError::type_mismatch("Real or Integer", v.type_name(), span))
}

fn integer_value(v: &Value, span: Span) -> Result<i64, EvalError> {
    v.as_integer()
        .ok_or_else(|| EvalError::type_mismatch("Integer", v.type_name(), span))
}

fn checked_real_to_i64(value: f64, span: Span, context: &str) -> Result<i64, EvalError> {
    if !value.is_finite() || value < i64::MIN as f64 || value > i64::MAX as f64 {
        return Err(EvalError::function_error(
            format!("real value {value} is outside i64 range while evaluating {context}"),
            span,
        ));
    }
    Ok(value as i64)
}

fn integer_overflow_error(context: &str, span: Span) -> EvalError {
    EvalError::function_error(
        format!("compile-time integer overflow while evaluating {context}"),
        span,
    )
}

// Helper: get nested array dimension size (reduces nesting in eval_size)
fn get_nested_dim_size(arr: &[Value], dim: i64, span: Span) -> Result<Value, EvalError> {
    let Some(first) = arr.first() else {
        return Err(EvalError::function_error(
            format!("dimension {} not available", dim),
            span,
        ));
    };
    let Some(inner) = first.as_array() else {
        return Err(EvalError::function_error(
            format!("dimension {} not available", dim),
            span,
        ));
    };
    if dim == 2 {
        return Ok(Value::Integer(inner.len() as i64));
    }
    Err(EvalError::function_error(
        format!("dimension {} not available", dim),
        span,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// MLS §3.7.1 / EXPR-019: sign expands to Integer literals even
    /// when its operand is Real; both signed zeros select the zero branch.
    #[test]
    fn sign_returns_integer_for_real_and_integer_operands() {
        let span = Span::from_offsets(rumoca_core::SourceId::from_source_name("sign.mo"), 0, 4);
        for (operand, expected) in [
            (Value::Real(-2.5), -1),
            (Value::Real(-0.0), 0),
            (Value::Real(0.0), 0),
            (Value::Real(2.5), 1),
            (Value::Integer(i64::MIN), -1),
            (Value::Integer(0), 0),
            (Value::Integer(i64::MAX), 1),
        ] {
            assert_eq!(
                eval_builtin("sign", &[operand], span).unwrap(),
                Value::Integer(expected)
            );
        }
    }

    #[test]
    fn test_sin() {
        let result = eval_builtin("sin", &[Value::Real(0.0)], Span::DUMMY).unwrap();
        assert_eq!(result.as_real().unwrap(), 0.0);
    }

    #[test]
    fn test_sqrt() {
        let result = eval_builtin("sqrt", &[Value::Real(4.0)], Span::DUMMY).unwrap();
        assert!((result.as_real().unwrap() - 2.0).abs() < 1e-10);
    }

    #[test]
    fn test_abs() {
        let result = eval_builtin("abs", &[Value::Integer(-5)], Span::DUMMY).unwrap();
        assert_eq!(result.as_integer().unwrap(), 5);

        let result = eval_builtin("abs", &[Value::Real(-2.5)], Span::DUMMY).unwrap();
        assert!((result.as_real().unwrap() - 2.5).abs() < 1e-10);
    }

    #[test]
    fn boolean_extrema_keep_their_type_in_both_forms() {
        let values = [Value::Bool(false), Value::Bool(true)];
        let matrix = Value::Array(vec![
            Value::Array(vec![Value::Bool(true); 2]),
            Value::Array(values.to_vec()),
        ]);
        for (name, expected) in [("min", false), ("max", true)] {
            for args in [&values[..], std::slice::from_ref(&matrix)] {
                let result = eval_builtin(name, args, Span::DUMMY).unwrap();
                assert_eq!(result, Value::Bool(expected));
            }
            let uniform = Value::Array(vec![Value::Bool(!expected); 2]);
            let result = eval_builtin(name, &[uniform], Span::DUMMY).unwrap();
            assert_eq!(result, Value::Bool(!expected));
            for mixed in [
                [Value::Bool(expected), Value::Integer(1)],
                [Value::Integer(0), Value::Bool(expected)],
            ] {
                assert!(eval_builtin(name, &mixed, Span::DUMMY).is_err());
            }
        }
    }

    #[test]
    fn test_min_max() {
        let result =
            eval_builtin("min", &[Value::Real(3.0), Value::Real(5.0)], Span::DUMMY).unwrap();
        assert_eq!(result.as_real().unwrap(), 3.0);

        let result =
            eval_builtin("max", &[Value::Real(3.0), Value::Real(5.0)], Span::DUMMY).unwrap();
        assert_eq!(result.as_real().unwrap(), 5.0);

        // Integer version
        let result =
            eval_builtin("min", &[Value::Integer(3), Value::Integer(5)], Span::DUMMY).unwrap();
        assert_eq!(result.as_integer().unwrap(), 3);
    }

    #[test]
    fn test_sum() {
        let arr = Value::Array(vec![Value::Real(1.0), Value::Real(2.0), Value::Real(3.0)]);
        let result = eval_builtin("sum", &[arr], Span::DUMMY).unwrap();
        assert_eq!(result.as_real().unwrap(), 6.0);

        // Integer sum
        let arr = Value::Array(vec![
            Value::Integer(1),
            Value::Integer(2),
            Value::Integer(3),
        ]);
        let result = eval_builtin("sum", &[arr], Span::DUMMY).unwrap();
        assert_eq!(result.as_integer().unwrap(), 6);
    }

    #[test]
    fn test_zeros() {
        let result = eval_builtin("zeros", &[Value::Integer(3)], Span::DUMMY).unwrap();
        let arr = result.as_array().unwrap();
        assert_eq!(arr.len(), 3);
        assert!(arr.iter().all(|v| v.as_integer() == Some(0)));
    }

    #[test]
    fn test_zeros_2d() {
        let result = eval_builtin(
            "zeros",
            &[Value::Integer(2), Value::Integer(3)],
            Span::DUMMY,
        )
        .unwrap();
        let arr = result.as_array().unwrap();
        assert_eq!(arr.len(), 2);
        for row in arr {
            let row_arr = row.as_array().unwrap();
            assert_eq!(row_arr.len(), 3);
        }
    }

    #[test]
    fn test_fill() {
        let result = eval_builtin(
            "fill",
            &[Value::Integer(42), Value::Integer(3)],
            Span::DUMMY,
        )
        .unwrap();
        let arr = result.as_array().unwrap();
        assert_eq!(arr.len(), 3);
        assert!(arr.iter().all(|v| v.as_integer() == Some(42)));
    }

    #[test]
    fn test_cat() {
        let arr1 = Value::Array(vec![Value::Integer(1), Value::Integer(2)]);
        let arr2 = Value::Array(vec![Value::Integer(3), Value::Integer(4)]);
        let result = eval_builtin("cat", &[Value::Integer(1), arr1, arr2], Span::DUMMY).unwrap();
        let arr = result.as_array().unwrap();
        assert_eq!(arr.len(), 4);
        assert_eq!(arr[0].as_integer(), Some(1));
        assert_eq!(arr[3].as_integer(), Some(4));
    }

    #[test]
    fn test_size() {
        let arr = Value::Array(vec![
            Value::Integer(1),
            Value::Integer(2),
            Value::Integer(3),
        ]);
        let result = eval_builtin("size", std::slice::from_ref(&arr), Span::DUMMY).unwrap();
        assert_eq!(result, Value::Array(vec![Value::Integer(3)]));

        let result = eval_builtin("size", &[arr, Value::Integer(1)], Span::DUMMY).unwrap();
        assert_eq!(result.as_integer().unwrap(), 3);
    }

    #[test]
    fn test_integer() {
        let result = eval_builtin("integer", &[Value::Real(3.7)], Span::DUMMY).unwrap();
        assert_eq!(result.as_integer().unwrap(), 3);

        let result = eval_builtin("integer", &[Value::Real(-2.3)], Span::DUMMY).unwrap();
        assert_eq!(result.as_integer().unwrap(), -3);
    }

    #[test]
    fn test_floor_and_ceil_return_integer() {
        let floor_result = eval_builtin("floor", &[Value::Real(3.7)], Span::DUMMY).unwrap();
        assert_eq!(floor_result.as_integer(), Some(3));

        let ceil_result = eval_builtin("ceil", &[Value::Real(3.2)], Span::DUMMY).unwrap();
        assert_eq!(ceil_result.as_integer(), Some(4));
    }

    #[test]
    fn test_integer_out_of_range_real_returns_error() {
        let err = eval_builtin("integer", &[Value::Real(-1e40)], Span::DUMMY).unwrap_err();
        assert!(
            err.to_string()
                .contains("outside i64 range while evaluating integer(...)")
        );
    }

    #[test]
    fn test_sum_integer_overflow_returns_error() {
        let arr = Value::Array(vec![Value::Integer(i64::MAX), Value::Integer(1)]);
        let err = eval_builtin("sum", &[arr], Span::DUMMY).unwrap_err();
        assert!(
            err.to_string()
                .contains("compile-time integer overflow while evaluating sum(...)")
        );
    }

    #[test]
    fn test_abs_integer_overflow_returns_error() {
        let err = eval_builtin("abs", &[Value::Integer(i64::MIN)], Span::DUMMY).unwrap_err();
        assert!(
            err.to_string()
                .contains("compile-time integer overflow while evaluating abs(...)")
        );
    }

    #[test]
    fn test_ones() {
        let result = eval_builtin("ones", &[Value::Integer(3)], Span::DUMMY).unwrap();
        let arr = result.as_array().unwrap();
        assert_eq!(arr.len(), 3);
        assert!(arr.iter().all(|v| v.as_integer() == Some(1)));
    }

    #[test]
    fn test_linspace() {
        let result = eval_builtin(
            "linspace",
            &[Value::Real(0.0), Value::Real(1.0), Value::Integer(5)],
            Span::DUMMY,
        )
        .unwrap();
        let arr = result.as_array().unwrap();
        assert_eq!(arr.len(), 5);
        assert_eq!(arr[0].as_real(), Some(0.0));
        assert_eq!(arr[4].as_real(), Some(1.0));
        assert_eq!(arr[2].as_real(), Some(0.5));
    }

    #[test]
    fn test_div() {
        let result =
            eval_builtin("div", &[Value::Integer(7), Value::Integer(3)], Span::DUMMY).unwrap();
        assert_eq!(result.as_integer().unwrap(), 2);

        let result =
            eval_builtin("div", &[Value::Integer(-7), Value::Integer(3)], Span::DUMMY).unwrap();
        assert_eq!(result.as_integer().unwrap(), -2);

        let result =
            eval_builtin("div", &[Value::Real(-7.0), Value::Integer(3)], Span::DUMMY).unwrap();
        assert_eq!(result.as_real(), Some(-2.0));
    }

    #[test]
    fn quotient_builtins_preserve_integer_result_types_and_sign_rules() {
        let modulo =
            eval_builtin("mod", &[Value::Integer(-7), Value::Integer(3)], Span::DUMMY).unwrap();
        assert_eq!(modulo.as_integer(), Some(2));
        let remainder =
            eval_builtin("rem", &[Value::Integer(-7), Value::Integer(3)], Span::DUMMY).unwrap();
        assert_eq!(remainder.as_integer(), Some(-1));

        let real_modulo =
            eval_builtin("mod", &[Value::Real(-7.0), Value::Integer(3)], Span::DUMMY).unwrap();
        assert_eq!(real_modulo.as_real(), Some(2.0));
    }

    #[test]
    fn is_equal_spellings_are_not_builtins() {
        // isEqual is an MSL library function, not an MLS predefined builtin
        // (§3.7). Dispatch must reach it only through a registered function
        // body; an unregistered call is an unknown function, never an
        // emulation keyed on the name's shape.
        for spelling in [
            "isEqual",
            "Modelica.Math.Vectors.isEqual",
            "Modelica.Math.Matrices.isEqual",
        ] {
            assert!(!is_builtin(spelling));
            let v = Value::Array(vec![Value::Real(1.0)]);
            assert!(eval_builtin(spelling, &[v.clone(), v], Span::DUMMY).is_err());
        }
    }
}
