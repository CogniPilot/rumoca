//! The values a function's outputs and locals hold on entry (MLS 3.7
//! §12.4.4), and which of them have none until something assigns them.

use super::*;

impl FunctionEnv {
    /// Bind a function's declared outputs and locals on entry.
    ///
    /// MLS 3.6 §12.4.4 makes a declaration equation inside a function the value
    /// the component holds on entry, and fixes the order they run in: the
    /// bindings "are executed in an order where a variable is not used before
    /// its binding", an error being reported only when no such order exists.
    /// That is a topological order over the declarations, not the written one —
    /// `Integer a = b + 1; Integer b = 2;` is a legal acyclic program OMC folds
    /// to `3`, so evaluating in declaration order would refuse it. A cycle is
    /// the one case §12.4.4 calls an error, and it is reported by name.
    ///
    /// Substituting a type default for a declaration that *has* a binding is
    /// what silently folded `Integer mBasic = integer(m/n)` to `0`, so a
    /// binding that cannot be evaluated propagates its error and the whole call
    /// refuses to fold: there is no second value the entry state could take.
    ///
    /// A declaration without a binding gets the zero of its declared shape,
    /// the container a later `y[i] := …` writes into. A scalar one holds no
    /// value instead: until something assigns it, a copy hands that on and a
    /// use of it is refused by name (MLS 3.7 §12.4.4), never read as zero.
    /// A declaration equation that is exactly a copy hands it on the same way.
    pub(super) fn declare_all(
        &mut self,
        func: &Function,
        eval: &EvalState<'_>,
    ) -> Result<(), EvalError> {
        for (kind, param) in binding_order(func, eval.span)? {
            let value = match &param.default {
                Some(default) => {
                    let value = eval_held(default, self, eval)?;
                    Slot::from(self.declared_value(&param.name, value, eval.span)?)
                }
                None if starts_unassigned(param) => Slot::Unset,
                None => {
                    let value = Held::Value(self.shaped_default(param, eval)?);
                    Slot::from(self.declared_value(&param.name, value, eval.span)?)
                }
            };
            // A scalar record keeps its declared field layout whether it is
            // declared with a binding or not (MLS 3.6 §11.2.1).
            if param.type_class == Some(rumoca_core::ClassType::Record)
                && param.dimensions().is_empty()
            {
                self.record_layouts
                    .insert(param.name.clone(), record_layout(param, eval));
            }
            match kind {
                DeclaredKind::Output => self.outputs.insert(param.name.clone(), value),
                DeclaredKind::Local => self.locals.insert(param.name.clone(), value),
            };
        }
        Ok(())
    }

    /// The zero of `param`'s declared shape, for a declaration with no binding.
    ///
    /// A declared extent is now read from the call's own bound inputs
    /// (MLS §12.2), so the size of the container about to be allocated is
    /// decided by model values. The evaluator's element budget bounds that
    /// decision and reports a form it will not fold rather than materializing
    /// whatever the model asked for.
    fn shaped_default(
        &self,
        param: &rumoca_core::FunctionParam,
        eval: &EvalState<'_>,
    ) -> Result<Value, EvalError> {
        let dimensions = self.declared_dimensions(param, eval)?;
        // A scalar record component starts with no field values; its fields
        // are assigned one by one (MLS 3.6 §11.2.1).
        if dimensions.is_empty() && param.type_class == Some(rumoca_core::ClassType::Record) {
            return Ok(Value::Record(IndexMap::new()));
        }
        let budget = i64::try_from(eval.limits.max_iterations).unwrap_or(i64::MAX);
        let elements = dimensions
            .iter()
            .try_fold(1_i64, |total, extent| total.checked_mul(*extent));
        if elements.is_none_or(|elements| elements > budget) {
            return Err(EvalError::UnsupportedExpression {
                kind: format!(
                    "declared extent {dimensions:?} of `{}` is beyond the \
                     constant-evaluation element budget",
                    param.name
                ),
                span: eval.span,
            });
        }
        Ok(type_default_value(&param.type_name, &dimensions))
    }

    /// The declared extent of `param` in the environment bound so far.
    ///
    /// MLS 3.6 §12.2 admits a function component's array dimension "given by
    /// the input formal parameters", so `output Real orientation[m]` only has
    /// an extent once `m` is bound. `effective_type` can only carry the extent
    /// of a declaration whose dimensions are literal, and reports `0` for the
    /// rest; the written `shape_expr` is what actually names `m`.
    ///
    /// An extent this environment cannot settle refuses the call, exactly as an
    /// unsettleable binding does. Falling back to the declared `0` built an
    /// *empty* container that `size()` and a later loop then read as the
    /// component's real extent — a wrong value, not a missing one.
    fn declared_dimensions(
        &self,
        param: &rumoca_core::FunctionParam,
        eval: &EvalState<'_>,
    ) -> Result<Vec<i64>, EvalError> {
        let declared = param.dimensions();
        if param.shape_expr.len() != declared.len() {
            return Ok(declared.to_vec());
        }
        param
            .shape_expr
            .iter()
            .zip(declared)
            .map(|(subscript, fallback)| self.declared_extent(param, subscript, *fallback, eval))
            .collect()
    }

    /// One declared dimension of `param`.
    fn declared_extent(
        &self,
        param: &rumoca_core::FunctionParam,
        subscript: &Subscript,
        fallback: i64,
        eval: &EvalState<'_>,
    ) -> Result<i64, EvalError> {
        let extent = match subscript {
            Subscript::Index { value, .. } => *value,
            // A written dimension that is a plain `:` carries no extent at all,
            // so there is nothing for this environment to settle.
            Subscript::Colon { .. } => fallback,
            Subscript::Expr { expr, .. } => {
                let value = eval_expr_in_function(expr, self, eval)?;
                value.as_integer().ok_or_else(|| {
                    EvalError::type_mismatch("Integer", value.type_name(), eval.span)
                })?
            }
        };
        if extent < 0 {
            return Err(EvalError::function_error(
                format!(
                    "declared dimension of `{}` evaluates to the negative extent {extent}",
                    param.name
                ),
                eval.span,
            ));
        }
        Ok(extent)
    }
}

/// Create a default value for a given type.
fn type_default_value(type_name: &str, dims: &[i64]) -> Value {
    let scalar = match type_name {
        "Real" => Value::Real(0.0),
        "Integer" => Value::Integer(0),
        "Boolean" => Value::Bool(false),
        "String" => Value::String(String::new()),
        _ => Value::Real(0.0), // Default to Real for unknown types
    };

    if dims.is_empty() {
        scalar
    } else {
        create_array_value(&scalar, dims)
    }
}

/// Create a multi-dimensional array filled with a default value.
fn create_array_value(default: &Value, dims: &[i64]) -> Value {
    if dims.is_empty() {
        default.clone()
    } else {
        let size = dims[0] as usize;
        let inner = create_array_value(default, &dims[1..]);
        Value::Array(vec![inner; size])
    }
}

/// Whether `param` has no value on entry: a scalar, non-record declaration
/// without a binding (MLS 3.7 §12.4.4).
fn starts_unassigned(param: &rumoca_core::FunctionParam) -> bool {
    param.default.is_none()
        && param.shape_expr.is_empty()
        && param.dimensions().is_empty()
        && param.type_class != Some(rumoca_core::ClassType::Record)
}
