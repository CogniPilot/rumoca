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
        // The initial cell and every subsequent store use one type identity.
        // An alias or a synthesized output need not spell the predefined name.
        let declared = match self.declared.get(&param.name) {
            Some(&declared) => declared,
            // Standalone evaluation may have no predefined type inventory.
            None if eval.ctx.predefined_types().is_none() => match param.type_name.as_str() {
                "Integer" => DeclaredScalar::Integer,
                "Boolean" => DeclaredScalar::Boolean,
                "String" => DeclaredScalar::String,
                _ => DeclaredScalar::Real,
            },
            None => DeclaredScalar::Real,
        };
        Ok(type_default_value(declared, &dimensions))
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
    pub(super) fn declared_dimensions(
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
fn type_default_value(declared: DeclaredScalar, dims: &[i64]) -> Value {
    let scalar = match declared {
        DeclaredScalar::Real => Value::Real(0.0),
        DeclaredScalar::Integer => Value::Integer(0),
        DeclaredScalar::Boolean => Value::Bool(false),
        DeclaredScalar::String => Value::String(String::new()),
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

/// Which declaration list [`FunctionEnv::declare_all`] is binding.
#[derive(Clone, Copy)]
enum DeclaredKind {
    Output,
    Local,
}

/// The order a function's outputs and locals may be bound in on entry.
///
/// MLS 3.6 §12.4.4: the declaration bindings "are executed in an order where a
/// variable is not used before its binding"; the *only* error the rule names is
/// that no such order exists. So this is a topological sort over "declaration
/// `d` reads declaration `e`", seeded in written order so an independent set
/// keeps its declaration order, with a cycle reported by name.
///
/// A declaration's reads include the names its written extent mentions
/// (MLS §12.2), because the shaped default cannot be built before them either.
fn binding_order(
    func: &Function,
    span: Span,
) -> Result<Vec<(DeclaredKind, &rumoca_core::FunctionParam)>, EvalError> {
    let declarations: Vec<(DeclaredKind, &rumoca_core::FunctionParam)> = func
        .outputs
        .iter()
        .map(|output| (DeclaredKind::Output, output))
        .chain(func.locals.iter().map(|local| (DeclaredKind::Local, local)))
        .collect();
    if declarations.len() < 2 {
        return Ok(declarations);
    }
    let position: EvalIndexMap<usize> = declarations
        .iter()
        .enumerate()
        .map(|(index, (_, param))| (param.name.clone(), index))
        .collect();

    let mut ordered = Vec::with_capacity(declarations.len());
    let mut state = vec![VisitState::Unvisited; declarations.len()];
    for index in 0..declarations.len() {
        visit_declaration(
            index,
            &declarations,
            &position,
            &mut state,
            &mut ordered,
            span,
        )?;
    }
    Ok(ordered
        .into_iter()
        .map(|index| declarations[index])
        .collect())
}

#[derive(Clone, Copy, PartialEq)]
enum VisitState {
    Unvisited,
    InProgress,
    Placed,
}

fn visit_declaration(
    index: usize,
    declarations: &[(DeclaredKind, &rumoca_core::FunctionParam)],
    position: &EvalIndexMap<usize>,
    state: &mut [VisitState],
    ordered: &mut Vec<usize>,
    span: Span,
) -> Result<(), EvalError> {
    match state[index] {
        VisitState::Placed => return Ok(()),
        VisitState::InProgress => {
            return Err(EvalError::CircularDependency {
                path: declarations[index].1.name.clone(),
                span,
            });
        }
        VisitState::Unvisited => {}
    }
    state[index] = VisitState::InProgress;
    for read in declaration_reads(declarations[index].1) {
        let Some(dependency) = position.get(&read).copied() else {
            continue;
        };
        if dependency != index {
            visit_declaration(dependency, declarations, position, state, ordered, span)?;
        }
    }
    state[index] = VisitState::Placed;
    ordered.push(index);
    Ok(())
}

/// Every name the declaration of `param` reads: its binding and its extents.
fn declaration_reads(param: &rumoca_core::FunctionParam) -> Vec<String> {
    let mut reads = ReferenceCollector::default();
    if let Some(default) = &param.default {
        reads.visit_expression(default);
    }
    for subscript in &param.shape_expr {
        reads.visit_subscript(subscript);
    }
    reads.names
}

#[derive(Default)]
struct ReferenceCollector {
    names: Vec<String>,
}

impl rumoca_core::ExpressionVisitor for ReferenceCollector {
    fn visit_var_ref(&mut self, name: &rumoca_core::Reference, subscripts: &[Subscript]) {
        self.names.push(name.as_str().to_string());
        self.walk_var_ref(name, subscripts);
    }

    /// Walks function parameters and bodies, which never hold a model's
    /// shared call result.
    fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {}
}
