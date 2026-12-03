//! Integer, boolean, and real parameter evaluation passes plus the scalar
//! lookups they feed (MLS §4.5, §8.6).

use super::param_binding::ParamBinding;
use super::*;
use rumoca_eval_flat::constant::DeclaredScalar;

impl Context {
    /// Record one extracted constant under its declaration identity and under
    /// the package scope that exposes it (SPEC_0040 FLAT-C02).
    pub(crate) fn record_constant_value(
        &mut self,
        qualified_name: &str,
        def_id: rumoca_core::DefId,
        value: rumoca_core::Expression,
    ) {
        if let Some(scope) = crate::path_utils::enclosing_scope(qualified_name) {
            let scopes = self.constant_exposing_scopes.entry(def_id).or_default();
            if !scopes.iter().any(|known| known == scope) {
                scopes.push(scope.to_string());
            }
            self.constant_values_by_scope
                .insert((scope.to_string(), def_id), value.clone());
        }
        self.constant_values_by_declaration
            .entry(def_id)
            .and_modify(|agreed| {
                if agreed
                    .as_ref()
                    .is_some_and(|agreed| !agreed.semantically_eq_ignoring_spans(&value))
                {
                    *agreed = None;
                }
            })
            .or_insert_with(|| Some(value.clone()));
        self.constant_values_by_def_id.insert(def_id, value);
    }

    /// Record each record class's constructor inputs (MLS 3.7 §12.6), for
    /// binding positional constructor arguments.
    pub(crate) fn seed_record_constructor_inputs(
        &mut self,
        class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    ) {
        for def_id in class_index.def_ids() {
            let Some(record) = class_index
                .get(def_id)
                .filter(|class| class.class_type == rumoca_core::ClassType::Record)
            else {
                continue;
            };
            if rumoca_ir_ast::declared_record_constructors(record, |id| class_index.get(id))
                .is_some()
            {
                self.declared_constructor_records.insert(def_id);
                continue;
            }
            let scope = class_index
                .qualified_name(def_id)
                .unwrap_or_default()
                .to_string();
            let final_modified = final_modified_fields(class_index, record);
            let inputs = crate::functions::record_constructor_input_components(class_index, record)
                .into_iter()
                .map(
                    |(name, component)| crate::pipeline::RecordConstructorInput {
                        name: name.to_string(),
                        final_: component.is_final
                            || final_modified.iter().any(|known| known == name),
                        fixed: component.is_final
                            || matches!(
                                component.variability,
                                rumoca_core::Variability::Constant(_)
                            ),
                        default: component.binding.as_ref().and_then(|binding| {
                            crate::pipeline::try_eval_const_flat_expr_with_scope(
                                binding, self, &scope,
                            )
                        }),
                    },
                )
                .collect();
            self.record_constructor_inputs.insert(def_id, inputs);
        }
    }

    /// Keep the first refused extends modification of a record field (EF038).
    pub(crate) fn refuse_record_modification(&mut self, refusal: crate::FlattenError) {
        self.record_modification_refusal.get_or_insert(refusal);
    }

    /// Raise the refused extends modification of a record field, if any: a
    /// field read and a whole read of the record would disagree (MLS 3.7 §7.2).
    pub(crate) fn raise_record_modification_refusal(&mut self) -> Result<(), crate::FlattenError> {
        self.record_modification_refusal.take().map_or(Ok(()), Err)
    }

    /// Try to evaluate integer parameters in one pass.
    ///
    /// Uses full context including enums to handle conditional bindings like:
    /// `parameter Integer nr = if filterType == LowPass then order else 0`
    ///
    /// Also passes variable context for modification binding resolution (MLS §7.2):
    /// When a binding like `G1(n=n)` has unqualified refs, they're resolved
    /// relative to the parent scope.
    #[cfg(test)]
    pub(crate) fn eval_integer_params(&mut self, params: &[(String, Expression)]) -> bool {
        let params = params
            .iter()
            .map(|(name, binding)| ParamBinding {
                name: name.as_str(),
                binding,
                may_be_record_alias: false,
                binding_from_modification: false,
                aggregate: false,
                enumeration: false,
                declared: super::param_binding::DeclaredType::Scalar(DeclaredScalar::Integer),
            })
            .collect::<Vec<_>>();
        self.eval_integer_param_bindings(&params)
    }

    #[cfg(test)]
    pub(crate) fn eval_modified_integer_params(&mut self, params: &[(String, Expression)]) -> bool {
        let params = params
            .iter()
            .map(|(name, binding)| ParamBinding {
                name: name.as_str(),
                binding,
                may_be_record_alias: false,
                binding_from_modification: true,
                aggregate: false,
                enumeration: false,
                declared: super::param_binding::DeclaredType::Scalar(DeclaredScalar::Integer),
            })
            .collect::<Vec<_>>();
        self.eval_integer_param_bindings(&params)
    }

    /// Run the Real, Integer and Boolean passes once over bindings of
    /// declarations of type `declared`. A test seam: the binding view is
    /// private to this module.
    #[cfg(test)]
    pub(crate) fn eval_scalar_passes_declared(
        &mut self,
        declared: DeclaredScalar,
        params: &[(String, Expression)],
    ) {
        let params = params
            .iter()
            .map(|(name, binding)| ParamBinding {
                name: name.as_str(),
                binding,
                may_be_record_alias: false,
                binding_from_modification: false,
                aggregate: false,
                enumeration: false,
                declared: super::param_binding::DeclaredType::Scalar(declared),
            })
            .collect::<Vec<_>>();
        self.eval_real_params(&params);
        self.eval_integer_param_bindings(&params);
        self.eval_boolean_params(&params);
    }

    pub(super) fn eval_integer_param_bindings(&mut self, params: &[ParamBinding<'_>]) -> bool {
        // Keep seeded integer values consistent with already-evaluated reals.
        // This prevents stale defaults from shadowing the evaluated binding for
        // the same parameter name in structural integer contexts.
        let mut progress = false;
        for (name, real_val) in &self.real_parameter_values {
            if !real_val.is_finite() || real_val.fract() != 0.0 {
                continue;
            }
            let int_val = *real_val as i64;
            if let Some(existing) = self.parameter_values.get(name).copied()
                && existing != int_val
            {
                self.parameter_values.insert(name.clone(), int_val);
                progress = true;
            }
        }

        // Collect new values to avoid cloning HashMaps for borrow splitting.
        // Build one evaluator per pass (not per parameter). `ParamEvaluator`
        // owns the same constant evaluator used by the former fallback, plus
        // scoped lookup and enumeration identity, so a second full context
        // would only duplicate every parameter and function.
        let mut param_evaluator = ParamEvaluator::new(&self.param_eval_context(None));

        let new_vals: Vec<(String, i64)> = params
            .iter()
            .filter(|param| param.declared.is(DeclaredScalar::Integer))
            .filter_map(
                |ParamBinding {
                     name,
                     binding,
                     binding_from_modification,
                     ..
                 }| {
                    if let Some(val) = self.try_eval_modifier_scoped_integer_alias(
                        name,
                        binding,
                        *binding_from_modification,
                    ) {
                        return Some(((*name).to_string(), val));
                    }

                    modification_first(*binding_from_modification, name, |scope| {
                        param_evaluator.eval_integer(binding, scope)
                    })
                    .map(|val| ((*name).to_string(), val))
                },
            )
            .collect();

        for (name, val) in new_vals {
            if self.parameter_values.get(&name).copied() != Some(val) {
                self.parameter_values.insert(name.clone(), val);
                progress = true;
            }
            if let Some(real_val) = self.real_parameter_values.get_mut(&name)
                && (real_val.fract() == 0.0)
                && (*real_val as i64 != val)
            {
                *real_val = val as f64;
                progress = true;
            }
        }
        progress
    }

    fn try_eval_modifier_scoped_integer_alias(
        &self,
        name: &str,
        binding: &Expression,
        binding_from_modification: bool,
    ) -> Option<i64> {
        if !binding_from_modification {
            return None;
        }
        let target = unqualified_varref_name(binding)?;
        let source_scope = modifier_source_scope(name)?;
        rumoca_core::EvalLookup::lookup_integer(self, target, source_scope.as_str())
    }

    /// The parameter inventory the shared interpreter reads, resolving
    /// unqualified modification bindings relative to `var_context`.
    pub(crate) fn param_eval_context<'a>(
        &'a self,
        var_context: Option<&'a str>,
    ) -> ParamEvalContext<'a> {
        ParamEvalContext::new(
            &self.parameter_values,
            &self.real_parameter_values,
            &self.boolean_parameter_values,
            &self.enum_parameter_values,
            &self.array_dimensions,
            &self.functions,
            var_context,
        )
        .with_translation(
            &self.aggregate_parameter_values,
            &self.resource_roots,
            &self.declared_enumeration_literals,
        )
    }

    /// Evaluate String and array parameter bindings in one pass (MLS §10.1).
    ///
    /// A dimension reads such a parameter whole (`size(table, 1)`) or by
    /// element (`x[dims[2]]`), and a function result shape reads the String
    /// and array arguments its call binds, so their values join the scalar
    /// inventories. A value, once evaluated, is final for the pass sequence.
    pub(super) fn eval_aggregate_param_bindings(&mut self, params: &[ParamBinding<'_>]) -> bool {
        let mut param_evaluator = ParamEvaluator::new(&self.param_eval_context(None));
        let new_vals: Vec<(String, rumoca_eval_flat::constant::Value)> = params
            .iter()
            .filter(|param| {
                param.aggregate && !self.aggregate_parameter_values.contains_key(param.name)
            })
            .filter_map(
                |ParamBinding {
                     name,
                     binding,
                     binding_from_modification,
                     ..
                 }| {
                    modification_first(*binding_from_modification, name, |scope| {
                        param_evaluator.eval_aggregate(binding, scope)
                    })
                    .map(|value| ((*name).to_string(), value))
                },
            )
            .collect();
        let progress = !new_vals.is_empty();
        self.aggregate_parameter_values.extend(new_vals);
        progress
    }

    /// Try to evaluate boolean parameters in one pass.
    pub(super) fn eval_boolean_params(&mut self, params: &[ParamBinding<'_>]) -> bool {
        let mut param_evaluator = ParamEvaluator::new(&self.param_eval_context(None));
        let new_vals: Vec<(String, bool)> = params
            .iter()
            .filter(|param| param.declared.is(DeclaredScalar::Boolean))
            .filter_map(
                |ParamBinding {
                     name,
                     binding,
                     binding_from_modification,
                     ..
                 }| {
                    modification_first(*binding_from_modification, name, |scope| {
                        param_evaluator.eval_boolean(binding, scope)
                    })
                    .map(|v| ((*name).to_string(), v))
                },
            )
            .collect();

        let mut progress = false;
        for (name, val) in new_vals {
            if self.boolean_parameter_values.get(&name).copied() != Some(val) {
                self.boolean_parameter_values.insert(name, val);
                progress = true;
            }
        }
        progress
    }

    /// Try to evaluate real parameters in one pass.
    pub(super) fn eval_real_params(&mut self, params: &[ParamBinding<'_>]) -> bool {
        let mut param_evaluator = ParamEvaluator::new(&self.param_eval_context(None));
        let new_vals: Vec<(String, f64)> = params
            .iter()
            .filter(|param| param.declared.is(DeclaredScalar::Real))
            .filter_map(
                |ParamBinding {
                     name,
                     binding,
                     binding_from_modification,
                     ..
                 }| {
                    if let Some(val) =
                        modification_first(*binding_from_modification, name, |scope| {
                            param_evaluator.eval_real(binding, scope)
                        })
                    {
                        return Some(((*name).to_string(), val));
                    }
                    // Try user-defined function evaluation for function call bindings
                    self.try_eval_real_func_call(name, binding)
                        .map(|val| ((*name).to_string(), val))
                },
            )
            .collect();

        let mut progress = false;
        for (name, val) in new_vals {
            if self
                .real_parameter_values
                .get(&name)
                .copied()
                .is_none_or(|existing| existing != val)
            {
                self.real_parameter_values.insert(name, val);
                progress = true;
            }
        }
        progress
    }

    /// Try evaluating a function call binding as a real value.
    fn try_eval_real_func_call(&self, name: &str, binding: &Expression) -> Option<f64> {
        let Expression::FunctionCall {
            name: func_name,
            args,
            ..
        } = binding
        else {
            return None;
        };
        let int_ctx = self.param_eval_context(Some(name));
        eval_user_func_real(func_name, args, &int_ctx)
    }

    fn integral_real_param(&self, name: &str) -> Option<i64> {
        self.real_parameter_values.get(name).and_then(|val| {
            if val.is_finite() && val.fract() == 0.0 {
                Some(*val as i64)
            } else {
                None
            }
        })
    }

    /// Look up an integer parameter value, resolving through aliases if needed.
    pub(crate) fn get_integer_param(&self, name: &str) -> Option<i64> {
        // Try direct lookup in integer parameters first
        if let Some(val) = self.parameter_values.get(name).copied() {
            // A fully-evaluated real value is authoritative over the integer
            // table, which can carry a stale declaration default seeded from an
            // integer literal (MLS 7.2.4: modifiers override the declaration
            // default). When such a real value exists, defer to it entirely: an
            // integral real yields that integer, while a non-integral real means
            // the quantity is a Real, not an Integer, so report no integer here
            // rather than falling back to the stale table entry.
            if self.real_parameter_values.contains_key(name) {
                return self.integral_real_param(name);
            }
            return Some(val);
        }
        // Try alias resolution for integers
        let resolved = self.resolve_alias(name);
        if resolved != name
            && let Some(val) = self.parameter_values.get(&resolved).copied()
        {
            if self.real_parameter_values.contains_key(&resolved) {
                return self.integral_real_param(&resolved);
            }
            return Some(val);
        }
        None
    }

    /// Look up a boolean parameter value, resolving through aliases if needed.
    pub(crate) fn get_boolean_param(&self, name: &str) -> Option<bool> {
        // Try direct lookup first
        if let Some(val) = self.boolean_parameter_values.get(name) {
            return Some(*val);
        }
        // Try alias resolution
        let resolved = self.resolve_alias(name);
        if resolved != name {
            return self.boolean_parameter_values.get(&resolved).copied();
        }
        None
    }
}

fn unqualified_varref_name(expr: &Expression) -> Option<&str> {
    let Expression::VarRef {
        name, subscripts, ..
    } = expr
    else {
        return None;
    };
    if !subscripts.is_empty() {
        return None;
    }
    let path = rumoca_core::ComponentPath::from_flat_path(name.as_str());
    (path.len() == 1).then_some(name.as_str())
}

fn modifier_source_scope(name: &str) -> Option<String> {
    let variable_path = rumoca_core::ComponentPath::from_flat_path(name);
    let component_scope = variable_path.parent()?;
    let source_scope = component_scope.parent()?;
    Some(source_scope.to_flat_string())
}

/// Evaluate a binding in the scope its names were qualified in.
///
/// Flatten qualifies a modification binding from the scope the modifier is
/// written in (MLS 3.7 §7.2.4), so its names are complete flat names: a
/// lookup from the modified component's own scope would let that component
/// shadow them, as in `tank(s = s)`, where the binding reads the enclosing
/// `s` and never `tank.s` itself. A modification binding is therefore read
/// from the root first; a declaration binding, and a modification binding
/// whose names do not resolve there, keep the scoped lookup from the
/// variable's component.
fn modification_first<T>(
    binding_from_modification: bool,
    name: &str,
    mut evaluate: impl FnMut(Option<&str>) -> Option<T>,
) -> Option<T> {
    binding_from_modification
        .then(|| evaluate(None))
        .flatten()
        .or_else(|| evaluate(Some(name)))
}

/// The fields one extends clause gives a `final` value modification.
fn final_modified_in(ext: &rumoca_ir_ast::Extend) -> impl Iterator<Item = String> + '_ {
    ext.modifications
        .iter()
        .filter(|m| m.final_ && !m.redeclare)
        .filter_map(|modification| match &modification.expr {
            rumoca_ir_ast::Expression::Modification { target, .. } => match target.parts.as_slice()
            {
                [part] => Some(part.ident.text.to_string()),
                _ => None,
            },
            _ => None,
        })
}

/// The fields an extends clause of `record`, or of a record it extends, gives a
/// `final` value modification (`extends Base(final b = 3)`, MLS 3.7 §7.2.6).
fn final_modified_fields(
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    record: &rumoca_ir_ast::ClassDef,
) -> Vec<String> {
    let mut names = Vec::new();
    let mut pending = vec![record];
    let mut seen = std::collections::HashSet::new();
    while let Some(class) = pending.pop() {
        if !seen.insert(class as *const rumoca_ir_ast::ClassDef as usize) {
            continue;
        }
        for ext in &class.extends {
            names.extend(final_modified_in(ext));
            if let Some(base) = ext.base_def_id.and_then(|def_id| class_index.get(def_id)) {
                pending.push(base);
            }
        }
    }
    names
}
