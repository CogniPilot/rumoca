//! Canonicalization of function-call identity in a flat model.
//!
//! Two rewrites live here. The collected-table canonicalizer restates every
//! call site against the exact function the collection phase inserted, so a
//! callee is named by the table's key and carries its exact
//! [`rumoca_core::FunctionInstanceId`]. The scoped canonicalizer resolves a
//! call written in a caller's lexical scope (MLS §5.3) to the qualified name
//! the class tree exposes, before the callable is collected at all.

use super::*;

pub(crate) fn canonicalize_collected_function_calls(
    flat: &mut flat::Model,
    class_index: &ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    canonicalize_calls(flat, class_index, std::iter::empty())
}

/// Calls in a package binding and calls in the model must refer to the
/// same collected instances before package specialization (MLS §7.3).
pub(super) fn canonicalize_calls<'a>(
    flat: &mut flat::Model,
    class_index: &ast::ClassDefIndex<'_>,
    bindings: impl Iterator<Item = &'a mut rumoca_core::Expression>,
) -> Result<(), FlattenError> {
    let canonical_functions = collect_canonical_functions(flat)?;
    if canonical_functions.is_empty() {
        return Ok(());
    }
    let mut rewriter = CollectedFunctionCallCanonicalizer {
        canonical_functions,
        functional_formals: flat
            .functions
            .values()
            .flat_map(|function| &function.inputs)
            .filter(|input| input.type_class == Some(rumoca_core::ClassType::Function))
            .filter_map(|input| input.def_id)
            .collect(),
        class_index,
        nonreplaceability_by_path: HashMap::new(),
        error: None,
    };

    for binding in bindings {
        *binding = rewriter.rewrite_expression(binding);
    }
    for entry in flat.call_results.iter_mut() {
        entry.call = rewriter.rewrite_expression(&entry.call);
    }
    for var in flat.variables.values_mut() {
        for expr in [
            &mut var.binding,
            &mut var.start,
            &mut var.min,
            &mut var.max,
            &mut var.nominal,
        ]
        .into_iter()
        .flatten()
        {
            *expr = rewriter.rewrite_expression(expr);
        }
    }
    for eq in flat
        .equations
        .iter_mut()
        .chain(flat.initial_equations.iter_mut())
    {
        eq.residual = rewriter.rewrite_expression(&eq.residual);
    }
    // A structured family's comprehension template is a peer copy of its scalar
    // residual, so its calls must be given the same exact instance identity here.
    // Argument-slot materialization reads templates too, and an uncanonicalized
    // template would reach it carrying only declaration identity.
    for family in flat
        .structured_equations
        .iter_mut()
        .chain(flat.initial_structured_equations.iter_mut())
    {
        if let Some(template) = &mut family.template {
            template.body = rewriter.rewrite_expressions(&template.body);
        }
    }
    for chain in &mut flat.when_chains {
        for branch in chain.branches_mut() {
            branch.condition = rewriter.rewrite_expression(&branch.condition);
            canonicalize_when_equations(&mut branch.equations, &mut rewriter);
        }
    }
    for assertion in flat
        .assert_equations
        .iter_mut()
        .chain(flat.initial_assert_equations.iter_mut())
    {
        assertion.condition = rewriter.rewrite_expression(&assertion.condition);
        assertion.message = rewriter.rewrite_expression(&assertion.message);
        if let Some(level) = &mut assertion.level {
            *level = rewriter.rewrite_expression(level);
        }
    }
    for algorithm in flat
        .algorithms
        .iter_mut()
        .chain(flat.initial_algorithms.iter_mut())
    {
        for statement in &mut algorithm.statements {
            *statement = rewriter.rewrite_statement(statement);
        }
    }
    for function in flat.functions.values_mut() {
        for derivative in &mut function.derivatives {
            derivative.derivative_function =
                rewriter.canonicalize_derivative_reference(&derivative.derivative_function)?;
        }
        for param in function
            .inputs
            .iter_mut()
            .chain(function.outputs.iter_mut())
            .chain(function.locals.iter_mut())
        {
            canonicalize_function_param_expressions(param, &mut rewriter);
        }
        for statement in &mut function.body {
            *statement = rewriter.rewrite_statement(statement);
        }
    }
    match rewriter.error {
        Some(error) => Err(error),
        None => Ok(()),
    }
}

fn collect_canonical_functions(flat: &flat::Model) -> Result<CanonicalFunctionIndex, FlattenError> {
    let mut index = CanonicalFunctionIndex::default();
    for function in flat.functions.values() {
        let instance_id = function
            .instance_id
            .ok_or_else(|| FlattenError::internal("missing function instance identity"))?;
        index.insert(CanonicalFunction {
            name: function.name.clone(),
            def_id: function.def_id,
            instance_id,
            is_constructor: function.is_constructor,
        })?;
    }
    Ok(index)
}

fn canonicalize_when_equations(
    equations: &mut [flat::WhenEquation],
    rewriter: &mut CollectedFunctionCallCanonicalizer,
) {
    for equation in equations {
        match equation {
            flat::WhenEquation::Assign { value, .. }
            | flat::WhenEquation::AssignElement { value, .. }
            | flat::WhenEquation::Reinit { value, .. } => {
                *value = rewriter.rewrite_expression(value);
            }
            flat::WhenEquation::Assert {
                condition,
                message,
                level,
                ..
            } => {
                *condition = rewriter.rewrite_expression(condition);
                *message = rewriter.rewrite_expression(message);
                if let Some(level) = level.as_deref_mut() {
                    *level = rewriter.rewrite_expression(level);
                }
            }
            flat::WhenEquation::Terminate { message, .. } => {
                *message = rewriter.rewrite_expression(message);
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => {
                for (condition, branch_equations) in branches {
                    *condition = rewriter.rewrite_expression(condition);
                    canonicalize_when_equations(branch_equations, rewriter);
                }
                if let Some(else_branch) = else_branch {
                    canonicalize_when_equations(else_branch, rewriter);
                }
            }
            flat::WhenEquation::Invoke { function, .. }
            | flat::WhenEquation::FunctionCallOutputs { function, .. } => {
                *function = rewriter.rewrite_expression(function);
            }
        }
    }
}

/// Canonicalize every parameter expression argument-slot materialization also
/// visits, so no attribute expression reaches it without exact call identity.
fn canonicalize_function_param_expressions(
    param: &mut rumoca_core::FunctionParam,
    rewriter: &mut CollectedFunctionCallCanonicalizer,
) {
    for expression in [&mut param.default, &mut param.min, &mut param.max]
        .into_iter()
        .flatten()
    {
        *expression = rewriter.rewrite_expression(expression);
    }
    for subscript in &mut param.shape_expr {
        if let rumoca_core::Subscript::Expr { expr, .. } = subscript {
            **expr = rewriter.rewrite_expression(expr);
        }
    }
}

struct CanonicalFunction {
    name: rumoca_core::VarName,
    def_id: Option<rumoca_core::DefId>,
    instance_id: rumoca_core::FunctionInstanceId,
    is_constructor: bool,
}

#[derive(Clone, Copy)]
struct CanonicalFunctionMatch<'a> {
    function: &'a CanonicalFunction,
    exact_instance: bool,
}

#[derive(Default)]
struct CanonicalFunctionIndex {
    entries: Vec<CanonicalFunction>,
    by_name: HashMap<rumoca_core::VarName, usize>,
    by_instance: HashMap<rumoca_core::FunctionInstanceId, usize>,
    unique_by_def: HashMap<rumoca_core::DefId, Option<usize>>,
}

impl CanonicalFunctionIndex {
    fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    fn insert(&mut self, function: CanonicalFunction) -> Result<(), FlattenError> {
        let entry = self.entries.len();
        if self.by_name.insert(function.name.clone(), entry).is_some() {
            return Err(FlattenError::internal(format!(
                "duplicate canonical function name `{}`",
                function.name
            )));
        }
        if self
            .by_instance
            .insert(function.instance_id, entry)
            .is_some()
        {
            return Err(FlattenError::internal(format!(
                "duplicate canonical function instance {}",
                function.instance_id.index()
            )));
        }
        if let Some(def_id) = function.def_id {
            self.unique_by_def
                .entry(def_id)
                .and_modify(|candidate| *candidate = None)
                .or_insert(Some(entry));
        }
        self.entries.push(function);
        Ok(())
    }

    fn by_reference(
        &self,
        class_index: &ast::ClassDefIndex<'_>,
        reference: &rumoca_core::Reference,
    ) -> Option<CanonicalFunctionMatch<'_>> {
        if let Some(resolved) = reference.resolved_function() {
            return self.by_instance.get(&resolved.instance_id).map(|entry| {
                CanonicalFunctionMatch {
                    function: &self.entries[*entry],
                    exact_instance: true,
                }
            });
        }
        // A collected declaration wins over an unrelated short key. An
        // alias exposing a different implementation has no body of its own.
        if let Some(entry) = self.by_name.get(reference.var_name())
            && shadowed_declaration(
                class_index,
                reference.component_ref(),
                self.entries[*entry].def_id,
            )
            .is_none_or(|id| !self.unique_by_def.contains_key(&id))
        {
            return Some(CanonicalFunctionMatch {
                function: &self.entries[*entry],
                exact_instance: false,
            });
        }
        self.sole_by_def(reference.target_def_id()?)
            .map(|function| CanonicalFunctionMatch {
                function,
                exact_instance: false,
            })
    }

    /// Match only a collected exposure whose complete rendered path can be
    /// reconstructed from the occurrence's exact enclosing `DefId` chain.
    /// Multiple valid closures remain ambiguous and therefore unresolved.
    fn by_lexical_path(
        &self,
        reference: &rumoca_core::Reference,
        class_index: &ast::ClassDefIndex<'_>,
    ) -> Option<CanonicalFunctionMatch<'_>> {
        if reference.resolved_function().is_some() {
            return None;
        }
        let component_ref = reference.component_ref()?;
        let target_def_id = reference.target_def_id()?;
        let mut matched = None;
        for function in self
            .entries
            .iter()
            .filter(|function| function.def_id == Some(target_def_id))
        {
            if callable_scope_identity::scope_qualified_path(
                class_index,
                component_ref,
                &function.name,
            )
            .is_none()
            {
                continue;
            }
            if matched.is_some() {
                return None;
            }
            matched = Some(CanonicalFunctionMatch {
                function,
                exact_instance: false,
            });
        }
        matched
    }

    fn sole_by_def(&self, def_id: rumoca_core::DefId) -> Option<&CanonicalFunction> {
        self.unique_by_def
            .get(&def_id)
            .copied()
            .flatten()
            .map(|entry| &self.entries[entry])
    }
}

struct CollectedFunctionCallCanonicalizer<'a> {
    canonical_functions: CanonicalFunctionIndex,
    functional_formals: FxHashSet<rumoca_core::DefId>,
    class_index: &'a ast::ClassDefIndex<'a>,
    nonreplaceability_by_path: HashMap<(bool, Vec<rumoca_core::DefId>), bool>,
    error: Option<FlattenError>,
}

impl CollectedFunctionCallCanonicalizer<'_> {
    fn canonicalize_derivative_reference(
        &mut self,
        reference: &rumoca_core::Reference,
    ) -> Result<rumoca_core::Reference, FlattenError> {
        let span = reference
            .span()
            .expect("derivative annotation retains source provenance");
        let matched = self
            .canonical_function_for_reference(reference)
            .ok_or_else(|| {
                FlattenError::missing_resolved_class_metadata(
                    reference.as_str(),
                    "derivative function instance",
                    span,
                )
            })?;
        let name = matched.function.name.clone();
        let instance_id = matched.function.instance_id;
        let transitively_non_replaceable =
            self.occurrence_proves_transitive_nonreplaceability(reference);
        Ok(reference.with_var_name(name).with_resolved_function(
            rumoca_core::ResolvedFunctionReference {
                instance_id,
                base_part_count: reference
                    .component_ref()
                    .map_or(0, |value| value.parts().len()),
                transitively_non_replaceable,
            },
        ))
    }

    fn record_call_kind_conflict(
        &mut self,
        name: &rumoca_core::Reference,
        occurrence_is_constructor: bool,
        canonical_instance: rumoca_core::FunctionInstanceId,
        canonical_is_constructor: bool,
        span: rumoca_core::Span,
    ) {
        if occurrence_is_constructor && !canonical_is_constructor {
            self.error.get_or_insert_with(|| {
                FlattenError::inconsistent_function_call_kind(
                    name.as_str(),
                    canonical_instance,
                    span,
                )
            });
        }
    }

    fn canonical_function_for_reference(
        &self,
        reference: &rumoca_core::Reference,
    ) -> Option<CanonicalFunctionMatch<'_>> {
        // A lexical formal owns the call until function-argument specialization
        // substitutes its actual argument. A collected callable can share its name.
        if reference
            .target_def_id()
            .is_some_and(|id| self.functional_formals.contains(&id))
        {
            return None;
        }
        self.canonical_functions
            .by_reference(self.class_index, reference)
            .or_else(|| {
                self.canonical_functions
                    .by_lexical_path(reference, self.class_index)
            })
    }

    /// A call's arguments, where a bare name denoting a collected function
    /// becomes that declaration's canonical function, found by the callee
    /// lookup (MLS §12.4.2.1): the function-argument specialization then binds
    /// the formal to the function of that declaration, never to another
    /// function that happens to share its spelling. Unlike a callee, the
    /// argument skips the scope reconciliation and the spelling check; the
    /// match must instead belong to the argument's own declaration.
    fn rewrite_call_arguments(
        &mut self,
        args: &[rumoca_core::Expression],
    ) -> Vec<rumoca_core::Expression> {
        args.iter()
            .map(|arg| {
                self.canonical_function_argument(arg)
                    .unwrap_or_else(|| self.rewrite_expression(arg))
            })
            .collect()
    }

    fn canonical_function_argument(
        &mut self,
        arg: &rumoca_core::Expression,
    ) -> Option<rumoca_core::Expression> {
        let rumoca_core::Expression::VarRef {
            name,
            subscripts,
            span,
        } = arg
        else {
            return None;
        };
        if !subscripts.is_empty() {
            return None;
        }
        let declaration = name.target_def_id()?;
        // Only a declaration with a collected function can match; a plain
        // variable argument stops here instead of scanning the functions.
        if !self
            .canonical_functions
            .unique_by_def
            .contains_key(&declaration)
        {
            return None;
        }
        // A callee is spelled by its structured path; a name argument carries
        // its component prefix in the spelling. Looked up as a callee, both
        // forms of one declaration reach the same canonical function.
        let as_callee = name.with_var_name(name.component_ref()?.to_var_name());
        let matched = self.canonical_function_for_reference(&as_callee)?;
        // A constructor named as an argument keeps its call kind open, as a
        // callee whose kind is not yet established does.
        if matched.function.def_id != Some(declaration) || matched.function.is_constructor {
            return None;
        }
        let canonical_name = matched.function.name.clone();
        let instance_id = matched.function.instance_id;
        let base_part_count = name
            .component_ref()
            .map(|reference| reference.parts().len())
            .unwrap_or(0);
        let transitively_non_replaceable =
            self.occurrence_proves_transitive_nonreplaceability(name);
        Some(rumoca_core::Expression::VarRef {
            name: name.with_var_name(canonical_name).with_resolved_function(
                rumoca_core::ResolvedFunctionReference {
                    instance_id,
                    base_part_count,
                    transitively_non_replaceable,
                },
            ),
            subscripts: Vec::new(),
            span: *span,
        })
    }

    fn occurrence_proves_transitive_nonreplaceability(
        &mut self,
        reference: &rumoca_core::Reference,
    ) -> bool {
        let Some(component) = reference.component_ref() else {
            return false;
        };
        let is_structured = component
            .parts()
            .iter()
            .all(|part| !part.ident.contains('.'));
        let path = component
            .parts()
            .iter()
            .map(|part| part.def_id)
            .collect::<Vec<_>>();
        let key = (is_structured, path);
        if let Some(proven) = self.nonreplaceability_by_path.get(&key) {
            return *proven;
        }
        let proven = super::request_proves_transitive_non_replaceability(
            self.class_index,
            &FunctionRequest::from_reference(reference),
        );
        self.nonreplaceability_by_path.insert(key, proven);
        proven
    }
}

impl ExpressionRewriter for CollectedFunctionCallCanonicalizer<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_expression(&mut self, expr: &rumoca_core::Expression) -> rumoca_core::Expression {
        let rumoca_core::Expression::FunctionCall {
            name,
            args,
            is_constructor,
            span,
        } = expr
        else {
            return self.walk_expression(expr);
        };
        let reconciled = callable_scope_identity::scope_qualified_reference(self.class_index, name);
        let name = reconciled.as_ref().unwrap_or(name);
        if name.resolved_function().is_none()
            && let Some(component_ref) = name.component_ref()
            && component_ref.to_var_name() != *name.var_name()
        {
            self.error.get_or_insert_with(|| {
                FlattenError::inconsistent_function_reference(
                    name.as_str(),
                    component_ref.to_var_name().as_str(),
                    *span,
                )
            });
            return self.walk_expression(expr);
        }
        let args = self.rewrite_call_arguments(args);
        if let Some((
            canonical_name,
            canonical_instance,
            canonical_is_constructor,
            exact_instance,
        )) = self.canonical_function_for_reference(name).map(|matched| {
            (
                matched.function.name.clone(),
                matched.function.instance_id,
                matched.function.is_constructor,
                matched.exact_instance,
            )
        }) {
            if exact_instance {
                self.record_call_kind_conflict(
                    name,
                    *is_constructor,
                    canonical_instance,
                    canonical_is_constructor,
                    *span,
                );
            }
            let base_part_count = name
                .component_ref()
                .map(|reference| reference.parts().len())
                .unwrap_or(0);
            let transitively_non_replaceable =
                self.occurrence_proves_transitive_nonreplaceability(name);
            let call_kind_agrees = *is_constructor == canonical_is_constructor;
            let canonical_name = name.with_var_name(canonical_name);
            // A name-only or declaration-only match may continue carrying an
            // already established call kind, but it cannot mint the exact
            // identity that a later pass could use to launder a contradictory
            // kind into constructor semantics. Exact-instance input, or a
            // fallback whose kind already agrees, remains safe to canonicalize.
            let name = if exact_instance || call_kind_agrees {
                canonical_name.with_resolved_function(rumoca_core::ResolvedFunctionReference {
                    instance_id: canonical_instance,
                    base_part_count,
                    transitively_non_replaceable,
                })
            } else {
                canonical_name
            };
            return rumoca_core::Expression::FunctionCall {
                name,
                args,
                // The exact collected callable owns its kind. This semantic
                // completion is what turns an operator-record conversion
                // occurrence selected through its constructor function into
                // the structural constructor call represented in Flat.
                is_constructor: if exact_instance {
                    canonical_is_constructor
                } else {
                    *is_constructor
                },
                span: *span,
            };
        }
        rumoca_core::Expression::FunctionCall {
            name: name.clone(),
            args,
            is_constructor: *is_constructor,
            span: *span,
        }
    }
}

impl StatementRewriter for CollectedFunctionCallCanonicalizer<'_> {
    fn rewrite_statement(&mut self, statement: &rumoca_core::Statement) -> rumoca_core::Statement {
        let rumoca_core::Statement::FunctionCall {
            comp,
            args,
            outputs,
            span,
        } = statement
        else {
            return self.walk_statement(statement);
        };
        let canonical_call = self.rewrite_expression(&rumoca_core::Expression::FunctionCall {
            name: comp.clone(),
            args: Vec::new(),
            is_constructor: false,
            span: *span,
        });
        let rumoca_core::Expression::FunctionCall {
            name: comp,
            args: empty_args,
            ..
        } = canonical_call
        else {
            unreachable!("function-call canonicalization preserves call shape");
        };
        debug_assert!(empty_args.is_empty());
        rumoca_core::Statement::FunctionCall {
            comp,
            args: self.rewrite_call_arguments(args),
            outputs: outputs
                .iter()
                .map(|output| {
                    output.as_ref().map(|output| {
                        rumoca_core::StatementRewriter::rewrite_component_reference(self, output)
                    })
                })
                .collect(),
            span: *span,
        }
    }
}

pub(crate) fn canonicalize_function_calls_in_expression_with_scope(
    expr: &mut rumoca_core::Expression,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    caller_scope: Option<&str>,
) {
    if caller_scope.is_none() {
        return;
    }
    *expr = ScopedFunctionCallCanonicalizer {
        tree,
        class_index,
        caller_scope,
    }
    .rewrite_expression(expr);
}

struct ScopedFunctionCallCanonicalizer<'a> {
    tree: &'a ast::ClassTree,
    class_index: &'a ast::ClassDefIndex<'a>,
    caller_scope: Option<&'a str>,
}

impl ExpressionRewriter for ScopedFunctionCallCanonicalizer<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_expression(&mut self, expr: &rumoca_core::Expression) -> rumoca_core::Expression {
        let rumoca_core::Expression::FunctionCall {
            name,
            args,
            is_constructor,
            span,
        } = expr
        else {
            return self.walk_expression(expr);
        };
        let args = self.rewrite_expressions(args);
        if *is_constructor {
            return rumoca_core::Expression::FunctionCall {
                name: name.clone(),
                args,
                is_constructor: *is_constructor,
                span: *span,
            };
        }
        let Some(resolved_name) = canonical_function_name_with_scope(
            name,
            self.tree,
            self.class_index,
            self.caller_scope,
        ) else {
            return rumoca_core::Expression::FunctionCall {
                name: name.clone(),
                args,
                is_constructor: *is_constructor,
                span: *span,
            };
        };
        rumoca_core::Expression::FunctionCall {
            name: resolved_function_reference(name, resolved_name, self.tree, self.class_index),
            args,
            is_constructor: *is_constructor,
            span: *span,
        }
    }
}

fn canonical_function_name_with_scope(
    reference: &rumoca_core::Reference,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    caller_scope: Option<&str>,
) -> Option<String> {
    if let Some(def_id) = reference.target_def_id()
        && let Some(class_def) = class_index.get(def_id)
        && class_def.class_type == rumoca_core::ClassType::Function
        && !class_def.partial
    {
        return class_index
            .qualified_name(def_id)
            .map(str::to_string)
            .filter(|name| name != reference.as_str());
    }

    let resolved =
        resolve_function_class_with_scope(tree, class_index, reference.as_str(), caller_scope)?;
    if resolved.class_def.class_type != rumoca_core::ClassType::Function
        || resolved.class_def.partial
    {
        return None;
    }
    (resolved.exposed_name != reference.as_str()).then_some(resolved.exposed_name)
}

fn resolved_function_reference(
    original: &rumoca_core::Reference,
    resolved_name: String,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
) -> rumoca_core::Reference {
    let Some(component_ref) = original.component_ref() else {
        return original.with_var_name(rumoca_core::VarName::new(resolved_name));
    };
    let Some(target) = tree.name_map.get(&resolved_name).copied().or_else(|| {
        class_index
            .get_by_qualified_name(&resolved_name)
            .and_then(|class_def| class_def.def_id)
    }) else {
        return original.clone();
    };
    let mut parts = component_ref.parts().to_vec();
    parts
        .last_mut()
        .expect("checked component reference is nonempty")
        .def_id = target;
    let component_ref = rumoca_core::ComponentReference::construct(
        component_ref.local(),
        component_ref.span(),
        parts,
    )
    .expect("rewriting one identity preserves a checked component reference");
    original.with_rewritten_component_reference(original.as_str(), component_ref)
}

/// Name every unqualified function call in an element that `package`
/// inherits through the member `package` exposes under that name.
///
/// MLS §7.1: inherited elements are looked up in the derived class, so the
/// binding `h_default = f(p_default)` declared in a base package calls, as an
/// element of `package`, the `f` that `package` exposes, whose body in turn
/// resolves its own members (a redeclared `g`) in `package`. A call whose
/// callee `package` itself declares, or that `package` does not expose as a
/// function, keeps its identity.
pub(crate) fn expose_inherited_function_calls(
    expr: &rumoca_core::Expression,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    package: (&str, rumoca_core::DefId),
) -> Option<rumoca_core::Expression> {
    let mut exposer = InheritedFunctionCallExposer {
        tree,
        class_index,
        package,
        changed: false,
    };
    let exposed = exposer.rewrite_expression(expr);
    exposer.changed.then_some(exposed)
}

struct InheritedFunctionCallExposer<'a> {
    changed: bool,
    tree: &'a ast::ClassTree,
    class_index: &'a ast::ClassDefIndex<'a>,
    package: (&'a str, rumoca_core::DefId),
}

impl InheritedFunctionCallExposer<'_> {
    fn exposed_reference(&self, name: &rumoca_core::Reference) -> Option<rumoca_core::Reference> {
        let component_ref = name.component_ref()?;
        let [part] = component_ref.parts() else {
            return None;
        };
        let callee = self.class_index.get(part.def_id)?;
        if callee.class_type != rumoca_core::ClassType::Function
            || self.class_index.parent_def_id(part.def_id) == Some(self.package.1)
        {
            return None;
        }
        let exposed_name = format!("{}.{}", self.package.0, part.ident);
        let exposed =
            resolve_function_class_with_scope(self.tree, self.class_index, &exposed_name, None)?;
        if exposed.class_def.class_type != rumoca_core::ClassType::Function {
            return None;
        }
        Some(crate::pipeline::retarget_exposed_function_reference(
            name,
            exposed_name,
            self.package.0,
            self.package.1,
            exposed.class_def.def_id?,
            self.class_index,
        ))
    }
}

impl ExpressionRewriter for InheritedFunctionCallExposer<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_expression(&mut self, expr: &rumoca_core::Expression) -> rumoca_core::Expression {
        let rumoca_core::Expression::FunctionCall {
            name,
            args,
            is_constructor: false,
            span,
        } = expr
        else {
            return self.walk_expression(expr);
        };
        let exposed = self.exposed_reference(name);
        self.changed |= exposed.is_some();
        rumoca_core::Expression::FunctionCall {
            name: exposed.unwrap_or_else(|| name.clone()),
            args: self.rewrite_expressions(args),
            is_constructor: false,
            span: *span,
        }
    }
}
