//! Helpers for redirecting outer-prefixed references to resolved inner prefixes (MLS §5.4).

use indexmap::IndexSet;
use rumoca_core::{ComponentPath, ExpressionRewriter};
use rumoca_ir_ast::AstIndexMap as IndexMap;
use rumoca_ir_flat as flat;

/// Redirect outer-prefixed VarRef names in variable bindings and attributes
/// (MLS §5.4).
///
/// An `outer` element is its `inner` element, so `fix = system.fixInitial`
/// under `outer System system` reads the inner instance. This runs before
/// translation-time evaluation, which folds these bindings to select
/// if-equation branches and dimensions.
pub(crate) fn redirect_outer_variable_refs(
    flat: &mut flat::Model,
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) {
    if outer_to_inner.is_empty() {
        return;
    }
    for entry in flat.call_results.iter_mut() {
        redirect_flat_expr(&mut entry.call, outer_to_inner);
    }
    for var in flat.variables.values_mut() {
        redirect_variable_attributes(var, outer_to_inner);
    }
}

/// Redirect outer-prefixed VarRef names in one binding written after
/// [`redirect_outer_variable_refs`] ran, such as an array comprehension
/// expanded once its ranges are known (MLS §5.4).
pub(crate) fn redirect_outer_binding(
    binding: &mut rumoca_core::Expression,
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) {
    if !outer_to_inner.is_empty() {
        redirect_flat_expr(binding, outer_to_inner);
    }
}

/// Redirect outer-prefixed VarRef names in flattened equations and algorithms
/// (MLS §5.4).
///
/// When outer components are not instantiated, equations from the parent class
/// may reference the outer component's path (e.g., "initialStep.stateGraphRoot.suspend").
/// These must be redirected to the inner instance's path (e.g., "stateGraphRoot.suspend").
/// Variable bindings are redirected earlier, by [`redirect_outer_variable_refs`].
pub(crate) fn redirect_outer_refs(
    flat: &mut flat::Model,
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) {
    if outer_to_inner.is_empty() {
        return;
    }
    // Redirect VarRef names in equations.
    for eq in &mut flat.equations {
        redirect_flat_expr(&mut eq.residual, outer_to_inner);
    }
    for eq in &mut flat.initial_equations {
        redirect_flat_expr(&mut eq.residual, outer_to_inner);
    }
    // MLS §5.4: the authoritative array/loop body reads the same inner
    // instance as its materialized rows.
    for family in flat
        .structured_equations
        .iter_mut()
        .chain(flat.initial_structured_equations.iter_mut())
    {
        if let Some(template) = &mut family.template {
            template.body =
                OuterRefRedirectRewriter { outer_to_inner }.rewrite_expressions(&template.body);
        }
    }
    // Redirect each ordered branch without losing its source chain owner.
    for chain in &mut flat.when_chains {
        for branch in chain.branches_mut() {
            redirect_flat_expr(&mut branch.condition, outer_to_inner);
            redirect_when_equations(&mut branch.equations, outer_to_inner);
        }
    }
    // Redirect algorithm output names.
    for algo in &mut flat.algorithms {
        for out in &mut algo.outputs {
            *out = redirect_reference(out, outer_to_inner);
        }
    }
    for algo in &mut flat.initial_algorithms {
        for out in &mut algo.outputs {
            *out = redirect_reference(out, outer_to_inner);
        }
    }
    // Redirect definite_roots.
    let redirected_roots: IndexSet<String> = flat
        .definite_roots
        .iter()
        .map(|r| redirect_name_string(r, outer_to_inner).unwrap_or_else(|| r.clone()))
        .collect();
    flat.definite_roots = redirected_roots;
}

fn redirect_variable_attributes(
    var: &mut flat::Variable,
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) {
    for expr in [
        &mut var.start,
        &mut var.min,
        &mut var.max,
        &mut var.nominal,
        &mut var.binding,
    ]
    .into_iter()
    .flatten()
    {
        redirect_flat_expr(expr, outer_to_inner);
    }
}

/// Redirect a rumoca_core::VarName if it starts with an outer prefix.
fn redirect_var_name(
    name: &mut rumoca_core::VarName,
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) {
    if let Some(new_name) = redirect_name_string(name.as_str(), outer_to_inner) {
        *name = rumoca_core::VarName::new(new_name);
    }
}

fn redirect_reference(
    name: &rumoca_core::Reference,
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) -> rumoca_core::Reference {
    redirect_name_string(name.as_str(), outer_to_inner)
        .map(rumoca_core::Reference::new)
        .unwrap_or_else(|| name.clone())
}

/// Check if a name starts with an outer prefix and return the redirected version.
fn redirect_name_string(
    name: &str,
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) -> Option<String> {
    let path = ComponentPath::from_flat_path(name);
    for (outer_prefix, inner_prefix) in outer_to_inner {
        if let Some(relative) = path.strip_prefix(outer_prefix) {
            return Some(inner_prefix.join(&relative).to_flat_string());
        }
    }
    None
}

/// Recursively redirect outer-prefixed VarRef names in a rumoca_core::Expression.
fn redirect_flat_expr(
    expr: &mut rumoca_core::Expression,
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) {
    *expr = OuterRefRedirectRewriter { outer_to_inner }.rewrite_expression(expr);
}

struct OuterRefRedirectRewriter<'a> {
    outer_to_inner: &'a IndexMap<ComponentPath, ComponentPath>,
}

impl ExpressionRewriter for OuterRefRedirectRewriter<'_> {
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
        if let rumoca_core::Expression::VarRef {
            name,
            subscripts,
            span,
        } = expr
        {
            return rumoca_core::Expression::VarRef {
                name: redirect_reference(name, self.outer_to_inner),
                subscripts: self.rewrite_subscripts(subscripts),
                span: *span,
            };
        }
        self.walk_expression(expr)
    }
}

/// Redirect outer-prefixed VarRef names in when equations.
fn redirect_when_equations(
    equations: &mut [flat::WhenEquation],
    outer_to_inner: &IndexMap<ComponentPath, ComponentPath>,
) {
    for weq in equations.iter_mut() {
        match weq {
            flat::WhenEquation::Assign { target, value, .. } => {
                redirect_var_name(target, outer_to_inner);
                redirect_flat_expr(value, outer_to_inner);
            }
            flat::WhenEquation::AssignElement {
                target,
                subscripts,
                value,
                ..
            } => {
                *target = redirect_reference(target, outer_to_inner);
                let mut rewriter = OuterRefRedirectRewriter { outer_to_inner };
                *subscripts = rewriter.rewrite_subscripts(subscripts);
                redirect_flat_expr(value, outer_to_inner);
            }
            flat::WhenEquation::Reinit { state, value, .. } => {
                redirect_var_name(state, outer_to_inner);
                redirect_flat_expr(value, outer_to_inner);
            }
            flat::WhenEquation::Assert {
                condition,
                message,
                level,
                ..
            } => {
                redirect_flat_expr(condition, outer_to_inner);
                redirect_flat_expr(message, outer_to_inner);
                if let Some(level) = level {
                    redirect_flat_expr(level, outer_to_inner);
                }
            }
            flat::WhenEquation::Terminate { message, .. } => {
                redirect_flat_expr(message, outer_to_inner);
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => {
                for (cond, eqs) in branches {
                    redirect_flat_expr(cond, outer_to_inner);
                    redirect_when_equations(eqs, outer_to_inner);
                }
                if let Some(else_branch) = else_branch {
                    redirect_when_equations(else_branch, outer_to_inner);
                }
            }
            flat::WhenEquation::Invoke { function, .. } => {
                redirect_flat_expr(function, outer_to_inner);
            }
            flat::WhenEquation::FunctionCallOutputs {
                outputs, function, ..
            } => {
                for out in outputs {
                    redirect_var_name(out, outer_to_inner);
                }
                redirect_flat_expr(function, outer_to_inner);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::Span;
    use rumoca_core::{ComprehensionIndex, Literal};
    use rumoca_ir_flat::{Algorithm, Equation, EquationOrigin, WhenBranch, WhenChain};

    fn test_span() -> Span {
        Span::from_offsets(
            rumoca_core::SourceId::from_source_name("outer_refs_test.mo"),
            1,
            2,
        )
    }

    fn var_ref(name: &str) -> rumoca_core::Expression {
        rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::new(name),
            subscripts: Vec::new(),
            span: rumoca_core::Span::DUMMY,
        }
    }

    fn outer_reference_model() -> (flat::Model, rumoca_core::VarName) {
        let mut flat = flat::Model::new();
        flat.equations.push(Equation::new(
            var_ref("outerBus.signal"),
            Span::DUMMY,
            EquationOrigin::Binding {
                variable: "x".to_string(),
            },
        ));
        flat.initial_equations.push(Equation::new(
            rumoca_core::Expression::Range {
                start: Box::new(var_ref("outerBus.start")),
                step: None,
                end: Box::new(rumoca_core::Expression::Literal {
                    value: Literal::Integer(1),
                    span: Span::DUMMY,
                }),
                span: Span::DUMMY,
            },
            Span::DUMMY,
            EquationOrigin::Binding {
                variable: "x0".to_string(),
            },
        ));
        let mut when_branch = WhenBranch::new(var_ref("outerBus.trigger"), Span::DUMMY);
        when_branch.add_equation(flat::WhenEquation::Assign {
            target: rumoca_core::VarName::new("outerBus.target"),
            value: var_ref("outerBus.value"),
            span: Span::DUMMY,
            origin: "test".to_string(),
        });
        let when_chain = WhenChain::new(when_branch, Span::DUMMY);
        flat.when_chains.push(when_chain);
        flat.algorithms.push(Algorithm {
            statements: Vec::new(),
            outputs: vec![rumoca_core::Reference::new("outerBus.algOut")],
            span: Span::DUMMY,
            origin: "test".to_string(),
        });
        flat.initial_algorithms.push(Algorithm {
            statements: Vec::new(),
            outputs: vec![rumoca_core::Reference::new("outerBus.initOut")],
            span: Span::DUMMY,
            origin: "test".to_string(),
        });
        flat.definite_roots.insert("outerBus.root".to_string());
        let x_name = rumoca_core::VarName::new("x");
        flat.variables.insert(
            x_name.clone(),
            flat::Variable {
                name: x_name.clone(),
                start: Some(var_ref("outerBus.startAttr")),
                min: Some(var_ref("outerBus.minAttr")),
                max: Some(var_ref("outerBus.maxAttr")),
                nominal: Some(var_ref("outerBus.nominalAttr")),
                binding: Some(var_ref("outerBus.binding")),
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        (flat, x_name)
    }

    #[test]
    fn test_redirect_name_string_handles_exact_and_prefixed_matches() {
        let mut outer_to_inner = IndexMap::default();
        outer_to_inner.insert(
            ComponentPath::from_flat_path("outerBus"),
            ComponentPath::from_flat_path("innerBus"),
        );

        assert_eq!(
            redirect_name_string("outerBus", &outer_to_inner),
            Some("innerBus".to_string())
        );
        assert_eq!(
            redirect_name_string("outerBus.signal", &outer_to_inner),
            Some("innerBus.signal".to_string())
        );
        assert_eq!(redirect_name_string("other.signal", &outer_to_inner), None);
    }

    #[test]
    fn outer_redirect_keeps_regular_and_initial_templates_equal_to_their_rows() {
        let (mut flat, _) = outer_reference_model();
        let family = |row: &Equation| flat::StructuredEquationFamily {
            domain: rumoca_core::StructuredIndexDomain { binders: vec![] },
            first_equation_index: 0,
            equations_per_point: 1,
            span: row.span,
            origin: row.origin.clone(),
            regular: None,
            template: Some(rumoca_core::ComprehensionTemplate {
                body: vec![row.residual.clone()],
                scalar_view: rumoca_core::ComprehensionScalarView::BinderSubstitution,
            }),
            interiors: flat::FamilyInteriors::Materialized,
        };
        flat.structured_equations.push(family(&flat.equations[0]));
        flat.initial_structured_equations
            .push(family(&flat.initial_equations[0]));
        let outer_to_inner = IndexMap::from_iter([(
            ComponentPath::from_flat_path("outerBus"),
            ComponentPath::from_flat_path("innerBus"),
        )]);

        redirect_outer_refs(&mut flat, &outer_to_inner);

        for (family, row) in [
            (&flat.structured_equations[0], &flat.equations[0]),
            (
                &flat.initial_structured_equations[0],
                &flat.initial_equations[0],
            ),
        ] {
            assert_eq!(family.template.as_ref().unwrap().body[0], row.residual);
        }
    }

    #[test]
    fn test_redirect_outer_refs_updates_equations_whens_algorithms_and_roots() {
        let (mut flat, x_name) = outer_reference_model();
        let mut outer_to_inner = IndexMap::default();
        outer_to_inner.insert(
            ComponentPath::from_flat_path("outerBus"),
            ComponentPath::from_flat_path("innerBus"),
        );
        redirect_outer_refs(&mut flat, &outer_to_inner);

        let rumoca_core::Expression::VarRef { name, .. } = &flat.equations[0].residual else {
            panic!("expected var ref");
        };
        assert_eq!(name.as_str(), "innerBus.signal");

        let rumoca_core::Expression::Range { start, .. } = &flat.initial_equations[0].residual
        else {
            panic!("expected range expression");
        };
        let rumoca_core::Expression::VarRef { name, .. } = start.as_ref() else {
            panic!("expected range start var ref");
        };
        assert_eq!(name.as_str(), "innerBus.start");

        let rumoca_core::Expression::VarRef { name, .. } = &flat.when_chains[0].first().condition
        else {
            panic!("expected when condition var ref");
        };
        assert_eq!(name.as_str(), "innerBus.trigger");
        let flat::WhenEquation::Assign { target, value, .. } =
            &flat.when_chains[0].first().equations[0]
        else {
            panic!("expected assign equation");
        };
        assert_eq!(target.as_str(), "innerBus.target");
        let rumoca_core::Expression::VarRef { name, .. } = value else {
            panic!("expected assign value var ref");
        };
        assert_eq!(name.as_str(), "innerBus.value");

        assert_eq!(flat.algorithms[0].outputs[0].as_str(), "innerBus.algOut");
        assert_eq!(
            flat.initial_algorithms[0].outputs[0].as_str(),
            "innerBus.initOut"
        );
        assert!(flat.definite_roots.contains("innerBus.root"));
        assert!(!flat.definite_roots.contains("outerBus.root"));
        let var = flat.variables.get(&x_name).expect("expected variable");
        assert_var_ref(var.binding.as_ref(), "outerBus.binding");
    }

    #[test]
    fn test_redirect_outer_variable_refs_updates_bindings_and_attributes() {
        let (mut flat, x_name) = outer_reference_model();
        let mut outer_to_inner = IndexMap::default();
        outer_to_inner.insert(
            ComponentPath::from_flat_path("outerBus"),
            ComponentPath::from_flat_path("innerBus"),
        );
        redirect_outer_variable_refs(&mut flat, &outer_to_inner);

        let var = flat.variables.get(&x_name).expect("expected variable");
        assert_var_ref(var.start.as_ref(), "innerBus.startAttr");
        assert_var_ref(var.min.as_ref(), "innerBus.minAttr");
        assert_var_ref(var.max.as_ref(), "innerBus.maxAttr");
        assert_var_ref(var.nominal.as_ref(), "innerBus.nominalAttr");
        assert_var_ref(var.binding.as_ref(), "innerBus.binding");
    }

    #[test]
    fn test_redirect_outer_refs_updates_array_comprehension_members() {
        let mut expr = rumoca_core::Expression::ArrayComprehension {
            expr: Box::new(var_ref("outerBus.value")),
            indices: vec![ComprehensionIndex {
                binder: rumoca_core::IndexBinderProvenance::Generated,
                name: "i".to_string(),
                range: var_ref("outerBus.range"),
            }],
            filter: Some(Box::new(var_ref("outerBus.filter"))),
            span: rumoca_core::Span::DUMMY,
        };

        let mut outer_to_inner = IndexMap::default();
        outer_to_inner.insert(
            ComponentPath::from_flat_path("outerBus"),
            ComponentPath::from_flat_path("innerBus"),
        );
        redirect_flat_expr(&mut expr, &outer_to_inner);

        let rumoca_core::Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } = expr
        else {
            panic!("expected array comprehension");
        };

        let rumoca_core::Expression::VarRef { name, .. } = expr.as_ref() else {
            panic!("expected comprehension body var ref");
        };
        assert_eq!(name.as_str(), "innerBus.value");

        let rumoca_core::Expression::VarRef { name, .. } = &indices[0].range else {
            panic!("expected comprehension range var ref");
        };
        assert_eq!(name.as_str(), "innerBus.range");

        let Some(filter_expr) = filter else {
            panic!("expected comprehension filter");
        };
        let rumoca_core::Expression::VarRef { name, .. } = filter_expr.as_ref() else {
            panic!("expected comprehension filter var ref");
        };
        assert_eq!(name.as_str(), "innerBus.filter");
    }

    fn assert_var_ref(expr: Option<&rumoca_core::Expression>, expected: &str) {
        let Some(rumoca_core::Expression::VarRef { name, .. }) = expr else {
            panic!("expected var ref");
        };
        assert_eq!(name.as_str(), expected);
    }
}
