use rumoca_eval_ast::eval_instantiate::{InstantiateEvalCtx, evaluate_component_condition};
use rumoca_ir_ast as ast;

use super::connections;
use super::inheritance::required_location_to_span;
use super::source_scope::location_source_scope;
use super::{InstantiateContext, InstantiateError, InstantiateResult};

/// Convert algorithm statements to instance statements.
pub(super) fn algorithms_to_instance(
    ctx: &InstantiateContext,
    algorithms: &[Vec<rumoca_ir_ast::Statement>],
    origin: &ast::QualifiedName,
    source_map: &rumoca_core::SourceMap,
) -> InstantiateResult<Vec<Vec<ast::InstanceStatement>>> {
    algorithms
        .iter()
        .map(|stmts| {
            stmts
                .iter()
                .map(|stmt| {
                    let location = stmt.get_location();
                    let (source_scope, source_scope_id) = location_source_scope(ctx, location)
                        .map_or((None, None), |(scope, scope_id)| (Some(scope), scope_id));
                    Ok(ast::InstanceStatement {
                        statement: stmt.clone(),
                        origin: origin.clone(),
                        source_scope,
                        source_scope_id,
                        span: required_location_to_span(
                            location,
                            source_map,
                            "algorithm statement",
                        )?,
                    })
                })
                .collect()
        })
        .collect()
}

/// Convert borrowed equations to instance equations.
pub(super) fn equations_to_instance_cloned(
    ctx: &InstantiateContext,
    equations: &[ast::Equation],
    origin: &ast::QualifiedName,
    source_map: &rumoca_core::SourceMap,
    eval_ctx: Option<&InstantiateEvalCtx<'_>>,
) -> InstantiateResult<Vec<ast::InstanceEquation>> {
    equations_to_instance(ctx, equations, origin, source_map, eval_ctx, false)
}

/// Convert non-connection equations to instance equations in one pass.
pub(super) fn equations_to_instance_without_connections(
    ctx: &InstantiateContext,
    equations: &[ast::Equation],
    origin: &ast::QualifiedName,
    source_map: &rumoca_core::SourceMap,
    eval_ctx: Option<&InstantiateEvalCtx<'_>>,
) -> InstantiateResult<Vec<ast::InstanceEquation>> {
    equations_to_instance(ctx, equations, origin, source_map, eval_ctx, true)
}

fn equations_to_instance(
    ctx: &InstantiateContext,
    equations: &[ast::Equation],
    origin: &ast::QualifiedName,
    source_map: &rumoca_core::SourceMap,
    eval_ctx: Option<&InstantiateEvalCtx<'_>>,
    remove_connections: bool,
) -> InstantiateResult<Vec<ast::InstanceEquation>> {
    let mut instances = Vec::new();
    append_instance_equations(
        &mut instances,
        ctx,
        equations,
        origin,
        source_map,
        eval_ctx,
        remove_connections,
    )?;
    Ok(instances)
}

fn append_instance_equations(
    instances: &mut Vec<ast::InstanceEquation>,
    ctx: &InstantiateContext,
    equations: &[ast::Equation],
    origin: &ast::QualifiedName,
    source_map: &rumoca_core::SourceMap,
    eval_ctx: Option<&InstantiateEvalCtx<'_>>,
    remove_connections: bool,
) -> InstantiateResult<()> {
    for equation in equations {
        if let Some(selected) = select_structural_if_branch(equation, eval_ctx) {
            append_instance_equations(
                instances,
                ctx,
                selected,
                origin,
                source_map,
                eval_ctx,
                remove_connections,
            )?;
            continue;
        }
        if remove_connections && connections::is_connect_equation(equation) {
            continue;
        }
        let location = equation.get_location();
        let (source_scope, source_scope_id) = location_source_scope(ctx, location)
            .map_or((None, None), |(scope, scope_id)| (Some(scope), scope_id));
        instances.push(ast::InstanceEquation {
            equation: equation.clone(),
            origin: origin.clone(),
            source_scope,
            source_scope_id,
            span: equation_owner_span(equation, location, source_map)?,
        });
    }
    Ok(())
}

/// The if-equations among `equations` (and the branches they select) whose
/// branch instantiation selects by evaluating component references, each
/// with the conditions it evaluated (SPEC_0040 DAE-C22).
pub(super) fn parameter_branch_selections(
    equations: &[ast::Equation],
    origin: &ast::QualifiedName,
    source_map: &rumoca_core::SourceMap,
    eval_ctx: Option<&InstantiateEvalCtx<'_>>,
) -> InstantiateResult<Vec<ast::InstanceBranchSelection>> {
    let mut selections = Vec::new();
    for equation in equations {
        let Some(selected) = select_structural_if_branch(equation, eval_ctx) else {
            continue;
        };
        if let ast::Equation::If { cond_blocks, .. } = equation {
            let conditions = evaluated_conditions(cond_blocks, eval_ctx);
            if conditions
                .iter()
                .any(|condition| !ast::collect_component_refs(condition).is_empty())
            {
                selections.push(ast::InstanceBranchSelection {
                    conditions,
                    origin: origin.clone(),
                    span: equation_owner_span(equation, equation.get_location(), source_map)?,
                });
            }
        }
        selections.extend(parameter_branch_selections(
            selected, origin, source_map, eval_ctx,
        )?);
    }
    Ok(selections)
}

/// The conditions a selection evaluates: each up to and including the first
/// that holds.
fn evaluated_conditions(
    cond_blocks: &[ast::EquationBlock],
    eval_ctx: Option<&InstantiateEvalCtx<'_>>,
) -> Vec<ast::Expression> {
    let mut conditions = Vec::new();
    for block in cond_blocks {
        conditions.push(block.cond.clone());
        if eval_ctx.and_then(|eval| evaluate_component_condition(eval, &block.cond)) == Some(true) {
            break;
        }
    }
    conditions
}

fn equation_owner_span(
    equation: &ast::Equation,
    location: Option<&rumoca_core::Location>,
    source_map: &rumoca_core::SourceMap,
) -> InstantiateResult<rumoca_core::Span> {
    match equation {
        ast::Equation::FunctionCall { span, .. } => Ok(*span),
        ast::Equation::Simple { lhs, rhs } => {
            let lhs = lhs.span();
            let rhs = rhs.span();
            if lhs.source != rhs.source || lhs.start > rhs.end {
                return Err(Box::new(InstantiateError::missing_source_context(
                    "simple equation operands do not form one ordered source span",
                )));
            }
            Ok(rumoca_core::Span::new(lhs.source, lhs.start, rhs.end))
        }
        _ => required_location_to_span(location, source_map, "equation"),
    }
}

/// Select an if-equation branch at instantiation time.
///
/// This is deliberately narrow. The instantiation-time condition evaluator was
/// written for conditional components (MLS §4.4.5), where the condition is
/// required to be a parameter expression of the enclosing class. Applied to an
/// arbitrary if-equation it answers questions it cannot see the data for: it
/// reads a variable's `start` attribute as if it were the variable's value, and
/// it treats a qualified name it failed to resolve (`Medium.ThermoStates`
/// through a package alias) as an enumeration literal. Both turn "unknown" into
/// a confident wrong branch, which SPEC_0008 forbids and which silently deletes
/// equations.
///
/// So a branch is chosen here only when the answer cannot be fabricated:
///
/// * the condition names nothing — a literal expression is decided by itself; or
/// * the branches contribute different numbers of equations, which MLS §8.3.4
///   permits only for a parameter-expression condition. Such an if-equation
///   cannot survive to the DAE unresolved, so the model itself asserts the
///   condition is known at translation time.
///
/// Every other if-equation is a legal runtime conditional and is left intact
/// for Flat, which owns the full constant environment (package alias constants,
/// extends modifiers) that this phase lacks.
fn select_structural_if_branch<'a>(
    equation: &'a ast::Equation,
    eval_ctx: Option<&InstantiateEvalCtx<'_>>,
) -> Option<&'a [ast::Equation]> {
    let ast::Equation::If {
        cond_blocks,
        else_block,
    } = equation
    else {
        return None;
    };
    let eval_ctx = eval_ctx?;
    if !if_selection_is_grounded(cond_blocks, else_block.as_deref())
        || cond_blocks.iter().any(|block| {
            names_possibly_non_evaluable(eval_ctx, &block.cond)
                || reads_outer_element(eval_ctx, &block.cond)
                || reads_time_varying_value(eval_ctx, &block.cond)
        })
    {
        return None;
    }
    for block in cond_blocks {
        match evaluate_component_condition(eval_ctx, &block.cond) {
            Some(true) => return Some(&block.eqs),
            Some(false) => {}
            None => return None,
        }
    }
    Some(else_block.as_deref().unwrap_or_default())
}

/// Whether `condition` names a component that may be a non-evaluable parameter
/// (MLS 3.7 section 4.5): one that writes `Evaluate = false` or modifies
/// `fixed`. Such a selection is left to flatten, which evaluates `fixed` and
/// selects on evaluable parameters only.
fn names_possibly_non_evaluable(
    eval_ctx: &InstantiateEvalCtx<'_>,
    condition: &ast::Expression,
) -> bool {
    ast::collect_component_refs(condition)
        .iter()
        .any(|reference| {
            let Some(first) = reference.parts.first() else {
                return false;
            };
            let name = first.ident.text.as_ref();
            eval_ctx
                .effective_components
                .get(name)
                .is_some_and(|component| {
                    super::evaluate_annotation(component) == Some(false)
                        || component.modifications.contains_key("fixed")
                        || eval_ctx
                            .mod_env
                            .get(&ast::QualifiedName::from_ident(name).child("fixed"))
                            .is_some()
                })
        })
}

/// Whether `condition` has variability above parameter: it reads the value of
/// a component that is neither a constant nor a parameter. Only a parameter
/// expression may choose a branch at translation (MLS 3.7 section 8.3.4); a
/// variable's or an input's binding is an equation or a default, not a
/// translation-time value. The arguments of the connection-graph operators
/// (`Connections.isRoot`, `Connections.rooted`, `cardinality`) and of `size`
/// and `ndims` are not values, so they do not count. A member reached through
/// a model or record instance (`sub.n`) is judged by its own declaration.
fn reads_time_varying_value(
    eval_ctx: &InstantiateEvalCtx<'_>,
    condition: &ast::Expression,
) -> bool {
    struct Reads<'a, 'ctx> {
        eval_ctx: &'a InstantiateEvalCtx<'ctx>,
        found: bool,
    }
    impl ast::Visitor for Reads<'_, '_> {
        fn visit_expr_function_call(
            &mut self,
            comp: &ast::ComponentReference,
            args: &[ast::Expression],
        ) -> std::ops::ControlFlow<()> {
            if translation_time_operator(comp) {
                return std::ops::ControlFlow::Continue(());
            }
            self.visit_each(args, Self::visit_expression)
        }

        fn visit_component_reference(
            &mut self,
            reference: &ast::ComponentReference,
        ) -> std::ops::ControlFlow<()> {
            if names_time_varying_value(self.eval_ctx, reference) {
                self.found = true;
                return std::ops::ControlFlow::Break(());
            }
            ast::walk_component_reference_default(self, reference)
        }
    }
    let mut reads = Reads {
        eval_ctx,
        found: false,
    };
    let _ = ast::Visitor::visit_expression(&mut reads, condition);
    reads.found
}

/// The operators whose arguments are not read as values at run time.
fn translation_time_operator(comp: &ast::ComponentReference) -> bool {
    matches!(
        comp.to_string().as_str(),
        "Connections.isRoot" | "Connections.rooted" | "rooted" | "cardinality" | "size" | "ndims"
    )
}

/// Whether `reference` names a time-varying value: following each part to its
/// own declaration (this class's component, then a member of that
/// component's class), no part on the path is a constant or a parameter. A
/// `parameter` prefix on a record or model instance makes each of its members
/// a parameter, so `sub.p` (a parameter member) and `pr.x` (a member of a
/// parameter record) are parameter expressions while `r.x` (a member of a
/// record variable) and `sub.n` (an input of a model instance) are not. A part
/// of a predefined-type component (an attribute) takes that component's
/// variability. A member whose declaration cannot be resolved is treated as
/// time-varying, so its binding never decides the branch.
fn names_time_varying_value(
    eval_ctx: &InstantiateEvalCtx<'_>,
    reference: &ast::ComponentReference,
) -> bool {
    let mut parts = reference.parts.iter();
    let Some(first) = parts.next() else {
        return false;
    };
    let Some(mut component) = eval_ctx
        .effective_components
        .get(first.ident.text.as_ref())
        .cloned()
    else {
        return false;
    };
    loop {
        if matches!(
            component.variability,
            rumoca_core::Variability::Constant(_) | rumoca_core::Variability::Parameter(_)
        ) {
            return false;
        }
        let Some(part) = parts.next() else {
            return true;
        };
        let predefined = matches!(
            component.type_name.to_string().as_str(),
            "Real" | "Integer" | "Boolean" | "String"
        );
        let member = (!predefined)
            .then(|| member_declaration(eval_ctx, &component, part.ident.text.as_ref()))
            .flatten();
        let Some(member) = member else {
            return true;
        };
        component = member;
    }
}

/// The declaration of member `name` in `component`'s class, inherited members
/// included.
fn member_declaration(
    eval_ctx: &InstantiateEvalCtx<'_>,
    component: &ast::Component,
    name: &str,
) -> Option<ast::Component> {
    let class = eval_ctx.tree.get_class_by_def_id(component.type_def_id?)?;
    (eval_ctx.resolve_class_components)(eval_ctx.tree, class)
        .get(name)
        .cloned()
}

/// Whether `condition` reads an `outer` element, directly or through a local
/// binding. Its value is the matching `inner` element's (MLS §5.4), which the
/// declaring class does not hold, so the selection is left to flatten.
fn reads_outer_element(eval_ctx: &InstantiateEvalCtx<'_>, condition: &ast::Expression) -> bool {
    !super::conditional_components::outer_components_read(condition, eval_ctx.effective_components)
        .is_empty()
}

/// True when an if-equation may be decided at instantiation time: either every
/// condition is reference-free, or the branches contribute different numbers of
/// equations (MLS §8.3.4), counting a missing `else` as an empty branch.
fn if_selection_is_grounded(
    cond_blocks: &[ast::EquationBlock],
    else_block: Option<&[ast::Equation]>,
) -> bool {
    let all_conditions_are_literal = cond_blocks
        .iter()
        .all(|block| ast::collect_component_refs(&block.cond).is_empty());
    if all_conditions_are_literal {
        return true;
    }
    let first = cond_blocks.first().map_or(0, |block| block.eqs.len());
    cond_blocks.iter().any(|block| block.eqs.len() != first)
        || else_block.map_or(0, <[ast::Equation]>::len) != first
}
