//! Shared identity for overconstrained graph declarations and queries.
use rumoca_ir_ast as ast;

use super::{Context, FlattenError, VcgPreScanData, get_connections_func};
use crate::connections_builtin::extract_potential_root_priority;
use crate::equations::format_component_ref_part;

pub(crate) fn node_name(
    ctx: &Context,
    prefix: &ast::QualifiedName,
    reference: &ast::ComponentReference,
) -> String {
    let suffix = reference
        .parts
        .iter()
        .map(format_component_ref_part)
        .collect::<Vec<_>>();
    let path = prefix.to_component_path().join_part_slice(&suffix);
    ctx.resolve_alias_once_path(&path).as_str().to_owned()
}

/// Collect VCG data from a Connections.* function call.
pub(super) fn collect_vcg_from_function_call(
    ctx: &Context,
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    call_span: rumoca_core::Span,
    prefix: &ast::QualifiedName,
    data: &mut VcgPreScanData,
) -> Result<(), FlattenError> {
    let Some((parent, func)) = get_connections_func(comp) else {
        return Ok(());
    };
    if parent != "Connections" {
        return Ok(());
    }

    match func {
        "root" => {
            if let Some(ast::Expression::ComponentReference(cr)) = args.first() {
                data.definite_roots.insert(node_name(ctx, prefix, cr));
            }
        }
        "branch" => extract_branch(ctx, args, prefix, call_span, data),
        "potentialRoot" => extract_potential_root(ctx, args, prefix, call_span, data)?,
        _ => {}
    }
    Ok(())
}

/// Extract a branch edge from Connections.branch(a, b) arguments.
fn extract_branch(
    ctx: &Context,
    args: &[ast::Expression],
    prefix: &ast::QualifiedName,
    span: rumoca_core::Span,
    data: &mut VcgPreScanData,
) {
    if args.len() >= 2
        && let ast::Expression::ComponentReference(cr_a) = &args[0]
        && let ast::Expression::ComponentReference(cr_b) = &args[1]
    {
        let a = node_name(ctx, prefix, cr_a);
        let b = node_name(ctx, prefix, cr_b);
        data.branches.push((a, b));
        data.branch_spans.push(span);
    }
}

/// Extract a potential root from Connections.potentialRoot(a, priority) arguments.
fn extract_potential_root(
    ctx: &Context,
    args: &[ast::Expression],
    prefix: &ast::QualifiedName,
    span: rumoca_core::Span,
    data: &mut VcgPreScanData,
) -> Result<(), FlattenError> {
    if let Some(ast::Expression::ComponentReference(cr)) = args.first() {
        let priority = extract_potential_root_priority(args, span)?;
        let path = node_name(ctx, prefix, cr);
        data.potential_roots.push((path, priority));
    }
    Ok(())
}
