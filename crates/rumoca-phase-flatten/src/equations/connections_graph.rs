//! VCG extraction and side-effect function classification for equation flattening.

use super::{FlattenedEquations, build_qualified_name};
use crate::FlattenError;
use crate::connections_builtin::extract_potential_root_priority;
use rumoca_ir_ast as ast;

/// Extract VCG data from a Connections.* function call equation.
///
/// Handles `Connections.root(a)`, `Connections.branch(a, b)`, and
/// `Connections.potentialRoot(a, priority)` (MLS §9.4).
pub(super) fn extract_vcg_data_from_function_call(
    intrinsics: ast::PredefinedIntrinsicIds,
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    prefix: &ast::QualifiedName,
) -> Result<FlattenedEquations, FlattenError> {
    let mut result = FlattenedEquations::default();
    if intrinsics.graph_operator(comp.target_def_id()) == Some("root")
        && let Some(ref_arg) = args.first()
        && let ast::Expression::ComponentReference(cr) = ref_arg
    {
        result.definite_roots.push(build_qualified_name(prefix, cr));
    }
    if intrinsics.graph_operator(comp.target_def_id()) == Some("branch")
        && args.len() >= 2
        && let ast::Expression::ComponentReference(cr_a) = &args[0]
        && let ast::Expression::ComponentReference(cr_b) = &args[1]
    {
        let path_a = build_qualified_name(prefix, cr_a);
        let path_b = build_qualified_name(prefix, cr_b);
        result.branches.push((path_a, path_b));
    }
    if intrinsics.graph_operator(comp.target_def_id()) == Some("potentialRoot")
        && let Some(ref_arg) = args.first()
        && let ast::Expression::ComponentReference(cr) = ref_arg
    {
        let priority = extract_potential_root_priority(args, comp.span)?;
        result
            .potential_roots
            .push((build_qualified_name(prefix, cr), priority));
    }
    Ok(result)
}

/// Remember the first dropped standalone call to this callee for diagnostics.
pub(super) fn record_ignored_call_equation(ctx: &crate::Context, comp: &ast::ComponentReference) {
    if super::is_assert_function_call(ctx, comp)
        || ctx
            .predefined_intrinsics
            .graph_operator(comp.target_def_id())
            .is_some()
    {
        return;
    }
    let function = comp.to_string();
    let key = comp.target_def_id().ok_or_else(|| function.clone());
    ctx.ignored_call_equations
        .borrow_mut()
        .entry(key)
        .or_insert(rumoca_ir_flat::IgnoredCallEquation {
            function,
            span: comp.span,
        });
}

/// Check if a function call is side-effect-only (doesn't contribute equations).
///
/// MLS §8.3.5 explicitly allows these in when-equations:
/// - assert() - runtime condition checking
/// - terminate() - simulation termination
///
/// Additionally, I/O functions like print() and Streams functions are side-effects:
/// - print() - console output
/// - Modelica.Utilities.Streams.* - file I/O
///
/// Connection graph functions (MLS §9.4) establish structure but don't contribute equations:
/// - Connections.branch() - creates a required edge in the virtual connection graph
/// - Connections.root() - defines a definite root node
/// - Connections.potentialRoot() - defines a potential root with priority
pub(super) fn is_side_effect_only_function(
    intrinsics: ast::PredefinedIntrinsicIds,
    comp: &ast::ComponentReference,
) -> bool {
    // Get the last part of the component reference (the actual function name).
    let func_name = comp
        .parts
        .last()
        .map(|p| p.ident.text.as_ref())
        .unwrap_or("");

    // Check for specific side-effect-only functions.
    matches!(
        func_name,
        "assert" | "terminate" | "print" | "close" | "readLine" | "error"
    ) || is_streams_utility_function(comp)
        || intrinsics.graph_operator(comp.target_def_id()).is_some()
}

/// Check if a function is from Modelica.Utilities.Streams (file I/O).
fn is_streams_utility_function(comp: &ast::ComponentReference) -> bool {
    // Check if the path contains "Streams" as a component.
    comp.parts
        .iter()
        .any(|p| p.ident.text.as_ref() == "Streams")
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_ir_ast as ast;
    use std::sync::Arc;

    fn cref(path: &str) -> ast::ComponentReference {
        ast::ComponentReference {
            local: false,
            parts: crate::path_utils::segments(path)
                .into_iter()
                .enumerate()
                .map(|(index, part)| ast::ComponentRefPart {
                    ident: rumoca_core::Token {
                        text: Arc::from(part),
                        location: rumoca_core::Location::default(),
                        token_number: 0,
                        token_type: 0,
                    },
                    subs: None,
                    def_id: Some(rumoca_core::DefId::new(u64::from(16_001 + index as u32))),
                })
                .collect(),
            span: rumoca_core::Span::DUMMY,
            qualified_display_name: None,
        }
    }

    fn cref_expr(path: &str) -> ast::Expression {
        ast::Expression::ComponentReference(cref(path))
    }

    fn uint_expr(value: i64) -> ast::Expression {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedInteger,
            token: rumoca_core::Token {
                text: Arc::from(value.to_string()),
                location: rumoca_core::Location::default(),
                token_number: 0,
                token_type: 0,
            },
            span: rumoca_core::Span::DUMMY,
        }
    }

    fn graph_intrinsics(name: &str) -> ast::PredefinedIntrinsicIds {
        crate::test_support::predefined_intrinsic(name, cref(name).target_def_id().unwrap())
    }

    #[test]
    fn test_is_side_effect_only_function_handles_connections_streams_and_print() {
        assert!(is_side_effect_only_function(
            graph_intrinsics("Connections.root"),
            &cref("Connections.root")
        ));
        assert!(is_side_effect_only_function(
            ast::PredefinedIntrinsicIds::default(),
            &cref("Modelica.Utilities.Streams.print")
        ));
        assert!(is_side_effect_only_function(
            ast::PredefinedIntrinsicIds::default(),
            &cref("print")
        ));
        assert!(!is_side_effect_only_function(
            ast::PredefinedIntrinsicIds::default(),
            &cref("sin")
        ));
    }

    #[test]
    fn test_extract_vcg_data_from_connections_calls() {
        let prefix = ast::QualifiedName::new();

        let root = extract_vcg_data_from_function_call(
            graph_intrinsics("Connections.root"),
            &cref("Connections.root"),
            &[cref_expr("a.p")],
            &prefix,
        )
        .unwrap();
        assert_eq!(root.definite_roots, vec!["a.p".to_string()]);

        let branch = extract_vcg_data_from_function_call(
            graph_intrinsics("Connections.branch"),
            &cref("Connections.branch"),
            &[cref_expr("a.p"), cref_expr("b.n")],
            &prefix,
        )
        .unwrap();
        assert_eq!(
            branch.branches,
            vec![("a.p".to_string(), "b.n".to_string())]
        );

        let potential = extract_vcg_data_from_function_call(
            graph_intrinsics("Connections.potentialRoot"),
            &cref("Connections.potentialRoot"),
            &[cref_expr("a.p"), uint_expr(7)],
            &prefix,
        )
        .unwrap();
        assert_eq!(potential.potential_roots, vec![("a.p".to_string(), 7)]);
    }

    #[test]
    fn test_extract_vcg_data_default_priority_is_zero() {
        let prefix = ast::QualifiedName::new();
        let potential = extract_vcg_data_from_function_call(
            graph_intrinsics("Connections.potentialRoot"),
            &cref("Connections.potentialRoot"),
            &[cref_expr("a.p")],
            &prefix,
        )
        .unwrap();
        assert_eq!(potential.potential_roots, vec![("a.p".to_string(), 0)]);
    }
}
