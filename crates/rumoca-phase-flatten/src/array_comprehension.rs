//! Array-comprehension and component-array-dimension expansion helpers (MLS §10.4/§10.5).

use crate::equations::{IndexSubstitution, expand_range_indices, substitute_index_in_expression};
use crate::pipeline::{
    ComponentOverrideMap, ImportCaches, OverlayScopeIndex, variable_import_context_for_instance,
};
use crate::qualify::{ImportMap, QualifyOptions, qualify_expression_with_imports};
use crate::{Context, FlattenError, ast_lower, variables};
use rumoca_eval_flat::phase_constant::{
    infer_array_dimensions, infer_array_dimensions_full_with_functions,
};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

/// Extract array dimensions from overlay components for connector arrays.
///
/// This enables equation expansion for vectorized equations like:
/// `v = plug_p.pin.v - plug_n.pin.v` where `plug_p.pin` is an array of connectors.
///
/// The flat model stores individual scalar variables like `plug_p.pin[1].v`,
/// but we need the dimension of `plug_p.pin` (size 3) to expand the equation.
pub(crate) fn extract_component_array_dimensions(
    ctx: &mut Context,
    overlay: &ast::InstanceOverlay,
) {
    for (_def_id, instance_data) in &overlay.components {
        // Only process components with non-empty dimensions.
        if instance_data.dims.is_empty() {
            continue;
        }

        let name = instance_data.qualified_name.to_flat_string();

        // Don't overwrite existing dimensions (might be more accurate from flat model).
        if ctx.values.dimensions().contains_key(&name) {
            continue;
        }

        ctx.values
            .dimensions_mut()
            .insert(name, instance_data.dims.clone());
    }

    // Also include array parent dimensions from expanded array components.
    // When plug_p.pin[3] is expanded to plug_p.pin[1], plug_p.pin[2], plug_p.pin[3],
    // the parent path "plug_p.pin" is registered with dimensions [3] for use
    // in array equation expansion (MLS §10.5).
    for (name, dims) in &overlay.array_parent_dims {
        if !ctx.values.dimensions().contains_key(name.as_str()) {
            ctx.values
                .dimensions_mut()
                .insert(name.to_flat_string(), dims.clone());
        }
    }
}

pub(crate) fn has_expandable_array_comprehension_bindings(overlay: &ast::InstanceOverlay) -> bool {
    overlay.components.values().any(|instance_data| {
        matches!(
            instance_data.binding,
            Some(ast::Expression::ArrayComprehension { filter: None, .. })
        )
    })
}

/// Reconcile array-comprehension bindings once parameter context is available.
///
/// Policy:
/// 1. Keep structural `Expression::ArrayComprehension` when dimensions can be
///    inferred without scalar expansion.
/// 2. Fall back to eager expansion only when structural inference is insufficient.
///
/// MLS §10.4.1: Array comprehensions with parameter-dependent ranges.
pub(crate) fn expand_array_comprehension_bindings(
    ctx: &mut Context,
    flat: &mut flat::Model,
    scope_index: &OverlayScopeIndex<'_>,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    component_override_map: &ComponentOverrideMap,
) -> Result<bool, FlattenError> {
    let overlay = scope_index.overlay();
    ctx.call_results.clone_from(&flat.call_results);
    let mut import_cache = ImportCaches::default();
    let mut changed_binding = false;

    for (_def_id, instance_data) in &overlay.components {
        let Some(binding) = &instance_data.binding else {
            continue;
        };
        let ast::Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            span,
        } = binding
        else {
            continue;
        };

        if filter.is_some() {
            continue;
        }

        let var_name = rumoca_core::VarName::new(instance_data.qualified_name.to_flat_string());
        let prefix = if instance_data.binding_from_modification {
            variables::modification_binding_prefix_pub(instance_data, tree, scope_index)?
        } else {
            variables::parent_prefix_pub(&instance_data.qualified_name)
        };
        let imports = variable_import_context_for_instance(
            instance_data,
            tree,
            class_index,
            &mut import_cache,
            scope_index,
            component_override_map,
        )?;
        let binding_imports = if instance_data.binding_from_modification {
            &imports.binding
        } else {
            &imports.declaration
        };

        let Some(flat_var) = flat.variables.get_mut(&var_name) else {
            continue;
        };

        // Preserve structured comprehensions when dimensions are inferable from
        // symbolic ranges/body shape; avoid eager scalar expansion.
        if let Some(binding) = &flat_var.binding
            && let Some(inferred_dims) = infer_array_dimensions_full_with_functions(
                binding,
                &ctx.param_eval_context(Some(var_name.as_str())),
            )
        {
            complete_unknown_extents(&mut flat_var.dims, &inferred_dims);
            ctx.values
                .dimensions_mut()
                .insert(var_name.to_string(), flat_var.dims.clone());
            continue;
        }

        let Some(index_ranges) = try_expand_index_ranges(ctx, indices, &prefix)? else {
            continue;
        };

        let expanded_elements = expand_comprehension(expr, &index_ranges);
        if expanded_elements.is_empty() {
            continue;
        }

        let expanded_array = ast::Expression::Array {
            elements: expanded_elements,
            kind: rumoca_core::ArrayConstructor::Array,
            span: *span,
        };

        let mut flat_binding = lower_expanded_comprehension_binding(
            &expanded_array,
            &prefix,
            binding_imports,
            class_index.predefined().intrinsics(),
        )?;
        // The expansion is lowered from source after outer references in the
        // bindings were redirected, so an `outer` element it names (passed to
        // a function inside the comprehension, say) is redirected here.
        crate::outer_refs::redirect_outer_binding(
            &mut flat_binding,
            &overlay.outer_prefix_to_inner,
        );

        flat_var.binding = Some(flat_binding.clone());
        changed_binding = true;

        if let Some(inferred_dims) = infer_array_dimensions(&flat_binding) {
            complete_unknown_extents(&mut flat_var.dims, &inferred_dims);
            ctx.values
                .dimensions_mut()
                .insert(var_name.to_string(), flat_var.dims.clone());
            #[cfg(feature = "tracing")]
            tracing::debug!(
                var = %var_name,
                dims = ?flat_var.dims,
                "expanded array comprehension and inferred dimensions"
            );
        }
    }
    Ok(changed_binding)
}

fn complete_unknown_extents(declared: &mut [i64], inferred: &[i64]) {
    if declared.len() != inferred.len() {
        return;
    }
    for (declared, inferred) in declared.iter_mut().zip(inferred) {
        if *declared < 0 {
            *declared = *inferred;
        }
    }
}

/// Try to evaluate all index ranges for a comprehension. Returns None if any range
/// cannot be expanded or there are no indices.
type ExpandedIndexRanges<'a> = Vec<(IndexSubstitution<'a>, Vec<i64>)>;

fn try_expand_index_ranges<'a>(
    ctx: &Context,
    indices: &'a [ast::ForIndex],
    prefix: &ast::QualifiedName,
) -> Result<Option<ExpandedIndexRanges<'a>>, FlattenError> {
    if indices.is_empty() {
        return Ok(None);
    }

    let mut ranges = Vec::new();
    for idx in indices.iter().rev() {
        let idx_name = IndexSubstitution::from_index(idx)?;
        let values = expand_range_indices(ctx, &idx.range, prefix, idx.range.span())?;
        ranges.push((idx_name, values));
    }
    Ok(Some(ranges))
}

/// Expand an array comprehension expression by substituting all index combinations.
fn expand_comprehension(
    expr: &ast::Expression,
    index_ranges: &[(IndexSubstitution<'_>, Vec<i64>)],
) -> Vec<ast::Expression> {
    if index_ranges.is_empty() {
        return vec![expr.clone()];
    }

    // For single index, just iterate.
    if index_ranges.len() == 1 {
        let (idx_name, values) = &index_ranges[0];
        return values
            .iter()
            .map(|&val| substitute_index_in_expression(expr, *idx_name, val))
            .collect();
    }

    // For multiple indices, recursively expand.
    let (first_name, first_values) = &index_ranges[0];
    let remaining = &index_ranges[1..];

    let mut result = Vec::new();
    for &val in first_values {
        let substituted = substitute_index_in_expression(expr, *first_name, val);
        let inner = expand_comprehension(&substituted, remaining);
        // Each iterator contributes one array axis (MLS §10.4.1.2).
        result.push(ast::Expression::Array {
            elements: inner,
            kind: rumoca_core::ArrayConstructor::Array,
            span: expr.span(),
        });
    }
    result
}

fn lower_expanded_comprehension_binding(
    expanded_array: &ast::Expression,
    prefix: &ast::QualifiedName,
    imports: &ImportMap,
    predefined_intrinsics: ast::PredefinedIntrinsicIds,
) -> Result<rumoca_core::Expression, FlattenError> {
    let opts = QualifyOptions::default();
    let qualified = qualify_expression_with_imports(expanded_array, prefix, opts, imports);
    ast_lower::expression_from_ast_with_intrinsics(&qualified, predefined_intrinsics)
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{Location, Token};
    use rumoca_ir_ast::{ComponentRefPart, ComponentReference, TerminalType};
    use std::sync::Arc;

    fn test_span() -> rumoca_core::Span {
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("array_comprehension_test.mo"),
            1,
            2,
        )
    }

    fn cref(name: &str) -> ast::Expression {
        let mut parts = Vec::new();
        for (index, seg) in crate::path_utils::segments(name).into_iter().enumerate() {
            parts.push(ComponentRefPart {
                ident: Token {
                    text: Arc::from(seg),
                    location: Location::default(),
                    token_number: 0,
                    token_type: 0,
                },
                subs: None,
                def_id: Some(rumoca_core::DefId::new(u64::from(10_001 + index as u32))),
            });
        }
        ast::Expression::ComponentReference(ComponentReference {
            local: false,
            parts,
            span: test_span(),
            qualified_display_name: None,
        })
    }

    fn int_lit(value: i64) -> ast::Expression {
        ast::Expression::Terminal {
            terminal_type: TerminalType::UnsignedInteger,
            token: Token {
                text: Arc::from(value.to_string()),
                location: Location::default(),
                token_number: 0,
                token_type: 0,
            },
            span: test_span(),
        }
    }

    #[test]
    fn test_expand_comprehension_single_index_substitutes_all_values() {
        let mut expr = cref("i");
        if let ast::Expression::ComponentReference(reference) = &mut expr {
            reference.set_target_def_id(None);
        }
        let expanded =
            expand_comprehension(&expr, &[(IndexSubstitution::Generated("i"), vec![1, 2, 3])]);
        assert_eq!(expanded.len(), 3);
        assert_eq!(expanded[0], int_lit(1));
        assert_eq!(expanded[1], int_lit(2));
        assert_eq!(expanded[2], int_lit(3));
    }

    #[test]
    fn test_expand_comprehension_multiple_indices_cartesian_product() {
        let expr = ast::Expression::Array {
            elements: ["i", "j"]
                .into_iter()
                .map(|name| {
                    let mut expression = cref(name);
                    if let ast::Expression::ComponentReference(reference) = &mut expression {
                        reference.set_target_def_id(None);
                    }
                    expression
                })
                .collect(),
            kind: rumoca_core::ArrayConstructor::Array,
            span: test_span(),
        };
        let expanded = expand_comprehension(
            &expr,
            &[
                (IndexSubstitution::Generated("i"), vec![1, 2]),
                (IndexSubstitution::Generated("j"), vec![10, 20]),
            ],
        );
        assert_eq!(expanded.len(), 2);
        for (row, i) in expanded.iter().zip([1, 2]) {
            let elements = array_elements(row, "row");
            assert_eq!(elements.len(), 2);
            for (item, j) in elements.iter().zip([10, 20]) {
                assert_eq!(array_elements(item, "element"), [int_lit(i), int_lit(j)]);
            }
        }
    }

    fn array_elements<'a>(expression: &'a ast::Expression, axis: &str) -> &'a [ast::Expression] {
        let ast::Expression::Array { elements, .. } = expression else {
            panic!("missing {axis} axis")
        };
        elements
    }

    #[test]
    fn test_expand_comprehension_empty_ranges_returns_original_expression() {
        let expr = int_lit(42);
        let expanded = expand_comprehension(&expr, &[]);
        assert_eq!(expanded, vec![expr]);
    }

    #[test]
    fn test_lower_expanded_comprehension_preserves_imported_constant_aliases() {
        let expanded_array = ast::Expression::Array {
            elements: vec![cref("pi")],
            kind: rumoca_core::ArrayConstructor::Array,
            span: test_span(),
        };
        let prefix = ast::QualifiedName::from_dotted("machine.spacePhasorS");
        let mut imports = ImportMap::default();
        imports.insert("pi".to_string(), "Modelica.Constants.pi".to_string());
        let lowered = lower_expanded_comprehension_binding(
            &expanded_array,
            &prefix,
            &imports,
            ast::PredefinedIntrinsicIds::default(),
        )
        .unwrap();

        let rumoca_core::Expression::Array { elements, .. } = lowered else {
            panic!("expected lowered array");
        };
        let rumoca_core::Expression::VarRef { name, .. } = &elements[0] else {
            panic!("expected imported constant var ref");
        };
        assert_eq!(name.as_str(), "Modelica.Constants.pi");
    }
    #[test]
    fn comprehension_shape_completion_retains_every_known_axis() {
        let mut declared = [3, -1];
        complete_unknown_extents(&mut declared, &[2, 3]);
        assert_eq!(declared, [3, 3]);
        let mut rank = [3];
        complete_unknown_extents(&mut rank, &[2, 3]);
        assert_eq!(rank, [3]);
    }

    #[test]
    fn generated_comprehension_expansion_cannot_capture_resolved_source_name() {
        let expression = cref("i");
        let expanded =
            expand_comprehension(&expression, &[(IndexSubstitution::Generated("i"), vec![1])]);
        assert_eq!(expanded, vec![expression]);
    }
}
