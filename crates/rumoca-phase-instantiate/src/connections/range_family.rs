//! Range and slice connects as one compact connection family (MLS §9.1):
//! `connect(a, b[i:j])` is the element-by-element connect of the arrays its
//! endpoints name, kept as one structured family over generated indices.
//! An endpoint written without a range takes the indices on the parts that
//! are declared as arrays, read through the caller's declared-rank lookup.

use super::*;
use crate::IndexMap;

#[derive(Clone, Copy)]
pub(super) struct CompactConnectionRange {
    part_index: usize,
    subscript_index: usize,
    dimension: usize,
    start: i64,
    step: i64,
    count: usize,
}

pub(super) fn try_compact_range_subscript_connection(
    lhs: &ast::ComponentReference,
    rhs: &ast::ComponentReference,
    prefix: &ast::QualifiedName,
    context: &ConnectionEval<'_>,
    span: Span,
) -> InstantiateResult<Option<ast::InstanceConnection>> {
    let int_params = &context.integers;
    let lhs_ranges = compact_connection_ranges(lhs, int_params, prefix).ok_or_else(|| {
        Box::new(InstantiateError::structural_param_error(
            "connection range".to_string(),
            "cannot evaluate connection range subscript".to_string(),
            span,
        ))
    })?;
    let rhs_ranges = compact_connection_ranges(rhs, int_params, prefix).ok_or_else(|| {
        Box::new(InstantiateError::structural_param_error(
            "connection range".to_string(),
            "cannot evaluate connection range subscript".to_string(),
            span,
        ))
    })?;
    if lhs_ranges.is_empty() && rhs_ranges.is_empty() {
        return Ok(None);
    }
    if !lhs_ranges.is_empty()
        && !rhs_ranges.is_empty()
        && !connection_range_shapes_match(&lhs_ranges, &rhs_ranges)
    {
        return Err(Box::new(InstantiateError::array_dim_mismatch(
            "connect".to_string(),
            connection_range_shape(&lhs_ranges),
            connection_range_shape(&rhs_ranges),
            span,
        )));
    }
    let shape = if lhs_ranges.is_empty() {
        connection_range_counts(&rhs_ranges)
    } else {
        connection_range_counts(&lhs_ranges)
    };
    let domain = rumoca_core::StructuredIndexDomain {
        binders: connection_range_binders(&shape, span)?,
    };
    let a_template =
        range_connection_endpoint_template(lhs, prefix, context, &lhs_ranges, shape.len())?;
    let b_template =
        range_connection_endpoint_template(rhs, prefix, context, &rhs_ranges, shape.len())?;
    let family = ast::InstanceConnectionFamily {
        domain,
        a: a_template,
        b: b_template,
    };
    let first = vec![1; shape.len()];
    let a = rumoca_eval_ast::connection::evaluate_connection_endpoint(&family.a, &first).map_err(
        |reason| {
            Box::new(InstantiateError::structural_param_error(
                "connection range".to_string(),
                reason,
                span,
            ))
        },
    )?;
    let b = rumoca_eval_ast::connection::evaluate_connection_endpoint(&family.b, &first).map_err(
        |reason| {
            Box::new(InstantiateError::structural_param_error(
                "connection range".to_string(),
                reason,
                span,
            ))
        },
    )?;
    Ok(Some(ast::InstanceConnection {
        a,
        b,
        connector_type: None,
        span,
        scope: prefix.to_flat_string(),
        family: Some(family),
    }))
}

fn connection_range_counts(ranges: &[CompactConnectionRange]) -> Vec<usize> {
    ranges.iter().map(|range| range.count).collect()
}

fn connection_range_shape(ranges: &[CompactConnectionRange]) -> String {
    format!("{:?}", connection_range_counts(ranges))
}

fn connection_range_shapes_match(
    lhs: &[CompactConnectionRange],
    rhs: &[CompactConnectionRange],
) -> bool {
    lhs.len() == rhs.len() && lhs.iter().zip(rhs).all(|(lhs, rhs)| lhs.count == rhs.count)
}

fn connection_range_binders(
    shape: &[usize],
    span: Span,
) -> InstantiateResult<Vec<rumoca_core::StructuredIndexBinder>> {
    shape
        .iter()
        .copied()
        .enumerate()
        .map(|(dimension, count)| {
            Ok(rumoca_core::StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: dimension,
                display_name: format!("__connection_index_{}", dimension + 1),
                lower: 1,
                upper: i64::try_from(count).map_err(|_| {
                    Box::new(InstantiateError::array_dim_mismatch(
                        "connect".to_string(),
                        "range extent within i64".to_string(),
                        count.to_string(),
                        span,
                    ))
                })?,
                step: 1,
            })
        })
        .collect()
}

fn compact_connection_ranges(
    reference: &ast::ComponentReference,
    int_params: &rustc_hash::FxHashMap<String, i64>,
    prefix: &ast::QualifiedName,
) -> Option<Vec<CompactConnectionRange>> {
    let mut found = Vec::new();
    for (part_index, part) in reference.parts.iter().enumerate() {
        for (subscript_index, subscript) in part.subs.as_deref().unwrap_or(&[]).iter().enumerate() {
            let ast::Subscript::Expression(ast::Expression::Range {
                start, step, end, ..
            }) = subscript
            else {
                continue;
            };
            let start = expr_to_i64_with_params(start, int_params, prefix)?;
            let end = expr_to_i64_with_params(end, int_params, prefix)?;
            let step = match step {
                Some(step) => expr_to_i64_with_params(step, int_params, prefix)?,
                None => 1,
            };
            let domain = rumoca_core::StructuredIndexDomain {
                binders: vec![rumoca_core::StructuredIndexBinder {
                    provenance: rumoca_core::IndexBinderProvenance::Generated,
                    id: 0,
                    display_name: "__connection_range".to_string(),
                    lower: start,
                    upper: end,
                    step,
                }],
            };
            let count = domain.scalar_count().ok()?;
            found.push(CompactConnectionRange {
                part_index,
                subscript_index,
                dimension: found.len(),
                start,
                step,
                count,
            });
        }
    }
    Some(found)
}

pub(super) fn range_connection_endpoint_template(
    reference: &ast::ComponentReference,
    prefix: &ast::QualifiedName,
    context: &ConnectionEval<'_>,
    ranges: &[CompactConnectionRange],
    rank: usize,
) -> InstantiateResult<ast::InstanceConnectionEndpoint> {
    let int_params = &context.integers;
    let mut parts = prefix
        .parts
        .iter()
        .map(|(name, subscripts)| {
            (
                name.clone(),
                subscripts
                    .iter()
                    .map(|value| rumoca_core::AffineForm::constant(*value, rank))
                    .collect(),
            )
        })
        .collect::<Vec<_>>();
    for (part_index, part) in reference.parts.iter().enumerate() {
        let mut subscripts = Vec::new();
        for (subscript_index, subscript) in part.subs.as_deref().unwrap_or(&[]).iter().enumerate() {
            if let Some(range) = ranges.iter().copied().find(|range| {
                range.part_index == part_index && range.subscript_index == subscript_index
            }) {
                subscripts.push(connection_range_affine_form(range, rank, reference.span)?);
                continue;
            }
            let ast::Subscript::Expression(expression) = subscript else {
                return Err(Box::new(InstantiateError::structural_param_error(
                    "connection subscript".to_string(),
                    "non-expression subscript in range connection".to_string(),
                    reference.span,
                )));
            };
            let value =
                expr_to_i64_with_params(expression, int_params, prefix).ok_or_else(|| {
                    Box::new(InstantiateError::structural_param_error(
                        "connection subscript".to_string(),
                        format!("cannot evaluate connection subscript `{expression}`"),
                        reference.span,
                    ))
                })?;
            subscripts.push(rumoca_core::AffineForm::constant(value, rank));
        }
        parts.push((part.ident.text.to_string(), subscripts));
    }
    if ranges.is_empty() {
        // MLS §9.1: an endpoint without a range is the whole array it names,
        // and its elements are taken in order. Its indices belong to the
        // parts declared as arrays and written without subscripts
        // (`drones.rendered` for `Entity drones[2]` is `drones[i].rendered`),
        // not to its last part.
        let reference_parts = reference.parts.len();
        let own = parts.len() - reference_parts;
        let mut next = 0;
        let mut unresolved = false;
        for index in 0..reference_parts {
            if next == rank || reference.parts[index].subs.is_some() {
                continue;
            }
            let names: Vec<&str> = reference.parts[..=index]
                .iter()
                .map(|part| &*part.ident.text)
                .collect();
            let Some(declared) = (context.rank)(&names) else {
                unresolved = true;
                continue;
            };
            let declared = declared.min(rank - next);
            let subscripts = &mut parts[own + index].1;
            for dimension in next..next + declared {
                subscripts.push(rumoca_core::AffineForm::unit_binder(dimension, rank));
            }
            next += declared;
        }
        if next == rank {
            return Ok(ast::InstanceConnectionEndpoint { parts });
        }
        // Some indices were placed by declaration and a part's rank could not
        // be told: placing the rest on the last part would be a guess.
        if next > 0 && unresolved {
            return Err(Box::new(InstantiateError::structural_param_error(
                "connection range".to_string(),
                format!(
                    "cannot tell which parts of `{reference}` carry the {rank} index(es) of the range it is connected to"
                ),
                reference.span,
            )));
        }
        let Some((_, subscripts)) = parts.last_mut() else {
            return Err(Box::new(InstantiateError::array_dim_mismatch(
                "connect".to_string(),
                "non-empty endpoint".to_string(),
                "empty endpoint".to_string(),
                reference.span,
            )));
        };
        for dimension in next..rank {
            subscripts.push(rumoca_core::AffineForm::unit_binder(dimension, rank));
        }
    }
    Ok(ast::InstanceConnectionEndpoint { parts })
}

fn connection_range_affine_form(
    range: CompactConnectionRange,
    rank: usize,
    span: Span,
) -> InstantiateResult<rumoca_core::AffineForm> {
    let constant = range.start.checked_sub(range.step).ok_or_else(|| {
        Box::new(InstantiateError::array_dim_mismatch(
            "connect".to_string(),
            "affine range within i64".to_string(),
            format!("{}:{}", range.start, range.step),
            span,
        ))
    })?;
    let mut coeffs = vec![0; rank];
    let Some(coefficient) = coeffs.get_mut(range.dimension) else {
        return Err(Box::new(InstantiateError::array_dim_mismatch(
            "connect".to_string(),
            "range dimension within endpoint rank".to_string(),
            range.dimension.to_string(),
            span,
        )));
    };
    *coefficient = range.step;
    Ok(rumoca_core::AffineForm { constant, coeffs })
}

/// The number of array dimensions declared on the component `names` reaches
/// from `components` (a class's effective components), following each part
/// into its type. None when a part does not resolve.
pub(crate) fn declared_component_rank(
    tree: &ast::ClassTree,
    components: &IndexMap<String, ast::Component>,
    names: &[&str],
) -> Option<usize> {
    let (last, path) = names.split_last()?;
    let mut nested: Option<IndexMap<String, ast::Component>> = None;
    for name in path {
        let type_def_id = nested
            .as_ref()
            .unwrap_or(components)
            .get(*name)?
            .type_def_id?;
        let class = tree.get_class_by_def_id(type_def_id)?;
        nested = Some(crate::inheritance::get_effective_components(tree, class).ok()?);
    }
    let component = nested.as_ref().unwrap_or(components).get(*last)?;
    // Its own subscripts, plus those its type carries (`type Vec = Real[3]`,
    // or an array connector alias).
    let own = component.shape_expr.len().max(component.shape.len());
    let alias = crate::dims::collect_type_alias_subscripts(
        tree,
        component
            .type_def_id
            .and_then(|def_id| tree.get_class_by_def_id(def_id)),
    )
    .len();
    Some(own + alias)
}
