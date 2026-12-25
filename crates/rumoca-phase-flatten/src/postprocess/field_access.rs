use super::*;
use indexmap::{IndexMap, IndexSet};
use std::collections::{HashMap, HashSet};

type ConstructorFieldGroupKey = (rumoca_core::VarName, String);

/// Make implicit array-of-record member projection explicit.
///
/// Instantiation projects a record binding such as `target = records` onto
/// primitive fields as `target.field = records.field`. When `records` is an
/// expanded component array, Flat owns only `records[1].field`, ... rather
/// than an aggregate `records.field` variable. Preserve the symbolic array
/// operation by spelling the binding as `records[:].field`; structural
/// scalarization can then select the corresponding record element.
pub(crate) fn normalize_record_array_field_access_bindings(flat: &mut flat::Model) {
    let record_array_ranks = collect_record_array_ranks(flat);
    if record_array_ranks.is_empty() {
        return;
    }
    let all_names: HashSet<rumoca_core::VarName> = flat.variables.keys().cloned().collect();

    for var in flat.variables.values_mut() {
        let Some(binding) = var.binding.as_mut() else {
            continue;
        };
        if field_access_target_name(binding).is_some_and(|target| all_names.contains(&target)) {
            continue;
        }
        insert_record_array_full_slice(binding, &record_array_ranks);
    }
}

fn collect_record_array_ranks(flat: &flat::Model) -> HashMap<rumoca_core::DefId, usize> {
    let mut ranks: HashMap<rumoca_core::DefId, usize> = HashMap::new();
    for record in flat.record_instances.values() {
        let rank = record
            .component_ref
            .parts()
            .last()
            .map(|part| part.subs.len())
            .unwrap_or(0);
        if rank == 0 {
            continue;
        }
        let def_id = record.component_ref.target_def_id();
        ranks
            .entry(def_id)
            .and_modify(|known| *known = (*known).max(rank))
            .or_insert(rank);
    }
    ranks
}

fn insert_record_array_full_slice(
    expr: &mut rumoca_core::Expression,
    record_array_ranks: &HashMap<rumoca_core::DefId, usize>,
) {
    let rumoca_core::Expression::FieldAccess { base, span, .. } = expr else {
        return;
    };
    insert_record_array_full_slice(base, record_array_ranks);

    let rumoca_core::Expression::VarRef {
        name, subscripts, ..
    } = base.as_ref()
    else {
        return;
    };
    if !subscripts.is_empty()
        || name
            .parts()
            .last()
            .is_some_and(|part| !part.subs.is_empty())
    {
        return;
    }
    let Some(rank) = name
        .target_def_id()
        .and_then(|def_id| record_array_ranks.get(&def_id))
        .copied()
    else {
        return;
    };
    let sliced_base = std::mem::replace(
        base,
        Box::new(rumoca_core::Expression::Empty { span: *span }),
    );
    **base = rumoca_core::Expression::Index {
        base: sliced_base,
        subscripts: (0..rank)
            .map(|_| rumoca_core::Subscript::Colon { span: *span })
            .collect(),
        span: *span,
    };
}

/// Drop FieldAccess bindings whose targets don't exist in the flat model.
/// During modifier propagation, record bindings like `x = someRecord.field` may reference
/// internal component structure that was eliminated during flattening. These dangling
/// FieldAccess bindings would cause incorrect equation generation in todae if kept.
pub(crate) fn drop_invalid_field_access_bindings(flat: &mut flat::Model) {
    let all_names: HashSet<rumoca_core::VarName> = flat.variables.keys().cloned().collect();

    let to_clear: Vec<rumoca_core::VarName> = flat
        .variables
        .iter()
        .filter_map(|(name, var)| {
            let binding = var.binding.as_ref()?;
            let target_name = field_access_target_name(binding)?;
            if all_names.contains(&target_name)
                || !field_access_targets_flat_namespace(binding, &all_names)
            {
                None
            } else {
                Some(name.clone())
            }
        })
        .collect();

    for name in &to_clear {
        if let Some(var) = flat.variables.get_mut(name) {
            var.binding = None;
        }
    }
}

pub(crate) fn resolve_nested_constructor_field_access_bindings(flat: &mut flat::Model) {
    let groups = collect_constructor_field_groups(flat);
    let rewrites = flat
        .variables
        .iter()
        .filter_map(|(name, var)| {
            let binding = var.binding.as_ref()?;
            let access = direct_constructor_field_access(binding, flat)?;
            let prefix = variable_field_prefix(name)?;
            let group = groups.get(&(access.constructor_name.clone(), prefix))?;
            let (outer_field, outer_field_def_id) =
                unique_nested_record_field(flat, access.constructor, group)?;
            Some((
                name.clone(),
                nested_constructor_field_access(binding, outer_field, outer_field_def_id),
            ))
        })
        .collect::<Vec<_>>();

    for (name, binding) in rewrites {
        if let Some(var) = flat.variables.get_mut(&name) {
            var.binding = Some(binding);
        }
    }
}

struct DirectConstructorFieldAccess<'a> {
    constructor_name: rumoca_core::VarName,
    constructor: &'a rumoca_core::Function,
    field: &'a str,
}

fn collect_constructor_field_groups(
    flat: &flat::Model,
) -> IndexMap<ConstructorFieldGroupKey, IndexSet<String>> {
    let mut groups = IndexMap::new();
    for (name, var) in &flat.variables {
        let Some(binding) = var.binding.as_ref() else {
            continue;
        };
        let Some(access) = direct_constructor_field_access(binding, flat) else {
            continue;
        };
        let Some(prefix) = variable_field_prefix(name) else {
            continue;
        };
        groups
            .entry((access.constructor_name, prefix))
            .or_insert_with(IndexSet::new)
            .insert(access.field.to_string());
    }
    groups
}

fn direct_constructor_field_access<'a>(
    expr: &'a rumoca_core::Expression,
    flat: &'a flat::Model,
) -> Option<DirectConstructorFieldAccess<'a>> {
    let rumoca_core::Expression::FieldAccess { base, field, .. } = expr else {
        return None;
    };
    let rumoca_core::Expression::FunctionCall {
        name,
        is_constructor,
        ..
    } = base.as_ref()
    else {
        return None;
    };
    let constructor = flat.functions.get(name.var_name())?;
    if !(*is_constructor || constructor.is_constructor) {
        return None;
    }
    if constructor_has_field(constructor, field) {
        return None;
    }
    Some(DirectConstructorFieldAccess {
        constructor_name: name.var_name().clone(),
        constructor,
        field,
    })
}

fn constructor_has_field(constructor: &rumoca_core::Function, field: &str) -> bool {
    constructor.inputs.iter().any(|param| param.name == field)
        || constructor.outputs.iter().any(|param| param.name == field)
}

fn variable_field_prefix(name: &rumoca_core::VarName) -> Option<String> {
    name.enclosing_scope().map(str::to_string)
}

fn unique_nested_record_field(
    flat: &flat::Model,
    constructor: &rumoca_core::Function,
    selected_fields: &IndexSet<String>,
) -> Option<(String, rumoca_core::DefId)> {
    let mut matches = constructor
        .inputs
        .iter()
        .filter(|param| param.type_class == Some(rumoca_core::ClassType::Record))
        .filter(|param| record_type_contains_fields(flat, &param.type_name, selected_fields));
    let first = matches.next()?;
    if matches.next().is_some() {
        return None;
    }
    Some((first.name.clone(), first.def_id?))
}

fn record_type_contains_fields(
    flat: &flat::Model,
    type_name: &str,
    selected_fields: &IndexSet<String>,
) -> bool {
    let Some(fields) = record_constructor_field_names(flat, type_name) else {
        return false;
    };
    selected_fields
        .iter()
        .all(|field| fields.contains(field.as_str()))
}

fn record_constructor_field_names(flat: &flat::Model, type_name: &str) -> Option<IndexSet<String>> {
    flat.functions
        .iter()
        .find(|(name, function)| {
            function.is_constructor
                && rumoca_core::qualified_type_name_matches(name.as_str(), type_name)
        })
        .map(|(_, function)| {
            function
                .inputs
                .iter()
                .map(|field| field.name.clone())
                .collect()
        })
}

fn nested_constructor_field_access(
    expr: &rumoca_core::Expression,
    outer_field: String,
    outer_field_def_id: rumoca_core::DefId,
) -> rumoca_core::Expression {
    let rumoca_core::Expression::FieldAccess {
        base,
        field,
        field_def_id,
        span,
    } = expr
    else {
        return expr.clone();
    };
    rumoca_core::Expression::FieldAccess {
        base: Box::new(rumoca_core::Expression::FieldAccess {
            base: base.clone(),
            field: outer_field,
            field_def_id: outer_field_def_id,
            span: *span,
        }),
        field: field.clone(),
        field_def_id: *field_def_id,
        span: *span,
    }
}

fn field_access_target_name(expr: &rumoca_core::Expression) -> Option<rumoca_core::VarName> {
    let rumoca_core::Expression::FieldAccess { .. } = expr else {
        return None;
    };
    rendered_component_target(expr).map(rumoca_core::VarName::new)
}

pub(crate) fn rendered_component_target(expr: &rumoca_core::Expression) -> Option<String> {
    match expr {
        rumoca_core::Expression::VarRef {
            name, subscripts, ..
        } => {
            let mut rendered = name.as_str().to_string();
            append_flat_subscripts(&mut rendered, subscripts)?;
            Some(rendered)
        }
        rumoca_core::Expression::Index {
            base, subscripts, ..
        } => {
            let mut rendered = rendered_component_target(base)?;
            append_flat_subscripts(&mut rendered, subscripts)?;
            Some(rendered)
        }
        rumoca_core::Expression::FieldAccess { base, field, .. } => {
            Some(format!("{}.{}", rendered_component_target(base)?, field))
        }
        _ => None,
    }
}

fn field_access_targets_flat_namespace(
    expr: &rumoca_core::Expression,
    all_names: &HashSet<rumoca_core::VarName>,
) -> bool {
    field_access_base_target(expr)
        .into_iter()
        .chain(leftmost_reference_target(expr))
        .any(|target| flat_namespace_contains(all_names, &target))
}

fn field_access_base_target(expr: &rumoca_core::Expression) -> Option<String> {
    let rumoca_core::Expression::FieldAccess { base, .. } = expr else {
        return None;
    };
    rendered_component_target(base)
}

fn leftmost_reference_target(expr: &rumoca_core::Expression) -> Option<String> {
    match expr {
        rumoca_core::Expression::VarRef { name, .. } => Some(name.as_str().to_string()),
        rumoca_core::Expression::Index { base, .. }
        | rumoca_core::Expression::FieldAccess { base, .. } => leftmost_reference_target(base),
        _ => None,
    }
}

fn flat_namespace_contains(all_names: &HashSet<rumoca_core::VarName>, target: &str) -> bool {
    let exact = rumoca_core::VarName::new(target);
    all_names.contains(&exact)
        || all_names.iter().any(|name| {
            let name = name.as_str();
            name.strip_prefix(target)
                .is_some_and(|suffix| suffix.starts_with('.') || suffix.starts_with('['))
        })
}

fn append_flat_subscripts(
    rendered: &mut String,
    subscripts: &[rumoca_core::Subscript],
) -> Option<()> {
    if subscripts.is_empty() {
        return Some(());
    }
    rendered.push('[');
    let mut separator = "";
    for subscript in subscripts {
        rendered.push_str(separator);
        match subscript {
            rumoca_core::Subscript::Index { value, .. } => {
                rendered.push_str(&value.to_string());
            }
            rumoca_core::Subscript::Expr { expr, .. } => {
                let value = constant_integer_bound(expr)?;
                rendered.push_str(&value.to_string());
            }
            rumoca_core::Subscript::Colon { .. } => return None,
        }
        separator = ",";
    }
    rendered.push(']');
    Some(())
}

/// Expand a record-array field projection in equations into its coordinates.
///
/// Record call decomposition turns `f(states)` over an expanded record array
/// into `f(states.p, ...)`. Flat owns only the element coordinates
/// `states[i].p`, so each projection is spelled as the array of those
/// coordinates, exactly as instantiation spells a written `states.p`.
pub(crate) fn expand_record_array_field_projections_in_equations(flat: &mut flat::Model) {
    use rumoca_core::ExpressionRewriter;
    let elements = record_array_elements(flat);
    if elements.is_empty() {
        return;
    }
    let mut expander = RecordArrayProjectionExpander {
        elements: &elements,
    };
    for eq in flat
        .equations
        .iter_mut()
        .chain(flat.initial_equations.iter_mut())
    {
        eq.residual = expander.rewrite_expression(&eq.residual);
    }
    for family in flat
        .structured_equations
        .iter_mut()
        .chain(flat.initial_structured_equations.iter_mut())
    {
        if let Some(template) = family.template.as_mut() {
            for expression in &mut template.body {
                *expression = expander.rewrite_expression(expression);
            }
        }
    }
    for entry in flat.call_results.iter_mut() {
        entry.call = expander.rewrite_expression(&entry.call);
    }
    for variable in flat.variables.values_mut() {
        for slot in [
            &mut variable.binding,
            &mut variable.start,
            &mut variable.min,
            &mut variable.max,
            &mut variable.nominal,
        ] {
            if let Some(expression) = slot.as_mut() {
                *expression = expander.rewrite_expression(expression);
            }
        }
    }
}

/// Element references of each expanded rank-1 record array, keyed by the
/// array's rendered name.
fn record_array_elements(flat: &flat::Model) -> HashMap<String, Vec<rumoca_core::Reference>> {
    let mut elements: HashMap<String, Vec<rumoca_core::Reference>> = HashMap::new();
    for (key, record) in &flat.record_instances {
        let last = record.component_ref.parts().last();
        if last.is_none_or(|part| part.subs.len() != 1) {
            continue;
        }
        let Some(idx) = key.as_str().rfind('[') else {
            continue;
        };
        elements
            .entry(key.as_str()[..idx].to_string())
            .or_default()
            .push(rumoca_core::Reference::with_component_reference(
                key.as_str(),
                record.component_ref.clone(),
            ));
    }
    elements
}

struct RecordArrayProjectionExpander<'a> {
    elements: &'a HashMap<String, Vec<rumoca_core::Reference>>,
}

impl RecordArrayProjectionExpander<'_> {
    /// The record-array name, field, and field identity a node projects.
    fn projection<'e>(
        &self,
        expr: &'e rumoca_core::Expression,
    ) -> Option<(&Vec<rumoca_core::Reference>, &'e str, rumoca_core::DefId)> {
        match expr {
            rumoca_core::Expression::FieldAccess {
                base,
                field,
                field_def_id,
                ..
            } => {
                let rumoca_core::Expression::VarRef {
                    name, subscripts, ..
                } = base.as_ref()
                else {
                    return None;
                };
                if !subscripts.is_empty() {
                    return None;
                }
                Some((self.elements.get(name.as_str())?, field, *field_def_id))
            }
            rumoca_core::Expression::VarRef {
                name, subscripts, ..
            } if subscripts.is_empty() => {
                let part = name.component_ref()?.parts().last()?;
                let prefix = name.as_str().strip_suffix(part.ident.as_str())?;
                let prefix = prefix.strip_suffix('.')?;
                Some((self.elements.get(prefix)?, part.ident.as_str(), part.def_id))
            }
            _ => None,
        }
    }
}

impl rumoca_core::ExpressionRewriter for RecordArrayProjectionExpander<'_> {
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
        let Some((elements, field, field_def_id)) = self.projection(expr) else {
            return self.walk_expression(expr);
        };
        let Some(span) = expr.span() else {
            return self.walk_expression(expr);
        };
        let Ok(provenance) =
            rumoca_core::ProvenanceSpan::new(span, "record array field projection")
        else {
            return self.walk_expression(expr);
        };
        let projected = elements
            .iter()
            .map(|element| {
                element
                    .with_appended_field(field, field_def_id, provenance)
                    .ok()
                    .map(|reference| rumoca_core::Expression::VarRef {
                        name: reference,
                        subscripts: vec![],
                        span,
                    })
            })
            .collect::<Option<Vec<_>>>();
        match projected {
            Some(elements) => rumoca_core::Expression::Array {
                elements,
                kind: rumoca_core::ArrayConstructor::Array,
                span,
            },
            None => self.walk_expression(expr),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn test_span() -> rumoca_core::Span {
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("postprocess_field_access_test.mo"),
            1,
            2,
        )
    }

    fn fixture_def_id(name: &str) -> rumoca_core::DefId {
        let hash = name.bytes().fold(2_166_136_261_u32, |hash, byte| {
            hash.wrapping_mul(16_777_619) ^ u32::from(byte)
        });
        rumoca_core::DefId::new(u64::from(hash.max(1)))
    }

    fn reference(path: &str) -> rumoca_core::Reference {
        let parts = rumoca_core::ComponentPath::from_flat_path(path)
            .parts()
            .iter()
            .map(|ident| rumoca_core::ComponentRefPart {
                ident: ident.clone(),
                span: test_span(),
                subs: Vec::new(),
                def_id: fixture_def_id(ident),
            })
            .collect();
        let component_ref = rumoca_core::ComponentReference::construct(false, test_span(), parts)
            .expect("fixture reference has an exact identity for every part");
        rumoca_core::Reference::from_component_reference(component_ref)
    }

    fn constructor(name: &str, inputs: Vec<rumoca_core::FunctionParam>) -> rumoca_core::Function {
        let mut function = rumoca_core::Function::new(name, test_span());
        function.def_id = Some(fixture_def_id(name));
        function.is_constructor = true;
        for input in inputs {
            function.add_input(input);
        }
        function
    }

    fn record_param(name: &str, type_name: &str) -> rumoca_core::FunctionParam {
        crate::test_support::aggregate_param(name, type_name, Vec::new(), test_span())
            .with_type_class(rumoca_core::ClassType::Record)
            .with_def_id(fixture_def_id(name))
    }

    fn direct_constructor_field(constructor: &str, field: &str) -> rumoca_core::Expression {
        rumoca_core::Expression::FieldAccess {
            base: Box::new(rumoca_core::Expression::FunctionCall {
                name: reference(constructor),
                args: Vec::new(),
                is_constructor: true,
                span: test_span(),
            }),
            field: field.to_string(),
            field_def_id: fixture_def_id(field),
            span: test_span(),
        }
    }

    fn variable(name: &str, binding: rumoca_core::Expression) -> flat::Variable {
        flat::Variable {
            name: rumoca_core::VarName::new(name),
            binding: Some(binding),
            ..flat::Variable::empty_with_span(test_span())
        }
    }

    fn record_component_reference(
        name: &str,
        def_id: rumoca_core::DefId,
        indices: &[i64],
    ) -> rumoca_core::ComponentReference {
        rumoca_core::ComponentReference::construct(
            false,
            test_span(),
            vec![rumoca_core::ComponentRefPart {
                ident: name.to_string(),
                span: test_span(),
                subs: indices
                    .iter()
                    .map(|index| rumoca_core::Subscript::Index {
                        value: *index,
                        span: test_span(),
                    })
                    .collect(),
                def_id,
            }],
        )
        .expect("record fixture carries its declaration identity")
    }

    #[test]
    fn normalizes_expanded_record_array_field_binding_to_full_slice() {
        let mut flat = flat::Model::new();
        let record_def_id = rumoca_core::DefId::new(7);
        let record_type_def_id = rumoca_core::DefId::new(8);
        for index in 1..=2 {
            let component_ref = record_component_reference("records", record_def_id, &[index]);
            flat.record_instances.insert(
                component_ref.to_var_name(),
                flat::RecordInstance {
                    instance_id: rumoca_core::InstanceId::default(),
                    component_ref,
                    source_span: test_span(),
                    effective_type_id: rumoca_core::TypeId::new(9),
                    type_name: "R".to_string(),
                    type_def_id: record_type_def_id,
                    dims: Vec::new(),
                },
            );
        }
        let aggregate_ref = record_component_reference("records", record_def_id, &[]);
        flat.add_variable(
            rumoca_core::VarName::new("target.field"),
            variable(
                "target.field",
                rumoca_core::Expression::FieldAccess {
                    base: Box::new(rumoca_core::Expression::VarRef {
                        name: rumoca_core::Reference::from_component_reference(aggregate_ref),
                        subscripts: Vec::new(),
                        span: test_span(),
                    }),
                    field: "field".to_string(),
                    field_def_id: fixture_def_id("field"),
                    span: test_span(),
                },
            ),
        );

        normalize_record_array_field_access_bindings(&mut flat);
        drop_invalid_field_access_bindings(&mut flat);

        let binding = flat
            .variables
            .get(&rumoca_core::VarName::new("target.field"))
            .and_then(|variable| variable.binding.as_ref())
            .expect("record-array member projection must remain bound");
        let rumoca_core::Expression::FieldAccess { base, .. } = binding else {
            panic!("expected field access binding");
        };
        let rumoca_core::Expression::Index { subscripts, .. } = base.as_ref() else {
            panic!("expected explicit full-slice base");
        };
        assert!(matches!(
            subscripts.as_slice(),
            [rumoca_core::Subscript::Colon { .. }]
        ));
    }

    #[test]
    fn resolves_direct_constructor_fields_through_unique_nested_record() {
        let mut flat = flat::Model::new();
        flat.add_function(constructor(
            "Pkg.Outer",
            vec![record_param("inner", "Pkg.Inner")],
        ));
        flat.add_function(constructor(
            "Pkg.Inner",
            vec![
                crate::test_support::real_param("x", Vec::new(), test_span()),
                crate::test_support::real_param("y", Vec::new(), test_span()),
            ],
        ));
        flat.add_variable(
            rumoca_core::VarName::new("target.record.x"),
            variable(
                "target.record.x",
                direct_constructor_field("Pkg.Outer", "x"),
            ),
        );
        flat.add_variable(
            rumoca_core::VarName::new("target.record.y"),
            variable(
                "target.record.y",
                direct_constructor_field("Pkg.Outer", "y"),
            ),
        );

        resolve_nested_constructor_field_access_bindings(&mut flat);

        let Some(rumoca_core::Expression::FieldAccess { base, field, .. }) = flat
            .variables
            .get(&rumoca_core::VarName::new("target.record.x"))
            .and_then(|var| var.binding.as_ref())
        else {
            panic!("expected projected field access");
        };
        assert_eq!(field, "x");
        let rumoca_core::Expression::FieldAccess {
            field: outer_field, ..
        } = base.as_ref()
        else {
            panic!("expected nested constructor field access");
        };
        assert_eq!(outer_field, "inner");
    }

    #[test]
    fn retains_multidimensional_indexed_field_access_binding() {
        let mut flat = flat::Model::new();
        let index = rumoca_core::Expression::Index {
            base: Box::new(rumoca_core::Expression::VarRef {
                name: rumoca_core::Reference::new("stack.cell"),
                subscripts: Vec::new(),
                span: test_span(),
            }),
            subscripts: vec![
                rumoca_core::Subscript::Index {
                    value: 1,
                    span: test_span(),
                },
                rumoca_core::Subscript::Index {
                    value: 2,
                    span: test_span(),
                },
            ],
            span: test_span(),
        };
        let binding = rumoca_core::Expression::FieldAccess {
            base: Box::new(rumoca_core::Expression::FieldAccess {
                base: Box::new(index),
                field: "limIntegrator".to_string(),
                field_def_id: fixture_def_id("limIntegrator"),
                span: test_span(),
            }),
            field: "y".to_string(),
            field_def_id: fixture_def_id("y"),
            span: test_span(),
        };
        flat.add_variable(
            rumoca_core::VarName::new("stack.cell[1,2].SOC"),
            variable("stack.cell[1,2].SOC", binding),
        );
        flat.add_variable(
            rumoca_core::VarName::new("stack.cell[1,2].limIntegrator.y"),
            flat::Variable::empty_with_span(test_span()),
        );

        drop_invalid_field_access_bindings(&mut flat);

        let binding = flat
            .variables
            .get(&rumoca_core::VarName::new("stack.cell[1,2].SOC"))
            .and_then(|variable| variable.binding.as_ref())
            .expect("valid indexed field binding must be retained");
        assert_eq!(
            rendered_component_target(binding).as_deref(),
            Some("stack.cell[1,2].limIntegrator.y")
        );
    }
}
