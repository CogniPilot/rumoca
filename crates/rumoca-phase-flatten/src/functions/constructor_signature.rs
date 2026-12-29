use super::*;
use crate::source_spans::required_location_span;

pub(super) fn inherit_operator_constructor_defaults<'tree>(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'tree>,
    record: &'tree ast::ClassDef,
    constructor: &mut rumoca_core::Function,
    source_map: &rumoca_core::SourceMap,
    type_catalog: FunctionTypeCatalog<'_>,
) -> Result<(), FlattenError> {
    let Some(candidate) = unique_identity_operator_constructor(class_index, record, constructor)
    else {
        return Ok(());
    };
    let candidate_name = candidate
        .def_id
        .and_then(|def_id| class_index.qualified_name(def_id))
        .ok_or_else(|| {
            FlattenError::missing_resolved_class_metadata(
                candidate.name.text.as_ref(),
                "operator-record constructor identity",
                constructor.span,
            )
        })?;
    let converted = super::convert_function(
        tree,
        class_index,
        candidate,
        candidate_name,
        source_map,
        type_catalog,
        None,
    )?;
    if !constructor_inputs_match(&constructor.inputs, &converted.inputs) {
        return Ok(());
    }
    for (field, input) in constructor.inputs.iter_mut().zip(converted.inputs) {
        field.default = input.default;
    }
    normalize_function_local_references(constructor);
    Ok(())
}

fn unique_identity_operator_constructor<'a>(
    class_index: &ast::ClassDefIndex<'a>,
    record: &'a ast::ClassDef,
    constructor: &rumoca_core::Function,
) -> Option<&'a ast::ClassDef> {
    if !record.operator_record {
        return None;
    }
    let mut candidates = Vec::new();
    collect_identity_operator_constructors(
        class_index,
        record,
        constructor,
        &mut HashSet::new(),
        &mut candidates,
    );
    (candidates.len() == 1).then_some(*candidates.first()?)
}

fn collect_identity_operator_constructors<'a>(
    class_index: &ast::ClassDefIndex<'a>,
    record: &'a ast::ClassDef,
    constructor: &rumoca_core::Function,
    visited: &mut HashSet<usize>,
    candidates: &mut Vec<&'a ast::ClassDef>,
) {
    let record_ptr = record as *const ast::ClassDef as usize;
    if !visited.insert(record_ptr) {
        return;
    }
    if let Some(operator) = record.classes.get(ast::CONSTRUCTOR_OPERATOR) {
        candidates.extend(
            operator
                .classes
                .values()
                .filter(|candidate| candidate.class_type == rumoca_core::ClassType::Function)
                .filter(|candidate| {
                    ast::is_field_identity_constructor(
                        record,
                        candidate,
                        constructor.inputs.iter().map(|field| &field.name),
                    )
                }),
        );
    }
    for ext in &record.extends {
        let base = ext
            .base_def_id
            .and_then(|def_id| class_index.get(def_id))
            .or_else(|| class_index.get_by_qualified_name(&ext.base_name.to_string()));
        if let Some(base) = base {
            collect_identity_operator_constructors(
                class_index,
                base,
                constructor,
                visited,
                candidates,
            );
        }
    }
}

fn constructor_inputs_match(
    fields: &[rumoca_core::FunctionParam],
    inputs: &[rumoca_core::FunctionParam],
) -> bool {
    fields.len() == inputs.len()
        && fields.iter().zip(inputs).all(|(field, input)| {
            field.name == input.name && field.dimensions() == input.dimensions()
        })
}

/// One step of the walk a record constructor's inputs come from.
enum ConstructorInputStep<'c> {
    /// A component of a record visited, in order. A later step with the same
    /// name replaces it: a `redeclare` element where it is written, as
    /// Instantiate places the component itself (MLS 3.7 §7.3 names no place),
    /// the same element met again in place (§5.6.1.4).
    Component(&'c str, &'c ast::Component),
    /// An extended record has been walked; its extends clause's value
    /// modifications apply now.
    ExtendsWalked(&'c ast::Extend),
}

/// The walk a record constructor's inputs are laid out by (MLS 3.7 §12.6):
/// the record's own components in declaration order, each extended record's
/// at the place of its extends clause (§7.1). The constructor signature and
/// the binding of positional constructor arguments both take their order from
/// this one walk.
fn walk_constructor_inputs<'c, 't: 'c, E>(
    class_index: &ast::ClassDefIndex<'t>,
    class_def: &'c ast::ClassDef,
    visited: &mut HashSet<usize>,
    step: &mut impl FnMut(ConstructorInputStep<'c>) -> Result<(), E>,
) -> Result<(), E> {
    if !visited.insert(class_def as *const ast::ClassDef as usize) {
        return Ok(());
    }
    let mut own = class_def.components.iter().peekable();
    for ext in &class_def.extends {
        let stands_before =
            |component: &ast::Component| component.name_token.location.start < ext.location.start;
        while let Some((name, component)) = own.next_if(|(_, own)| stands_before(own)) {
            step(ConstructorInputStep::Component(name.as_str(), component))?;
        }
        if let Some(base) = constructor_base_class(class_index, ext) {
            walk_constructor_inputs(class_index, base, visited, step)?;
            step(ConstructorInputStep::ExtendsWalked(ext))?;
        }
    }
    for (name, component) in own {
        step(ConstructorInputStep::Component(name.as_str(), component))?;
    }
    Ok(())
}

/// The record's components in the order of its constructor's inputs
/// ([`walk_constructor_inputs`]), a redeclared component where its
/// redeclaration is written. A positional constructor call binds its
/// arguments in this order.
pub(crate) fn record_constructor_input_components<'tree>(
    class_index: &ast::ClassDefIndex<'tree>,
    class_def: &'tree ast::ClassDef,
) -> Vec<(&'tree str, &'tree ast::Component)> {
    let mut inputs: Vec<(&str, &ast::Component)> = Vec::new();
    let walked =
        walk_constructor_inputs(class_index, class_def, &mut HashSet::new(), &mut |step| {
            if let ConstructorInputStep::Component(name, component) = step {
                match inputs.iter().position(|(known, _)| *known == name) {
                    Some(known) if !component.is_redeclare => inputs[known].1 = component,
                    known => {
                        known.map(|known| inputs.remove(known));
                        inputs.push((name, component));
                    }
                }
            }
            Ok::<(), std::convert::Infallible>(())
        });
    match walked {
        Ok(()) => inputs,
        Err(never) => match never {},
    }
}

/// The record an extends clause of a record names, for its constructor.
fn constructor_base_class<'tree>(
    class_index: &ast::ClassDefIndex<'tree>,
    ext: &ast::Extend,
) -> Option<&'tree ast::ClassDef> {
    ext.base_def_id
        .and_then(|def_id| class_index.get(def_id))
        .or_else(|| class_index.get_by_qualified_name(&ext.base_name.to_string()))
}

fn collect_constructor_params(
    class_index: &ast::ClassDefIndex<'_>,
    class_def: &ast::ClassDef,
    visited_classes: &mut HashSet<usize>,
    params: &mut Vec<rumoca_core::FunctionParam>,
    param_index: &mut HashMap<String, usize>,
    source_map: &rumoca_core::SourceMap,
    expressions: FunctionExpressionContext<'_>,
) -> Result<(), FlattenError> {
    walk_constructor_inputs(
        class_index,
        class_def,
        visited_classes,
        &mut |step| match step {
            ConstructorInputStep::ExtendsWalked(ext) => {
                apply_extends_modification_defaults(ext, params, param_index, expressions)
            }
            ConstructorInputStep::Component(comp_name, component) => {
                let param = convert_component_to_param(
                    class_index,
                    comp_name,
                    component,
                    source_map,
                    expressions,
                    &qualify::ImportMap::default(),
                    &HashSet::new(),
                )?;
                place_constructor_param(params, param_index, param, component.is_redeclare);
                Ok(())
            }
        },
    )
}

/// Add one input in walk order. An input already there is replaced in place,
/// or moved here when a `redeclare` element replaces it.
fn place_constructor_param(
    params: &mut Vec<rumoca_core::FunctionParam>,
    param_index: &mut HashMap<String, usize>,
    param: rumoca_core::FunctionParam,
    redeclared: bool,
) {
    if let Some(&known) = param_index.get(&param.name) {
        if !redeclared {
            params[known] = param;
            return;
        }
        params.remove(known);
        for index in param_index.values_mut().filter(|index| **index > known) {
            *index -= 1;
        }
    }
    param_index.insert(param.name.clone(), params.len());
    params.push(param);
}

/// MLS 3.7 §12.6: a record constructor's inputs carry the record's components
/// with their modifiers, and an extends clause's value modifiers are among
/// them: `record Ideal extends Coeff(nc = 5, a = {...})` constructs with
/// `nc = 5` and that `a`, not `Coeff`'s own defaults.
fn apply_extends_modification_defaults(
    ext: &ast::Extend,
    params: &mut [rumoca_core::FunctionParam],
    param_index: &HashMap<String, usize>,
    expressions: FunctionExpressionContext<'_>,
) -> Result<(), FlattenError> {
    for modification in ext.modifications.iter().filter(|m| !m.redeclare) {
        let ast::Expression::Modification { target, value, .. } = &modification.expr else {
            continue;
        };
        let [part] = target.parts.as_slice() else {
            continue;
        };
        let Some(&index) = param_index.get(part.ident.text.as_ref()) else {
            continue;
        };
        if matches!(value.as_ref(), ast::Expression::Empty { .. }) {
            continue;
        }
        let qualified =
            qualify_function_expr(value, &qualify::ImportMap::default(), &HashSet::new());
        params[index].default = Some(ast_lower::expression_from_ast_with_intrinsics(
            &qualified,
            expressions.predefined_intrinsics,
        )?);
    }
    Ok(())
}

/// Build a synthetic constructor signature for constructor-like class calls.
pub(super) fn convert_constructor_signature(
    class_index: &ast::ClassDefIndex<'_>,
    class_def: &ast::ClassDef,
    qualified_name: &str,
    source_map: &rumoca_core::SourceMap,
    predefined_intrinsics: ast::PredefinedIntrinsicIds,
    type_catalog: FunctionTypeCatalog<'_>,
) -> Result<rumoca_core::Function, FlattenError> {
    let span = required_location_span(source_map, &class_def.location, "constructor signature")?;
    let mut params = Vec::new();
    let mut param_index = HashMap::new();
    let mut visited_classes = HashSet::new();
    collect_constructor_params(
        class_index,
        class_def,
        &mut visited_classes,
        &mut params,
        &mut param_index,
        source_map,
        FunctionExpressionContext {
            predefined_intrinsics,
            type_catalog,
        },
    )?;

    let mut func = rumoca_core::Function::new(qualified_name, span);
    func.def_id = class_def.def_id;
    func.is_constructor = true;
    for param in params {
        func.add_input(param);
    }
    normalize_function_local_references(&mut func);
    Ok(func)
}

pub(super) fn normalize_function_local_references(function: &mut rumoca_core::Function) {
    let locals = function
        .inputs
        .iter()
        .chain(function.outputs.iter())
        .chain(function.locals.iter())
        .map(|param| param.name.clone())
        .collect::<HashSet<_>>();
    if locals.is_empty() {
        return;
    }

    let mut normalizer = FunctionLocalReferenceNormalizer {
        function_name: function.name.as_str().to_string(),
        locals,
    };
    for param in function
        .inputs
        .iter_mut()
        .chain(function.outputs.iter_mut())
        .chain(function.locals.iter_mut())
    {
        if let Some(default) = &param.default {
            param.default = Some(normalizer.rewrite_expression(default));
        }
    }
    for statement in &mut function.body {
        *statement = normalizer.rewrite_statement(statement);
    }
}

struct FunctionLocalReferenceNormalizer {
    function_name: String,
    locals: HashSet<String>,
}

impl FunctionLocalReferenceNormalizer {
    fn local_reference<'a>(&self, name: &'a str) -> Option<&'a str> {
        let suffix = name.strip_prefix(&self.function_name)?;
        let local_ref = suffix.strip_prefix('.')?;
        self.locals
            .iter()
            .any(|local| {
                local_ref == local
                    || local_ref
                        .strip_prefix(local.as_str())
                        .is_some_and(|rest| rest.starts_with('.') || rest.starts_with('['))
            })
            .then_some(local_ref)
    }
}

impl ExpressionRewriter for FunctionLocalReferenceNormalizer {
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
        match expr {
            rumoca_core::Expression::VarRef {
                name,
                subscripts,
                span,
            } => {
                if let Some(local_name) = self.local_reference(name.as_str()) {
                    return rumoca_core::Expression::VarRef {
                        name: name.with_var_name(rumoca_core::VarName::new(local_name)),
                        subscripts: self.rewrite_subscripts(subscripts),
                        span: *span,
                    };
                }
                self.walk_expression(expr)
            }
            _ => self.walk_expression(expr),
        }
    }
}

impl StatementRewriter for FunctionLocalReferenceNormalizer {}
