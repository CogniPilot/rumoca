//! Field extent proofs for function record declarations.

use super::certificate::CertificateError;
use super::runtime_record_fields::{
    check_field_axes, field_axes, fill_axes, whole_value_reference,
};
use super::*;

#[derive(Clone, Copy)]
pub(super) struct RecordFieldSources<'a> {
    pub(super) assigned: &'a HashSet<String>,
    pub(super) body: &'a [rumoca_core::Statement],
    pub(super) pending_locals: Option<&'a HashSet<rumoca_core::DefId>>,
}

pub(super) enum RecordFieldResolution {
    Complete,
    AfterLocals,
}

type OperandShapeProof<'a> = dyn FnMut(&Expression, &ShapeEnvironment) -> Result<Option<FunctionValueShape>, CertificateError>
    + 'a;

/// MLS §12.2: a record value's declared fields are readable through the
/// joined reference identity Flat renders, so each field carries its own
/// proven shape in the same environment as the value that declares it.
///
/// MLS §12.4.4/§12.6: a record output or local the body never writes holds
/// its declaration value, a constructor call, for the whole call. A field's
/// extent may read a sibling field (`parameter Integer nc = 5; Real a[nc];`,
/// MSL R134a's Helmholtz coefficient records), so each scalar argument that
/// settles is bound by its bare name in the record's own scope, where the
/// siblings' extents are resolved, and by the joined path the body reads
/// (`res.ns1` as a loop bound).
pub(super) fn bind_record_fields(
    flat: &flat::Model,
    value: &rumoca_core::FunctionParam,
    sources: Option<RecordFieldSources<'_>>,
    returned_fields: Option<&HashMap<VarName, FunctionValueShape>>,
    values: &mut ShapeEnvironment,
    proof: &mut OperandShapeProof<'_>,
) -> Result<RecordFieldResolution, CertificateError> {
    let mut record_scopes: HashMap<VarName, ShapeEnvironment> = HashMap::new();
    let projections = record_field_projections(value, flat);
    let record = VarName::new(&value.name);
    let declaration_value = sources.is_some_and(|source| !source.assigned.contains(&value.name));
    let arguments = match &value.default {
        Some(Expression::FunctionCall {
            is_constructor: true,
            args,
            ..
        }) if declaration_value => {
            let fields = projections
                .iter()
                .filter(|(_, parent, _)| *parent == record)
                .count();
            (args.len() == fields).then_some(args.as_slice())
        }
        _ => None,
    };
    let assigned_colon_field = !declaration_value
        && projections
            .iter()
            .any(|(_, parent, field)| parent == &record && has_colon(field));
    let assignment_operands = sources
        .filter(|_| assigned_colon_field)
        .and_then(|source| whole_record_operands(flat, value, source.body));
    let mut field_ordinal = 0;
    for (path, parent, field) in projections {
        let mut shape = values.get(&parent).cloned().ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                format!("record field `{path}` has no proven parent shape"),
                field.span,
            )
        })?;
        let argument = if parent == record {
            field_ordinal += 1;
            arguments
                .and_then(|args| args.get(field_ordinal - 1))
                .or_else(|| {
                    sources
                        .filter(|_| !declaration_value && has_colon(field))
                        .and_then(|source| assigned_field_operand(source.body, value, field))
                })
        } else {
            None
        };
        // Prove colon axes from the matching operands in the caller's scope,
        // then check every declared axis in the record's own scope.
        let scope = record_scopes.get(&parent).unwrap_or(&*values);
        let constructor =
            (parent == record).then_some((argument, assignment_operands.as_deref(), field_ordinal));
        if field_waits_for_local(field, constructor, sources) {
            return Ok(RecordFieldResolution::AfterLocals);
        }
        let actual = field_actual(field, &path, returned_fields, constructor, values, proof)?;
        let actual = match actual {
            Some(FunctionValueShape::Runtime(actual)) => {
                let declared = checked_runtime_field_axes(flat, field, &shape, &actual, scope)?;
                values.bind_runtime_axes(path, declared);
                continue;
            }
            Some(FunctionValueShape::Fixed(shape)) => Some(shape),
            None => None,
        };
        let field_shape = resolve_declared_shape(field, actual.as_ref(), None, scope)?;
        shape.extend(field_shape);
        let settled = argument
            .filter(|_| shape.is_empty())
            .and_then(|argument| values.fold_value(argument))
            .filter(is_scalar_value);
        match settled {
            Some(settled) => {
                record_scopes
                    .entry(parent)
                    .or_insert_with(|| values.clone())
                    .bind_scalar_value(VarName::new(&field.name), settled.clone());
                values.bind_scalar_value(path, settled);
            }
            None => values.insert(path, shape),
        }
    }
    Ok(RecordFieldResolution::Complete)
}

fn checked_runtime_field_axes(
    flat: &flat::Model,
    field: &rumoca_core::FunctionParam,
    parent_shape: &[u32],
    actual: &[ExtentConstraint],
    scope: &ShapeEnvironment,
) -> Result<Box<[ExtentConstraint]>, ToDaeError> {
    if !parent_shape.is_empty() {
        return Err(shape_error(
            field,
            "a runtime-sized record field needs a scalar record",
        ));
    }
    if !matches!(
        effective_function_scalar_type(flat, field),
        Some(dae::ScalarType::Real | dae::ScalarType::Integer | dae::ScalarType::Boolean)
    ) {
        return Err(shape_error(
            field,
            "runtime tensor fields need a primitive numeric or Boolean element type",
        ));
    }
    let declared = field_axes(field, scope)?;
    check_field_axes(field, &declared, actual)?;
    Ok(declared)
}

type ConstructorFieldSources<'a> = (
    Option<&'a Expression>,
    Option<&'a [&'a [Expression]]>,
    usize,
);

/// A whole constructor operand can take its extent from a local declaration.
/// Check that dependency before inspecting the declaration shape environment.
fn field_waits_for_local(
    field: &rumoca_core::FunctionParam,
    constructor: Option<ConstructorFieldSources<'_>>,
    sources: Option<RecordFieldSources<'_>>,
) -> bool {
    let Some((argument, assignments, ordinal)) = constructor.filter(|_| has_colon(field)) else {
        return false;
    };
    let Some(pending) = sources.and_then(|source| source.pending_locals) else {
        return false;
    };
    argument
        .into_iter()
        .chain(
            assignments
                .into_iter()
                .flatten()
                .filter_map(|arguments| arguments.get(ordinal - 1)),
        )
        .flat_map(constructor_operand_parts)
        .filter_map(whole_value_reference)
        .filter_map(rumoca_core::Reference::root_def_id)
        .any(|id| pending.contains(&id))
}

fn constructor_operand_parts(operand: &Expression) -> impl Iterator<Item = &Expression> {
    let arguments = match operand {
        Expression::FunctionCall {
            args,
            is_constructor: false,
            ..
        } => args.as_slice(),
        _ => &[],
    };
    std::iter::once(operand).chain(arguments)
}

fn field_actual(
    field: &rumoca_core::FunctionParam,
    path: &VarName,
    returned_fields: Option<&HashMap<VarName, FunctionValueShape>>,
    constructor: Option<ConstructorFieldSources<'_>>,
    values: &ShapeEnvironment,
    proof: &mut OperandShapeProof<'_>,
) -> Result<Option<FunctionValueShape>, CertificateError> {
    if !has_colon(field) {
        return Ok(None);
    }
    if let Some(fields) = returned_fields {
        return Ok(fields.get(path).cloned());
    }
    let Some((argument, assignments, ordinal)) = constructor else {
        return Ok(None);
    };
    if let Some(argument) = argument {
        return actual_operand_shape(argument, values, proof);
    }
    let ordinal = ordinal - 1;
    let shape = assigned_field_shape(assignments, ordinal, field, values)?;
    if let Some(shape) = shape {
        return Ok(Some(FunctionValueShape::Fixed(shape)));
    }
    // The runtime admission starts with a single whole-value producer. The
    // checked fixed-shape path above retains its policy for multiple writes.
    let Some([arguments]) = assignments else {
        return Ok(None);
    };
    arguments.get(ordinal).map_or(Ok(None), |argument| {
        actual_operand_shape(argument, values, proof)
    })
}

fn actual_operand_shape(
    argument: &Expression,
    values: &ShapeEnvironment,
    proof: &mut OperandShapeProof<'_>,
) -> Result<Option<FunctionValueShape>, CertificateError> {
    if let Some(shape) = binding_expression_shape(argument, values) {
        return Ok(Some(FunctionValueShape::Fixed(shape)));
    }
    if let Some(axes) = values.runtime_operand_axes(argument) {
        return Ok(Some(FunctionValueShape::Runtime(axes.into())));
    }
    if let Some(axes) = fill_axes(argument, values)? {
        return Ok(Some(FunctionValueShape::Runtime(axes)));
    }
    proof(argument, values)
}

pub(super) fn has_colon(field: &rumoca_core::FunctionParam) -> bool {
    field
        .shape_expr
        .iter()
        .any(|axis| matches!(axis, Subscript::Colon { .. }))
}

/// A single top-level whole-field write can size that field. Flat reconstructs
/// a record after its member temporaries have been assigned, so writes to
/// sibling fields do not invalidate the checked extent of this member.
fn assigned_field_operand<'a>(
    statements: &'a [rumoca_core::Statement],
    record: &rumoca_core::FunctionParam,
    field: &rumoca_core::FunctionParam,
) -> Option<&'a Expression> {
    use rumoca_core::Statement;

    // A declaration binding is another producer of the whole record.
    if record.default.is_some() {
        return None;
    }
    let record_id = record.def_id?;
    let field_id = field.def_id?;
    let operand = statements.iter().find_map(|statement| {
        let Statement::Assignment { comp, value, .. } = statement else {
            return None;
        };
        let [owner, member] = comp.parts() else {
            return None;
        };
        (owner.def_id == record_id
            && member.def_id == field_id
            && owner.subs.is_empty()
            && member.subs.is_empty())
        .then_some(value)
    })?;
    let can_write_field = |target: &rumoca_core::ComponentReference| match target.parts() {
        [owner] => owner.def_id == record_id,
        [owner, member, ..] => owner.def_id == record_id && member.def_id == field_id,
        [] => false,
    };
    let mut writes = 0;
    super::value_relevance::for_each_statement(statements, &mut |statement| {
        writes += match statement {
            Statement::Assignment { comp, .. } | Statement::Reinit { variable: comp, .. } => {
                usize::from(can_write_field(comp))
            }
            Statement::FunctionCall { outputs, .. } => outputs
                .iter()
                .flatten()
                .filter(|target| can_write_field(target))
                .count(),
            _ => 0,
        };
    });
    (writes == 1).then_some(operand)
}

/// Use operands from the declared constructor. A nested writer or a field
/// write can resize the record, so this proof requires whole, top-level writes.
fn whole_record_operands<'a>(
    flat: &flat::Model,
    value: &'a rumoca_core::FunctionParam,
    body: &'a [rumoca_core::Statement],
) -> Option<Vec<&'a [Expression]>> {
    let constructor = rumoca_core::resolve_record_constructor(
        flat.functions.values(),
        &value.type_name,
        value.type_def_id?,
    )
    .ok()?;
    let instance = constructor.instance_id?;
    let operands = |expression: &'a Expression| match expression {
        Expression::FunctionCall {
            name,
            args,
            is_constructor: true,
            ..
        } if name
            .resolved_function()
            .is_some_and(|reference| reference.instance_id == instance)
            && args.len() == constructor.inputs.len() =>
        {
            Some(args.as_slice())
        }
        _ => None,
    };
    let mut writes = Vec::new();
    if let Some(binding) = &value.default {
        writes.push(operands(binding)?);
    }
    for statement in body {
        if !assigned_function_targets(std::slice::from_ref(statement)).contains(&value.name) {
            continue;
        }
        let rumoca_core::Statement::Assignment {
            comp, value: rhs, ..
        } = statement
        else {
            return None;
        };
        let [part] = comp.parts() else {
            return None;
        };
        if !part.subs.is_empty() {
            return None;
        }
        writes.push(operands(rhs)?);
    }
    Some(writes)
}

fn assigned_field_shape(
    operands: Option<&[&[Expression]]>,
    ordinal: usize,
    field: &rumoca_core::FunctionParam,
    values: &ShapeEnvironment,
) -> Result<Option<ValueShape>, ToDaeError> {
    let mut shape = None;
    for arguments in operands.unwrap_or_default() {
        let Some(actual) = arguments
            .get(ordinal)
            .and_then(|operand| binding_expression_shape(operand, values))
        else {
            return Ok(None);
        };
        if shape.as_ref().is_some_and(|previous| previous != &actual) {
            return Err(shape_error(
                field,
                "whole-record assignments change its extents",
            ));
        }
        shape = Some(actual);
    }
    Ok(shape)
}

#[cfg(test)]
mod assignment_tests {
    use super::*;
    use rumoca_core::{
        ComponentRefPart, ComponentReference, EffectiveType, SourceMap, Statement, TypeId,
    };

    #[test]
    fn a_single_field_assignment_sizes_only_its_own_record_member() {
        let mut sources = SourceMap::new();
        let source = sources.add("mesh_fields.mo", "mesh.points := data;");
        let span = Span::from_offsets(source, 0, 20);
        let parameter = |name, id: u64| {
            let value_type =
                EffectiveType::new(TypeId::new(1), TypeId::new(1), Vec::new()).unwrap();
            let mut value = rumoca_core::FunctionParam::new(name, "Real", value_type, span);
            value.def_id = Some(DefId::new(id));
            value
        };
        let record = parameter("mesh", 1);
        let points = parameter("points", 2);
        let sibling = parameter("faces", 3);
        let data = Expression::VarRef {
            name: rumoca_core::Reference::new("data"),
            subscripts: Vec::new(),
            span,
        };
        let assignment = |target: &rumoca_core::FunctionParam| Statement::Assignment {
            comp: ComponentReference::construct(
                false,
                span,
                [&record, target]
                    .into_iter()
                    .map(|part| ComponentRefPart {
                        ident: part.name.clone(),
                        span,
                        subs: Vec::new(),
                        def_id: part.def_id.unwrap(),
                    })
                    .collect(),
            )
            .unwrap(),
            value: data.clone(),
            span,
        };
        let mut body = vec![
            assignment(&points),
            Statement::For {
                indices: Vec::new(),
                equations: vec![assignment(&sibling)],
                span,
            },
        ];
        assert_eq!(assigned_field_operand(&body, &record, &points), Some(&data));
        assert!(assigned_field_operand(&body, &record, &sibling).is_none());
        let mut initialized = record.clone();
        initialized.default = Some(data.clone());
        assert!(assigned_field_operand(&body, &initialized, &points).is_none());
        body.push(assignment(&points));
        assert!(assigned_field_operand(&body, &record, &points).is_none());
    }
}
