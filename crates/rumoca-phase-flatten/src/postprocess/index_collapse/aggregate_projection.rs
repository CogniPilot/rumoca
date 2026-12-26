//! MLS §§10.4.4, 10.5, 10.7: field projection distributes over record
//! array construction and concatenation, retaining the field's trailing axes.

use super::{
    KnownFlatVars, derivatives,
    occurrence_graph::{OccurrenceGraph, PathCursor},
};
use rumoca_core::{BuiltinFunction, DefId, Expression, InstanceId, Literal, Span, Subscript};
use rumoca_ir_flat as flat;
use rustc_hash::{FxHashMap, FxHashSet};

/// An array of records can own one tensor per field. This representation
/// has a single occurrence for the entire field, unlike an array of
/// components with a separate occurrence for each element.
#[derive(Default)]
pub(super) struct RecordFields {
    empty: FxHashSet<(InstanceId, DefId)>,
    retained: FxHashMap<(InstanceId, DefId), (InstanceId, usize)>,
}

impl RecordFields {
    pub(super) fn new(
        model: &flat::Model,
        occurrences: &OccurrenceGraph,
        variables: &FxHashMap<InstanceId, derivatives::Variable>,
    ) -> Self {
        let mut fields = Self::default();
        for record in model
            .record_instances
            .values()
            .filter(|r| !r.dims.is_empty())
        {
            let Some(layout) = model.record_types.get(&record.type_def_id) else {
                continue;
            };
            fields.collect_record(record, layout, model, occurrences, variables);
        }
        fields
    }

    fn collect_record(
        &mut self,
        record: &flat::RecordInstance,
        layout: &flat::RecordType,
        model: &flat::Model,
        occurrences: &OccurrenceGraph,
        variables: &FxHashMap<InstanceId, derivatives::Variable>,
    ) {
        for field in &layout.fields {
            let key = (record.instance_id, field.def_id);
            if record.dims == [0] {
                self.empty.insert(key);
                continue;
            }
            let Some(PathCursor::At(id)) =
                occurrences.select_member(PathCursor::At(record.instance_id), field.def_id, &[])
            else {
                continue;
            };
            let Some(variable) = variables
                .get(&id)
                .and_then(|v| model.variables.get(v.reference.var_name()))
            else {
                continue;
            };
            if variable
                .dims
                .iter()
                .eq(record.dims.iter().chain(&field.dims))
            {
                self.retained.insert(key, (id, record.dims.len()));
            }
        }
    }
}

// MLS §§3.7, 10.5. A field selection of a conditional record
// selects the same field in the chosen arm, with the original guard.
fn project_conditional(
    branches: &[(Expression, Expression)],
    otherwise: &Expression,
    span: Span,
    select: impl Fn(&Expression) -> Option<Expression>,
) -> Option<Expression> {
    Some(Expression::If {
        branches: branches
            .iter()
            .map(|(guard, arm)| Some((guard.clone(), select(arm)?)))
            .collect::<Option<_>>()?,
        else_branch: Box::new(select(otherwise)?),
        span,
    })
}

fn project_element(
    record: &Expression,
    indices: &[Subscript],
    field: DefId,
    span: Span,
    known: &KnownFlatVars,
) -> Option<Expression> {
    if let Expression::If {
        branches,
        else_branch,
        ..
    } = record
    {
        return project_conditional(branches, else_branch, span, |arm| {
            project_element(arm, indices, field, span, known)
        });
    }
    if let Some(element) = known.indexed_occurrence_expression(record, indices, span)
        && let Some(member) = known.field_occurrence_expression(&element, field, span)
    {
        return Some(member);
    }
    let Expression::VarRef {
        name, subscripts, ..
    } = record
    else {
        return None;
    };
    let &(id, rank) = known
        .record_fields
        .retained
        .get(&(name.instance_id()?, field))?;
    if !subscripts.is_empty() || indices.len() != rank {
        return None;
    }
    Some(Expression::VarRef {
        name: known.by_occurrence.get(&id)?.reference.clone(),
        subscripts: indices.to_vec(),
        span,
    })
}

pub(super) fn project(
    base: &Expression,
    field: &str,
    field_def_id: DefId,
    span: Span,
    known: &KnownFlatVars,
) -> Option<Expression> {
    let project = |element: &Expression| Expression::FieldAccess {
        base: Box::new(element.clone()),
        field: field.to_owned(),
        field_def_id,
        span,
    };
    match base {
        Expression::If {
            branches,
            else_branch,
            ..
        } => project_conditional(branches, else_branch, span, |arm| Some(project(arm))),
        Expression::Index {
            base, subscripts, ..
        } => project_element(base, subscripts, field_def_id, span, known),
        Expression::Array { elements, kind, .. } if !elements.is_empty() => {
            Some(Expression::Array {
                elements: elements.iter().map(project).collect(),
                kind: *kind,
                span,
            })
        }
        Expression::BuiltinCall {
            function: BuiltinFunction::Cat,
            args,
            ..
        } => {
            let (dimension, operands) = args.split_first()?;
            let along_first = matches!(
                dimension,
                Expression::Literal {
                    value: Literal::Integer(1),
                    ..
                }
            );
            let projected = operands
                .iter()
                .filter(|operand| !along_first || !empty_vector_field(operand, field_def_id, known))
                .map(project)
                .collect::<Vec<_>>();
            // An all-empty result needs its full element type and trailing
            // shape. Leave it to the typed owner instead of guessing Real[0].
            if projected.is_empty() {
                return None;
            }
            Some(Expression::BuiltinCall {
                function: BuiltinFunction::Cat,
                args: std::iter::once(dimension.clone())
                    .chain(projected)
                    .collect(),
                span,
            })
        }
        _ => None,
    }
}

fn empty_vector_field(expression: &Expression, field: DefId, known: &KnownFlatVars) -> bool {
    let Expression::VarRef {
        name, subscripts, ..
    } = expression
    else {
        return false;
    };
    subscripts.is_empty()
        && name
            .instance_id()
            .is_some_and(|instance| known.record_fields.empty.contains(&(instance, field)))
}
