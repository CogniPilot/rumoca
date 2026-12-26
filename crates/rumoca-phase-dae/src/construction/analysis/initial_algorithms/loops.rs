//! Fixed `for` statements of an initial algorithm.
//!
//! An initial algorithm runs once, so a `for` whose range is fixed at
//! translation (see `fixed_loops`) is exactly its unrolled sequence, replayed
//! in order through the section's ordinary grammar, so an indexed target such
//! as `y[i]` becomes the whole coordinate `y[2]`.

use super::*;
use rumoca_core::{Statement, StatementRewriter};

impl Replay<'_> {
    pub(super) fn unrolled(
        &mut self,
        indices: &[rumoca_core::ForIndex],
        body: &[Statement],
        span: Span,
        guard: Option<&Expression>,
        values: &mut ReplayValues,
    ) -> Result<(), ToDaeError> {
        let Some((index, rest)) = indices.split_first() else {
            return self.statements(body, guard, values);
        };
        let range = fixed_range(self.flat, self.shapes, &index.range, "initial", span)?;
        for value in range_values(range) {
            let mut binding = IndexBinding {
                name: &index.ident,
                value,
                span,
            };
            let rest = binding.rewrite_for_indices(rest);
            let body = binding.rewrite_statements(body);
            self.unrolled(&rest, &body, span, guard, values)?;
        }
        Ok(())
    }
}

pub(in crate::construction::analysis) fn has_array_pass(flat: &flat::Model) -> bool {
    flat.initial_algorithms.iter().any(|algorithm| {
        algorithm.statements.iter().any(|statement| {
            matches!(statement, Statement::For { equations, .. }
            if matches!(equations.as_slice(), [Statement::Assignment { .. }]))
        })
    })
}

/// The comprehension must exist before domain analysis so that initialization
/// and lowering share a single checked domain and the source binder identities.
pub(in crate::construction::analysis) fn prepare_array_passes<'a>(
    mut flat: std::borrow::Cow<'a, flat::Model>,
    shapes: &ShapeEnvironment,
) -> Result<std::borrow::Cow<'a, flat::Model>, ToDaeError> {
    let mut updates = Vec::new();
    for (section, algorithm) in flat.initial_algorithms.iter().enumerate() {
        for (index, statement) in algorithm.statements.iter().enumerate() {
            if let Some(assignment) = total_array(&flat, shapes, statement)? {
                updates.push((section, index, assignment));
            }
        }
    }
    for (section, index, assignment) in updates {
        // Both statements have exactly the same base output.
        flat.to_mut().initial_algorithms[section].statements[index] = assignment;
    }
    Ok(flat)
}

/// A rectangular pass assigning each element independently is one
/// array value. The ordinary replay still owns loops over components
/// with a separate declared coordinate per instance.
fn total_array(
    flat: &flat::Model,
    shapes: &ShapeEnvironment,
    statement: &Statement,
) -> Result<Option<Statement>, ToDaeError> {
    let Statement::For {
        indices, equations, ..
    } = statement
    else {
        return Ok(None);
    };
    let [Statement::Assignment { comp, value, span }] = equations.as_slice() else {
        return Ok(None);
    };
    let Some((last, prefix)) = comp.parts().split_last() else {
        return Ok(None);
    };
    if indices.is_empty()
        || last.subs.len() != indices.len()
        || prefix.iter().any(|part| !part.subs.is_empty())
    {
        return Ok(None);
    }
    let reference = rumoca_core::component_ref_to_base_reference(comp);
    let name = reference.var_name();
    let Some(variable) = flat.variables.get(name) else {
        return Ok(None);
    };
    if variable.dims.len() != indices.len() {
        return Ok(None);
    }
    for ((index, subscript), &extent) in indices.iter().zip(&last.subs).zip(&variable.dims) {
        if extent <= 0
            || !fixed_loops::indexes_axis(index, subscript)
            || fixed_range(flat, shapes, &index.range, "initial", *span)? != (1, 1, extent)
        {
            return Ok(None);
        }
    }
    let reads_target = value.contains_subexpression(flat, |expression| {
        matches!(expression, Expression::VarRef { name: read, .. } if read.var_name() == name)
    });
    if reads_target {
        return Ok(None);
    }
    let expression = Expression::ArrayComprehension {
        expr: Box::new(value.clone()),
        // The first for-index is outermost. A comprehension lists it last.
        indices: indices
            .iter()
            .rev()
            .map(|index| rumoca_core::ComprehensionIndex {
                binder: index.binder,
                name: index.ident.clone(),
                range: index.range.clone(),
            })
            .collect(),
        filter: None,
        span: *span,
    };

    Ok(Some(Statement::Assignment {
        comp: reference
            .component_ref()
            .expect("a base component reference retains its source")
            .clone(),
        value: expression,
        span: *span,
    }))
}
