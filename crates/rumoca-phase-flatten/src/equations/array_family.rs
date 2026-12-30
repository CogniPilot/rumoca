use rumoca_core::{Expression, OpBinary, Variability};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

use crate::errors::FlattenError;

/// A source constructor that lists every cell of one discrete variable
/// (MLS §10.4.1) is one aggregate assignment. Its operands can have
/// unrelated guards and computations, so there is no loop body to map.
/// Inspect the source before a comprehension can expand into an array.
pub(super) fn explicit_discrete_constructor(
    section: super::EquationSection<'_>,
    source: &ast::Expression,
    predefined: ast::PredefinedIntrinsicIds,
    equation: &flat::Equation,
) -> bool {
    let super::EquationSection::Ordinary(model) = section else {
        return false;
    };
    if equation.scalar_count <= 1 {
        return false;
    }
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        ..
    } = &equation.residual
    else {
        return false;
    };
    let Expression::VarRef {
        name, subscripts, ..
    } = lhs.as_ref()
    else {
        return false;
    };
    subscripts.is_empty()
        && model.variables.get(name.var_name()).is_some_and(|target| {
            target.is_discrete_type
                && name.instance_id().is_none_or(|id| id == target.instance_id)
                && !matches!(
                    target.variability,
                    Variability::Constant(_) | Variability::Parameter(_)
                )
                && target.shape_size().ok() == Some(equation.scalar_count)
        })
        && explicit_cells(source, predefined) == Some(equation.scalar_count)
}

fn explicit_cells(
    source: &ast::Expression,
    predefined: ast::PredefinedIntrinsicIds,
) -> Option<usize> {
    let operands = match source {
        ast::Expression::Array { elements, .. } => elements,
        ast::Expression::FunctionCall { comp, args, .. }
            if predefined.is_array_function(comp.target_def_id()) =>
        {
            args
        }
        ast::Expression::Parenthesized { inner, .. } => return explicit_cells(inner, predefined),
        ast::Expression::ArrayComprehension { .. } | ast::Expression::Range { .. } => return None,
        _ => return Some(1),
    };
    operands.iter().try_fold(0_usize, |total, part| {
        total.checked_add(explicit_cells(part, predefined)?)
    })
}

pub(crate) fn structured_array_equation_family(
    equation_index: usize,
    equation: &flat::Equation,
    preferred_dims: Option<&[i64]>,
) -> Result<Option<flat::StructuredEquationFamily>, FlattenError> {
    if equation.scalar_count <= 1 {
        return Ok(None);
    }
    array_equation_family(equation_index, equation, preferred_dims).map(Some)
}

/// The family of an array equation of any extent. A one-element array
/// equation is still an array equation (MLS §10.6.1): its residual is an
/// array, and a caller that proved that shape issues its family here.
pub(crate) fn array_equation_family(
    equation_index: usize,
    equation: &flat::Equation,
    preferred_dims: Option<&[i64]>,
) -> Result<flat::StructuredEquationFamily, FlattenError> {
    let dims = normalized_family_dims(preferred_dims, equation.scalar_count, equation.span)?;
    let binders = dims
        .iter()
        .copied()
        .enumerate()
        .map(|(dimension, upper)| rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: dimension,
            display_name: format!("__array_i{}", dimension + 1),
            lower: 1,
            upper,
            step: 1,
        })
        .collect();
    Ok(flat::StructuredEquationFamily {
        domain: rumoca_core::StructuredIndexDomain { binders },
        first_equation_index: equation_index,
        equations_per_point: 1,
        span: equation.span,
        origin: equation.origin.clone(),
        regular: None,
        template: Some(rumoca_core::ComprehensionTemplate {
            body: vec![equation.residual.clone()],
            scalar_view: rumoca_core::ComprehensionScalarView::RowMajorProjection,
        }),
        interiors: flat::FamilyInteriors::Materialized,
    })
}

fn normalized_family_dims(
    preferred_dims: Option<&[i64]>,
    scalar_count: usize,
    span: rumoca_core::Span,
) -> Result<Vec<i64>, FlattenError> {
    if let Some(preferred_dims) = preferred_dims {
        let preferred_count =
            preferred_dims
                .iter()
                .copied()
                .try_fold(1usize, |count, dimension| {
                    let dimension = usize::try_from(dimension).ok()?;
                    count.checked_mul(dimension)
                });
        if preferred_count == Some(scalar_count) && !preferred_dims.is_empty() {
            return Ok(preferred_dims.to_vec());
        }
    }
    let count = i64::try_from(scalar_count).map_err(|_| {
        FlattenError::unsupported_equation(
            "array equation scalar count exceeds structured-domain index range",
            span,
        )
    })?;
    Ok(vec![count])
}
