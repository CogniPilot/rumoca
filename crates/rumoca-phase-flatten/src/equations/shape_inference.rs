//! Expression-shape (scalar vs array) inference for equation flattening: deriving
//! the scalar element count of an equation's RHS so the flattener can scalarize
//! array equations. Split out of `equations/mod.rs` to keep that module under the
//! SPEC_0021 size limit.

mod constructor_dimensions;

use super::*;
use constructor_dimensions::infer_constructor_dims;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ExpressionShape {
    Scalar,
    Vector(i64),
    Matrix(i64, i64),
    Other,
}

fn expression_shape_from_dims(dims: &[i64]) -> ExpressionShape {
    match dims {
        [] => ExpressionShape::Scalar,
        [n] => ExpressionShape::Vector((*n).max(0)),
        [r, c] => ExpressionShape::Matrix((*r).max(0), (*c).max(0)),
        _ => ExpressionShape::Other,
    }
}

pub(crate) fn infer_component_ref_shape(
    cr: &ast::ComponentReference,
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> ExpressionShape {
    infer_component_ref_dims(cr, prefix, ctx)
        .as_deref()
        .map_or(ExpressionShape::Other, expression_shape_from_dims)
}

fn infer_component_ref_dims(
    cr: &ast::ComponentReference,
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> Option<Vec<i64>> {
    let qualified = build_qualified_name(prefix, cr);
    // Exact lookup already includes any expanded parent indices in the key
    // (e.g. `medium_T[2].state.X`), so dims are already projected.
    if let Some(dims) = ctx.get_array_dimensions(&qualified) {
        return Some(dims.clone());
    }
    // A field occurrence may retain its parent indices in the dimension
    // table (e.g. cloth[2].mid). Project only the final field's subscripts.
    if cr.parts.len() > 1 && cr.parts.last()?.subs.is_some() {
        let mut owner = cr.clone();
        owner.parts.last_mut()?.subs = None;
        if let Some(dims) = ctx.get_array_dimensions(&build_qualified_name(prefix, &owner)) {
            let mut selector = cr.clone();
            selector.parts.drain(..selector.parts.len() - 1);
            return project_component_dims_by_subscripts(dims, &selector, prefix, ctx);
        }
    }
    if ctx.declared_dimensions.proves_scalar_reference(cr) {
        return Some(Vec::new());
    }

    // Fall back to the unscripted path and project by subscripts in the reference.
    // This handles references like `A[i]` when only `A` has known dimensions.
    let unscripted = strip_subscripts_from_component_ref(cr);
    let qualified_unscripted = build_qualified_name(prefix, &unscripted);
    let dims = ctx.get_array_dimensions(&qualified_unscripted)?;
    project_component_dims_by_subscripts(dims, cr, prefix, ctx)
}

fn strip_subscripts_from_component_ref(cr: &ast::ComponentReference) -> ast::ComponentReference {
    let mut stripped = cr.clone();
    for part in &mut stripped.parts {
        part.subs = None;
    }
    stripped
}

fn project_component_dims_by_subscripts(
    dims: &[i64],
    cr: &ast::ComponentReference,
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> Option<Vec<i64>> {
    if dims.is_empty() {
        return Some(Vec::new());
    }

    let mut remaining_dims = Vec::new();
    let mut dim_idx = 0usize;

    for part in &cr.parts {
        let Some(subs) = &part.subs else {
            continue;
        };
        for sub in subs {
            if dim_idx >= dims.len() {
                break;
            }
            match sub {
                ast::Subscript::Expression(expr)
                    if matches!(expr, ast::Expression::Range { .. }) =>
                {
                    // MLS §10.5: a range is a vector subscript, so it preserves
                    // rank and replaces this extent with the selected
                    // cardinality. If a structural bound is not yet known,
                    // decline exact shape inference instead of substituting the
                    // source extent, which would invent a false cardinality.
                    let cardinality = range_subscript_cardinality(ctx, expr, prefix)?;
                    remaining_dims.push(cardinality);
                    dim_idx += 1;
                }
                ast::Subscript::Expression(_) => {
                    dim_idx += 1;
                }
                ast::Subscript::Range { .. } => {
                    remaining_dims.push(dims[dim_idx]);
                    dim_idx += 1;
                }
                ast::Subscript::Empty => {}
            }
        }
    }

    remaining_dims.extend_from_slice(&dims[dim_idx..]);
    Some(remaining_dims)
}

fn range_subscript_cardinality(
    ctx: &Context,
    range: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> Option<i64> {
    let ast::Expression::Range {
        start, step, end, ..
    } = range
    else {
        return None;
    };
    let start = i128::from(try_eval_integer_with_ctx(ctx, start, prefix)?);
    let end = i128::from(try_eval_integer_with_ctx(ctx, end, prefix)?);
    let step = i128::from(match step {
        Some(step) => try_eval_integer_with_ctx(ctx, step, prefix)?,
        None => 1,
    });
    if step == 0 {
        return None;
    }
    if (step > 0 && start > end) || (step < 0 && start < end) {
        return Some(0);
    }
    let distance = if step > 0 {
        end.checked_sub(start)?
    } else {
        start.checked_sub(end)?
    };
    let magnitude = step.checked_abs()?;
    let count = distance.checked_div(magnitude)?.checked_add(1)?;
    i64::try_from(count).ok()
}

fn combine_mul_shapes(lhs: ExpressionShape, rhs: ExpressionShape) -> ExpressionShape {
    let (Some(lhs), Some(rhs)) = (shape_dims(lhs), shape_dims(rhs)) else {
        return ExpressionShape::Other;
    };
    match rumoca_core::multiplication_dimensions(&lhs, &rhs).as_deref() {
        Some([]) => ExpressionShape::Scalar,
        Some([count]) => ExpressionShape::Vector(*count),
        Some([rows, columns]) => ExpressionShape::Matrix(*rows, *columns),
        _ => ExpressionShape::Other,
    }
}

/// The dimensions of a known shape.
fn shape_dims(shape: ExpressionShape) -> Option<Vec<i64>> {
    match shape {
        ExpressionShape::Scalar => Some(Vec::new()),
        ExpressionShape::Vector(count) => Some(vec![count]),
        ExpressionShape::Matrix(rows, columns) => Some(vec![rows, columns]),
        ExpressionShape::Other => None,
    }
}

fn combine_elementwise_shapes(lhs: ExpressionShape, rhs: ExpressionShape) -> ExpressionShape {
    match (lhs, rhs) {
        (ExpressionShape::Scalar, ExpressionShape::Scalar) => ExpressionShape::Scalar,
        (ExpressionShape::Vector(n), ExpressionShape::Scalar)
        | (ExpressionShape::Scalar, ExpressionShape::Vector(n)) => ExpressionShape::Vector(n),
        (ExpressionShape::Matrix(r, c), ExpressionShape::Scalar)
        | (ExpressionShape::Scalar, ExpressionShape::Matrix(r, c)) => ExpressionShape::Matrix(r, c),
        (ExpressionShape::Vector(a), ExpressionShape::Vector(b)) if a == b => {
            ExpressionShape::Vector(a)
        }
        (ExpressionShape::Matrix(r1, c1), ExpressionShape::Matrix(r2, c2))
            if r1 == r2 && c1 == c2 =>
        {
            ExpressionShape::Matrix(r1, c1)
        }
        _ => ExpressionShape::Other,
    }
}

fn infer_scalar_rhs_shape(
    lhs_shape: ExpressionShape,
    rhs_shape: ExpressionShape,
) -> ExpressionShape {
    match (lhs_shape, rhs_shape) {
        (ExpressionShape::Scalar, ExpressionShape::Scalar) => ExpressionShape::Scalar,
        (ExpressionShape::Vector(n), ExpressionShape::Scalar) => ExpressionShape::Vector(n),
        (ExpressionShape::Matrix(r, c), ExpressionShape::Scalar) => ExpressionShape::Matrix(r, c),
        _ => ExpressionShape::Other,
    }
}

fn infer_binary_shape(
    op: &rumoca_core::OpBinary,
    lhs_shape: ExpressionShape,
    rhs_shape: ExpressionShape,
) -> ExpressionShape {
    match op {
        rumoca_core::OpBinary::Add
        | rumoca_core::OpBinary::Sub
        | rumoca_core::OpBinary::AddElem
        | rumoca_core::OpBinary::SubElem
        | rumoca_core::OpBinary::MulElem
        | rumoca_core::OpBinary::DivElem
        | rumoca_core::OpBinary::ExpElem => combine_elementwise_shapes(lhs_shape, rhs_shape),
        rumoca_core::OpBinary::Mul => combine_mul_shapes(lhs_shape, rhs_shape),
        rumoca_core::OpBinary::Div | rumoca_core::OpBinary::Exp => {
            infer_scalar_rhs_shape(lhs_shape, rhs_shape)
        }
        rumoca_core::OpBinary::Eq
        | rumoca_core::OpBinary::Neq
        | rumoca_core::OpBinary::Lt
        | rumoca_core::OpBinary::Le
        | rumoca_core::OpBinary::Gt
        | rumoca_core::OpBinary::Ge
        | rumoca_core::OpBinary::And
        | rumoca_core::OpBinary::Or
        | rumoca_core::OpBinary::Assign
        | rumoca_core::OpBinary::Empty => ExpressionShape::Scalar,
    }
}

pub(crate) fn infer_expression_shape(
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> ExpressionShape {
    match expr {
        ast::Expression::Terminal { .. } => ExpressionShape::Scalar,
        ast::Expression::ComponentReference(cr) => infer_component_ref_shape(cr, prefix, ctx),
        ast::Expression::Unary { rhs, .. } | ast::Expression::Parenthesized { inner: rhs, .. } => {
            infer_expression_shape(rhs, prefix, ctx)
        }
        ast::Expression::Binary { op, lhs, rhs, .. } => {
            let lhs_shape = infer_expression_shape(lhs, prefix, ctx);
            let rhs_shape = infer_expression_shape(rhs, prefix, ctx);
            infer_binary_shape(op, lhs_shape, rhs_shape)
        }
        ast::Expression::FunctionCall { comp, args, .. } => {
            if let Some(dims) = infer_call_result_dims(expr, prefix, ctx) {
                expression_shape_from_dims(&dims)
            } else if is_size_operator(comp)
                && let [argument] = args.as_slice()
            {
                infer_expression_ndims(argument, prefix, ctx)
                    .and_then(|rank| i64::try_from(rank).ok())
                    .map_or(ExpressionShape::Other, ExpressionShape::Vector)
            } else if is_reduction_operator(comp) {
                ExpressionShape::Scalar
            } else {
                infer_array_builtin_shape(comp, args, prefix, ctx)
            }
        }
        ast::Expression::If {
            branches,
            else_branch,
            ..
        } => {
            let else_shape = infer_expression_shape(else_branch, prefix, ctx);
            if branches
                .iter()
                .all(|(_, expr)| infer_expression_shape(expr, prefix, ctx) == else_shape)
            {
                else_shape
            } else {
                ExpressionShape::Other
            }
        }
        ast::Expression::Array { elements, kind, .. } => {
            if kind.concatenation_axis().is_some() {
                ExpressionShape::Other
            } else if elements
                .iter()
                .all(|e| infer_expression_shape(e, prefix, ctx) == ExpressionShape::Scalar)
            {
                ExpressionShape::Vector(elements.len() as i64)
            } else {
                ExpressionShape::Other
            }
        }
        ast::Expression::Range { .. }
        | ast::Expression::FieldAccess { .. }
        | ast::Expression::Tuple { .. }
        | ast::Expression::ArrayComprehension { .. }
        | ast::Expression::ArrayIndex { .. }
        | ast::Expression::NamedArgument { .. }
        | ast::Expression::Modification { .. }
        | ast::Expression::ClassModification { .. }
        | ast::Expression::Empty { .. } => ExpressionShape::Other,
    }
}

/// Infer the exact result shape of the predefined array operators whose shape
/// is fixed by MLS §10.3.5.
///
/// Type checking owns rejection of invalid operands. Equation flattening only
/// consumes a shape when the operands themselves prove the operator's complete
/// dimensional precondition; otherwise it deliberately remains unknown.
fn infer_array_builtin_shape(
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> ExpressionShape {
    if comp.parts.len() != 1 {
        return ExpressionShape::Other;
    }
    let Some(function) = rumoca_core::BuiltinFunction::from_name(&comp.parts[0].ident.text) else {
        return ExpressionShape::Other;
    };
    // MLS §5.3: a user's own function of the same name is not the built-in
    // and has no shape from these rules.
    if ctx
        .predefined_intrinsics
        .shadowed(function, &comp.parts[0].ident.text, comp.target_def_id())
    {
        return ExpressionShape::Other;
    }
    let shapes = args
        .iter()
        .map(|argument| infer_expression_shape(argument, prefix, ctx))
        .collect::<Vec<_>>();
    match (function, shapes.as_slice()) {
        // MLS §3.7.4 and §3.7.5: `der(expr)` and `pre(y)` of an array apply
        // element-wise, so the result has the operand's shape.
        (rumoca_core::BuiltinFunction::Der | rumoca_core::BuiltinFunction::Pre, [shape]) => *shape,
        (
            rumoca_core::BuiltinFunction::Cross,
            [ExpressionShape::Vector(3), ExpressionShape::Vector(3)],
        ) => ExpressionShape::Vector(3),
        (rumoca_core::BuiltinFunction::Skew, [ExpressionShape::Vector(3)]) => {
            ExpressionShape::Matrix(3, 3)
        }
        (
            rumoca_core::BuiltinFunction::OuterProduct,
            [
                ExpressionShape::Vector(rows),
                ExpressionShape::Vector(columns),
            ],
        ) => ExpressionShape::Matrix(*rows, *columns),
        (rumoca_core::BuiltinFunction::Diagonal, [ExpressionShape::Vector(extent)]) => {
            ExpressionShape::Matrix(*extent, *extent)
        }
        (rumoca_core::BuiltinFunction::Transpose, [ExpressionShape::Matrix(rows, columns)]) => {
            ExpressionShape::Matrix(*columns, *rows)
        }
        (rumoca_core::BuiltinFunction::Symmetric, [ExpressionShape::Matrix(rows, columns)])
            if rows == columns =>
        {
            ExpressionShape::Matrix(*rows, *columns)
        }
        (rumoca_core::BuiltinFunction::Cat, [_, operands @ ..]) => {
            literal_axis(&args[0]).map_or(ExpressionShape::Other, |axis| cat_shape(axis, operands))
        }
        _ => ExpressionShape::Other,
    }
}

/// An integer literal `cat` axis, or `None`.
fn literal_axis(expression: &ast::Expression) -> Option<i64> {
    match expression {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedInteger,
            token,
            ..
        } => token.text.parse().ok(),
        _ => None,
    }
}

/// MLS §10.4.2: `cat(k, A, B, ..)` sums the operands' extents along axis
/// `k` and requires every other extent to agree. One operand of unknown
/// shape leaves the result unknown, never a partial sum.
fn cat_shape(axis: i64, operands: &[ExpressionShape]) -> ExpressionShape {
    let Some((first, rest)) = operands.split_first() else {
        return ExpressionShape::Other;
    };
    rest.iter()
        .try_fold(*first, |shape, operand| match (axis, shape, *operand) {
            (1, ExpressionShape::Vector(a), ExpressionShape::Vector(b)) => {
                Some(ExpressionShape::Vector(a.checked_add(b)?))
            }
            (1, ExpressionShape::Matrix(r1, c), ExpressionShape::Matrix(r2, c2)) if c == c2 => {
                Some(ExpressionShape::Matrix(r1.checked_add(r2)?, c))
            }
            (2, ExpressionShape::Matrix(r, c1), ExpressionShape::Matrix(r2, c2)) if r == r2 => {
                Some(ExpressionShape::Matrix(r, c1.checked_add(c2)?))
            }
            _ => None,
        })
        .filter(|shape| {
            matches!(
                (axis, shape),
                (1, ExpressionShape::Vector(_)) | (1 | 2, ExpressionShape::Matrix(_, _))
            )
        })
        .unwrap_or(ExpressionShape::Other)
}

fn is_size_operator(comp: &ast::ComponentReference) -> bool {
    comp.root_def_id().is_none()
        && comp.parts.len() == 1
        && comp.parts[0].ident.text.as_ref() == "size"
}

fn infer_call_result_dims(
    expression: &ast::Expression,
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> Option<Vec<i64>> {
    if let ast::Expression::Parenthesized { inner, .. } = expression {
        return infer_call_result_dims(inner, prefix, ctx);
    }
    let ast::Expression::FunctionCall { comp, .. } = expression else {
        return None;
    };
    infer_constructor_dims(expression, prefix, ctx).or_else(|| {
        ctx.function_result_shapes
            .dimensions(comp.target_def_id())
            .map(<[i64]>::to_vec)
    })
}

fn infer_expression_ndims(
    expression: &ast::Expression,
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> Option<usize> {
    if let Some(dims) = infer_call_result_dims(expression, prefix, ctx) {
        return Some(dims.len());
    }
    if let ast::Expression::ComponentReference(reference) = expression {
        return infer_component_ref_dims(reference, prefix, ctx).map(|dims| dims.len());
    }
    match infer_expression_shape(expression, prefix, ctx) {
        ExpressionShape::Scalar => Some(0),
        ExpressionShape::Vector(_) => Some(1),
        ExpressionShape::Matrix(_, _) => Some(2),
        ExpressionShape::Other => None,
    }
}

fn shape_scalar_size(shape: ExpressionShape) -> Option<usize> {
    match shape {
        ExpressionShape::Scalar => Some(1),
        ExpressionShape::Vector(n) => Some(n.max(0) as usize),
        ExpressionShape::Matrix(r, c) => {
            Some((r.max(0) as usize).saturating_mul(c.max(0) as usize))
        }
        ExpressionShape::Other => None,
    }
}

fn dims_scalar_size(dims: &[i64]) -> usize {
    if dims.is_empty() {
        1
    } else {
        dims.iter()
            .fold(1usize, |acc, d| acc.saturating_mul((*d).max(0) as usize))
    }
}

/// Infer scalar equation count for a simple equation without expanding it.
///
/// This preserves array equations as single residuals while still carrying scalar
/// size information for balance checking.
pub(crate) fn infer_simple_equation_scalar_count(
    lhs: &ast::Expression,
    rhs: &ast::Expression,
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> usize {
    // A receiver tuple counts by its receivers, whether one call or a tuple of
    // one value per receiver defines them (#1017).
    let defines_each_receiver = |elements: &[ast::Expression]| match rhs {
        ast::Expression::FunctionCall { .. } => true,
        _ => tuple_receiver_elements(rhs).is_some_and(|values| values.len() == elements.len()),
    };
    if let Some(elements) = tuple_receiver_elements(lhs)
        && defines_each_receiver(elements)
        && let Some(count) = tuple_receiver_scalar_count(elements, prefix, ctx)
    {
        return count;
    }
    // MLS §10.6.1: either side's complete result shape establishes the
    // equation cardinality, including ranks beyond vectors and matrices.
    for expression in [lhs, rhs] {
        if let Some(dims) = infer_call_result_dims(expression, prefix, ctx) {
            return dims_scalar_size(&dims);
        }
    }
    let lhs_shape = infer_expression_shape(lhs, prefix, ctx);
    let rhs_shape = infer_expression_shape(rhs, prefix, ctx);

    if let Some(size) = shape_scalar_size(combine_elementwise_shapes(lhs_shape, rhs_shape)) {
        return size;
    }

    // Prefer LHS shape when available (equation result shape is usually driven by LHS).
    if let Some(size) = shape_scalar_size(lhs_shape)
        && size != 1
    {
        return size;
    }
    if let Some(size) = shape_scalar_size(rhs_shape)
        && size != 1
    {
        return size;
    }

    // Fallback to array-reference dimensional metadata.
    if let Some(array_ref) = find_array_refs_needing_expansion(lhs, prefix, ctx).first() {
        return dims_scalar_size(&array_ref.dims);
    }
    1
}

pub(crate) fn is_tuple_receiver_equation_lhs(expression: &ast::Expression) -> bool {
    tuple_receiver_elements(expression).is_some()
}

fn tuple_receiver_elements(expression: &ast::Expression) -> Option<&[ast::Expression]> {
    match expression {
        ast::Expression::Tuple { elements, .. } => Some(elements),
        ast::Expression::Parenthesized { inner, .. } => tuple_receiver_elements(inner),
        _ => None,
    }
}

/// Count the individual receiving values of an MLS §12.4.3 tuple equation.
///
/// A result tuple has no tensor shape of its own: its scalar equation count is
/// the sum of the declared shapes of its retained receivers. Omitted slots add
/// no equation. The DAE phase separately proves that each shape agrees with
/// the corresponding function result before constructing result projections.
fn tuple_receiver_scalar_count(
    elements: &[ast::Expression],
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> Option<usize> {
    elements.iter().try_fold(0usize, |count, element| {
        if matches!(element, ast::Expression::Empty { .. }) {
            return Some(count);
        }
        let size =
            shape_scalar_size(infer_expression_shape(element, prefix, ctx)).or_else(|| {
                find_array_refs_needing_expansion(element, prefix, ctx)
                    .first()
                    .map(|reference| dims_scalar_size(&reference.dims))
            })?;
        count.checked_add(size)
    })
}

pub(crate) fn infer_simple_equation_dims(
    lhs: &ast::Expression,
    rhs: &ast::Expression,
    prefix: &ast::QualifiedName,
    ctx: &Context,
    scalar_count: usize,
) -> Option<Vec<i64>> {
    let candidates = [
        infer_call_result_dims(lhs, prefix, ctx),
        infer_call_result_dims(rhs, prefix, ctx),
        dims_for_shape(infer_expression_shape(lhs, prefix, ctx)),
        dims_for_shape(infer_expression_shape(rhs, prefix, ctx)),
        find_array_refs_needing_expansion(lhs, prefix, ctx)
            .first()
            .map(|array_ref| array_ref.dims.clone()),
        find_array_refs_needing_expansion(rhs, prefix, ctx)
            .first()
            .map(|array_ref| array_ref.dims.clone()),
    ];
    candidates
        .into_iter()
        .flatten()
        .find(|dims| dims_scalar_size(dims) == scalar_count)
        .or_else(|| i64::try_from(scalar_count).ok().map(|count| vec![count]))
}

/// The dimensions of a simple equation that is provably an array equation of
/// one element: either side's shape is the equation's shape (MLS §10.6.1).
pub(crate) fn one_element_array_dims(
    lhs: &ast::Expression,
    rhs: &ast::Expression,
    prefix: &ast::QualifiedName,
    ctx: &Context,
) -> Option<Vec<i64>> {
    [lhs, rhs]
        .into_iter()
        .filter_map(|side| dims_for_shape(infer_expression_shape(side, prefix, ctx)))
        .find(|dims| dims_scalar_size(dims) == 1)
}

fn dims_for_shape(shape: ExpressionShape) -> Option<Vec<i64>> {
    match shape {
        ExpressionShape::Scalar | ExpressionShape::Other => None,
        ExpressionShape::Vector(count) => Some(vec![count]),
        ExpressionShape::Matrix(rows, columns) => Some(vec![rows, columns]),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;

    const CONSTRUCTOR_IDENTITIES: [(&str, u32); 5] = [
        ("zeros", 1001),
        ("ones", 1002),
        ("fill", 1003),
        ("identity", 1004),
        ("linspace", 1005),
    ];

    fn constructor_context() -> Context {
        let mut tree = ast::ClassTree::new();
        for (name, id) in CONSTRUCTOR_IDENTITIES {
            tree.scope_tree.add_predefined_member(
                rumoca_core::ComponentPath::from_flat_path(name),
                rumoca_core::DefId::new(u64::from(id)),
            );
        }
        let mut ctx = Context::new();
        ctx.predefined_intrinsics = rumoca_ir_ast::ClassDefIndex::from_tree(&tree)
            .predefined()
            .intrinsics();
        ctx
    }

    fn integer(value: i64) -> ast::Expression {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedInteger,
            token: rumoca_core::Token {
                text: Arc::from(value.to_string()),
                ..rumoca_core::Token::default()
            },
            span: rumoca_core::Span::DUMMY,
        }
    }

    fn range(start: i64, end: i64) -> ast::Expression {
        ast::Expression::Range {
            start: Arc::new(integer(start)),
            step: None,
            end: Arc::new(integer(end)),
            span: rumoca_core::Span::DUMMY,
        }
    }

    fn component_reference(name: &str) -> ast::ComponentReference {
        ast::ComponentReference {
            local: false,
            parts: vec![ast::ComponentRefPart {
                ident: rumoca_core::Token {
                    text: Arc::from(name),
                    ..rumoca_core::Token::default()
                },
                subs: None,
                def_id: None,
            }],
            span: rumoca_core::Span::DUMMY,
            qualified_display_name: None,
        }
    }

    fn reference(name: &str) -> ast::Expression {
        ast::Expression::ComponentReference(component_reference(name))
    }

    fn function_call(name: &str, args: Vec<ast::Expression>) -> ast::Expression {
        let mut comp = component_reference(name);
        comp.parts[0].def_id = CONSTRUCTOR_IDENTITIES.iter().find_map(|(builtin, id)| {
            (*builtin == name).then(|| rumoca_core::DefId::new(u64::from(*id)))
        });
        ast::Expression::FunctionCall {
            comp,
            args,
            is_partial_application: false,
            span: rumoca_core::Span::DUMMY,
        }
    }

    fn sliced_reference(range: ast::Expression) -> ast::ComponentReference {
        ast::ComponentReference {
            local: false,
            parts: vec![ast::ComponentRefPart {
                ident: rumoca_core::Token {
                    text: Arc::from("w"),
                    ..rumoca_core::Token::default()
                },
                subs: Some(vec![ast::Subscript::Expression(range)]),
                def_id: None,
            }],
            span: rumoca_core::Span::DUMMY,
            qualified_display_name: None,
        }
    }

    #[test]
    fn range_expression_subscript_preserves_rank_and_selected_cardinality() {
        let cr = sliced_reference(range(2, 5));
        let projected = project_component_dims_by_subscripts(
            &[10],
            &cr,
            &ast::QualifiedName::new(),
            &Context::new(),
        );

        assert_eq!(projected, Some(vec![4]));
    }

    #[test]
    fn empty_range_expression_subscript_preserves_zero_length_dimension() {
        let cr = sliced_reference(range(5, 2));
        let projected = project_component_dims_by_subscripts(
            &[10],
            &cr,
            &ast::QualifiedName::new(),
            &Context::new(),
        );

        assert_eq!(projected, Some(vec![0]));
    }

    #[test]
    fn unknown_range_cardinality_declines_exact_shape_inference() {
        let cr = sliced_reference(ast::Expression::Range {
            start: Arc::new(integer(1)),
            step: None,
            end: Arc::new(reference("n")),
            span: rumoca_core::Span::DUMMY,
        });

        assert_eq!(
            project_component_dims_by_subscripts(
                &[10],
                &cr,
                &ast::QualifiedName::new(),
                &Context::new(),
            ),
            None
        );
    }

    #[test]
    fn unresolved_component_dimensions_are_not_invented_as_scalar() {
        assert_eq!(
            infer_component_ref_shape(
                &component_reference("missing"),
                &ast::QualifiedName::new(),
                &Context::new(),
            ),
            ExpressionShape::Other
        );
    }

    #[test]
    fn declared_scalar_references_preserve_array_equation_cardinality() {
        let source = r#"
model ScalarElements
  parameter Real radius = 1;
  Real s, w, z;
equation
  {s, w, z} = {1, 2, radius*radius};
end ScalarElements;
"#;
        let parsed = rumoca_phase_parse::parse_to_ast(source, "scalar_elements.mo").unwrap();
        let mut tree = ast::ClassTree::from_parsed(parsed);
        tree.source_map.add("scalar_elements.mo", source);
        let tree = rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree))
            .unwrap()
            .into_inner();
        let mut overlay =
            rumoca_phase_instantiate::instantiate_model(&tree, "ScalarElements").unwrap();
        rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, "ScalarElements").unwrap();
        let flat = crate::flatten_ref(&tree, &overlay, "ScalarElements").unwrap();

        assert_eq!(flat.equations.len(), 1);
        assert_eq!(flat.equations[0].scalar_count, 3);
        assert_eq!(flat.structured_equations.len(), 1);
    }

    #[test]
    fn one_argument_size_of_vector_has_vector_shape_with_one_element() {
        let mut ctx = Context::new();
        ctx.values.dimensions_mut().insert("v".to_string(), vec![4]);

        assert_eq!(
            infer_expression_shape(
                &function_call("size", vec![reference("v")]),
                &ast::QualifiedName::new(),
                &ctx,
            ),
            ExpressionShape::Vector(1)
        );
    }

    #[test]
    fn one_argument_size_of_matrix_has_vector_shape_with_two_elements() {
        let mut ctx = Context::new();
        ctx.values
            .dimensions_mut()
            .insert("m".to_string(), vec![3, 5]);

        assert_eq!(
            infer_expression_shape(
                &function_call("size", vec![reference("m")]),
                &ast::QualifiedName::new(),
                &ctx,
            ),
            ExpressionShape::Vector(2)
        );
    }

    #[test]
    fn cross_proves_three_vector_equation_cardinality() {
        let mut ctx = Context::new();
        for name in ["r", "f", "ta", "tb"] {
            ctx.values
                .dimensions_mut()
                .insert(name.to_string(), vec![3]);
        }
        let cross = function_call("cross", vec![reference("r"), reference("f")]);
        let torque_sum = ast::Expression::Binary {
            op: rumoca_core::OpBinary::Add,
            lhs: Arc::new(ast::Expression::Binary {
                op: rumoca_core::OpBinary::Add,
                lhs: Arc::new(reference("ta")),
                rhs: Arc::new(reference("tb")),
                span: rumoca_core::Span::DUMMY,
            }),
            rhs: Arc::new(cross),
            span: rumoca_core::Span::DUMMY,
        };

        assert_eq!(
            infer_simple_equation_scalar_count(
                &reference("unresolved_lhs"),
                &torque_sum,
                &ast::QualifiedName::new(),
                &ctx,
            ),
            3
        );
    }

    #[test]
    fn cross_shape_is_not_invented_for_non_three_vectors() {
        let mut ctx = Context::new();
        ctx.values.dimensions_mut().insert("x".to_string(), vec![2]);
        ctx.values.dimensions_mut().insert("y".to_string(), vec![2]);

        assert_eq!(
            infer_expression_shape(
                &function_call("cross", vec![reference("x"), reference("y")]),
                &ast::QualifiedName::new(),
                &ctx,
            ),
            ExpressionShape::Other
        );
    }

    #[test]
    fn constructor_equations_preserve_all_axes_and_empty_extents() {
        let mut ctx = constructor_context();
        ctx.values.integers_mut().insert("joint.n".to_owned(), 3);
        ctx.values
            .dimensions_mut()
            .insert("joint.v".to_owned(), vec![4]);
        let prefix = ast::QualifiedName::from_dotted("joint");
        let cases = [
            (function_call("zeros", vec![reference("n")]), vec![3]),
            (
                function_call("ones", vec![integer(2), integer(3)]),
                vec![2, 3],
            ),
            (
                function_call("zeros", vec![integer(2), integer(3), integer(4)]),
                vec![2, 3, 4],
            ),
            (function_call("identity", vec![integer(3)]), vec![3, 3]),
            (
                function_call("linspace", vec![integer(1), integer(7), integer(4)]),
                vec![4],
            ),
            (
                function_call("fill", vec![integer(7), integer(2), integer(3)]),
                vec![2, 3],
            ),
            (
                function_call("fill", vec![reference("v"), integer(2), integer(3)]),
                vec![2, 3, 4],
            ),
            (
                function_call(
                    "fill",
                    vec![
                        function_call("zeros", vec![integer(3), integer(4)]),
                        integer(2),
                    ],
                ),
                vec![2, 3, 4],
            ),
            (
                function_call("zeros", vec![integer(2), integer(0), integer(4)]),
                vec![2, 0, 4],
            ),
        ];
        for (constructor, dims) in cases {
            for (lhs, rhs) in [
                (&constructor, &reference("unknown")),
                (&reference("unknown"), &constructor),
            ] {
                let count = infer_simple_equation_scalar_count(lhs, rhs, &prefix, &ctx);
                assert_eq!(
                    count,
                    dims.iter().product::<i64>() as usize,
                    "{constructor:?}"
                );
                assert_eq!(
                    infer_simple_equation_dims(lhs, rhs, &prefix, &ctx, count),
                    Some(dims.clone()),
                    "{constructor:?}"
                );
            }
        }
    }

    #[test]
    fn constructors_do_not_invent_unknown_or_invalid_dimensions() {
        let prefix = ast::QualifiedName::new();
        let ctx = constructor_context();
        for expression in [
            function_call("zeros", vec![]),
            function_call("ones", vec![integer(-1)]),
            function_call("zeros", vec![reference("missing")]),
            function_call("fill", vec![integer(1)]),
            function_call("fill", vec![reference("unknown_shape"), integer(0)]),
            function_call("identity", vec![integer(2), integer(3)]),
            function_call("linspace", vec![integer(1), integer(7), integer(1)]),
        ] {
            assert_eq!(infer_constructor_dims(&expression, &prefix, &ctx), None);
        }
        let mut comp = component_reference("zeros");
        comp.parts[0].def_id = Some(rumoca_core::DefId::new(123));
        let user_function = ast::Expression::FunctionCall {
            comp,
            args: vec![integer(3)],
            is_partial_application: false,
            span: rumoca_core::Span::DUMMY,
        };
        assert_eq!(infer_constructor_dims(&user_function, &prefix, &ctx), None);
    }

    #[test]
    fn constructor_shape_follows_predefined_identity_instead_of_display() {
        let mut expression = function_call("zeros", vec![integer(3)]);
        let ast::Expression::FunctionCall { comp, .. } = &mut expression else {
            unreachable!("test constructs a function call");
        };
        comp.parts[0].ident.text = Arc::from("display_name");
        assert_eq!(
            infer_constructor_dims(
                &expression,
                &ast::QualifiedName::new(),
                &constructor_context()
            ),
            Some(vec![3]),
        );
    }

    #[test]
    fn constructor_operands_do_not_turn_dot_product_into_vector_equation() {
        let dot = ast::Expression::Binary {
            op: rumoca_core::OpBinary::Mul,
            lhs: Arc::new(function_call("ones", vec![integer(3)])),
            rhs: Arc::new(function_call("ones", vec![integer(3)])),
            span: rumoca_core::Span::DUMMY,
        };
        assert_eq!(
            infer_simple_equation_scalar_count(
                &dot,
                &integer(3),
                &ast::QualifiedName::new(),
                &constructor_context(),
            ),
            1
        );
    }
}
