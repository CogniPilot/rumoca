// SPDX-License-Identifier: Apache-2.0
//! One opt-in compact schedule for a whole dense Real product. Admission reads
//! the DAE before projecting either operand. Only direct local arrays can be
//! read, and the written object must be distinct. Each cell keeps the original
//! positive-zero seed, multiply then add, and the increasing contracted index.
//! Ordinary checked GALEC and Solve loops carry the resulting schedule.

pub(super) mod mixed;

use super::*;
use gast::{BinaryOp, Expression, ForLoop, Name, RefPart, Reference, Spanned, Statement};

const WIDTH: u32 = 3;

struct Product<'dae> {
    operands: [dae::ExprId<'dae>; 2],
    left: RefPart,
    right: RefPart,
    transposed: bool,
    rows: u32,
    columns: u32,
    terms: u32,
}

impl Product<'_> {
    fn tileable(&self) -> bool {
        self.rows.is_multiple_of(WIDTH) && self.columns.is_multiple_of(WIDTH)
    }
}

fn operand<'dae>(
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
    id: dae::ExprId<'dae>,
    shape: [u32; 2],
) -> Option<RefPart> {
    let node = lowerer.view.expression(id)?;
    if !matches!(
        node.operation(),
        dae::ExpressionOperation::FunctionValue { .. }
            | dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(_))
    ) || node.value_type().dimensions() != shape
        || node.value_type().scalar_type() != dae::ScalarType::Real
    {
        return None;
    }
    let Expression::Ref(source) = lowerer.direct_whole_aggregate_reference(id).ok()?? else {
        return None;
    };
    let (declared, scalar) = whole_array_move::declared_shape(lowerer, &source)?;
    let Reference::Local(part) = source else {
        return None;
    };
    (part.subscripts.is_empty() && declared == shape && scalar == gast::ScalarType::Real)
        .then_some(part)
}

fn admitted<'dae>(
    assignment: &TensorAssignment<'_, 'dae>,
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
) -> Option<Product<'dae>> {
    let [rows, columns] = *assignment.target_type.dimensions() else {
        return None;
    };
    if assignment.record_field.is_some()
        || assignment.target_type.scalar_type() != dae::ScalarType::Real
        || rows == 0
        || columns == 0
        || !lowerer.pending_prefix_statements.is_empty()
    {
        return None;
    }
    let node = lowerer.view.expression(assignment.expression)?;
    let dae::ExpressionOperation::Binary {
        operator: dae::BinaryOperator::Multiply,
        lhs,
        rhs,
    } = node.operation()
    else {
        return None;
    };
    let [_, terms] = *lowerer.view.expression(lhs)?.value_type().dimensions() else {
        return None;
    };
    if terms == 0 || node.value_type().dimensions() != [rows, columns] {
        return None;
    }
    let left = operand(lowerer, lhs, [rows, terms])?;
    let (right_id, transposed) = match lowerer.view.expression(rhs)?.operation() {
        dae::ExpressionOperation::Builtin {
            builtin: dae::PureBuiltin::Transpose,
            arguments,
        } => (arguments.get(0)?, true),
        _ => (rhs, false),
    };
    let shape = if transposed {
        [columns, terms]
    } else {
        [terms, columns]
    };
    let right = operand(lowerer, right_id, shape)?;
    // Both tiling and scoped scalar expansion seed each cell with +0.0.
    // Match the portable decision on the original operands, including transpose.
    if !lowerer.materializes_contraction(lhs, rhs) {
        return None;
    }
    if [&left.name, &right.name]
        .into_iter()
        .any(|name| name.lexeme() == assignment.target.lexeme())
    {
        return None;
    }
    Some(Product {
        operands: [lhs, right_id],
        left,
        right,
        transposed,
        rows,
        columns,
        terms,
    })
}

fn index(name: &Name, offset: u32) -> Expression {
    let base = Expression::Ref(Reference::local(name.clone()));
    if offset == 0 {
        base
    } else {
        Expression::binary(BinaryOp::Add, base, Expression::Integer(i64::from(offset)))
    }
}

fn read(source: &RefPart, i: Expression, j: Expression) -> Expression {
    Expression::Ref(Reference::Local(RefPart {
        subscripts: vec![i, j],
        ..source.clone()
    }))
}

fn store(target: Reference, value: Expression, span: Span) -> Spanned<Statement> {
    Spanned::new(Statement::Assignment { target, value }, span)
}

fn bounded(
    iterator: Name,
    last: u32,
    stride: u32,
    body: Vec<Spanned<Statement>>,
    span: Span,
) -> Spanned<Statement> {
    Spanned::new(
        Statement::for_loop(ForLoop::new(
            Some(iterator),
            Expression::Integer(1),
            (last > 1 && stride != 1).then_some(Expression::Integer(i64::from(stride))),
            Expression::Integer(i64::from(last)),
            body,
        )),
        span,
    )
}

pub(super) fn lower<'dae>(
    assignment: &TensorAssignment<'_, 'dae>,
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
) -> Option<LoweredTensorAssignment> {
    let product = admitted(assignment, lowerer)?;
    product
        .tileable()
        .then(|| tile(assignment, lowerer, &product))
}

fn tile<'dae>(
    assignment: &TensorAssignment<'_, 'dae>,
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
    product: &Product<'dae>,
) -> LoweredTensorAssignment {
    let span = assignment.span;
    let [row, column, term] = ["row", "column", "term"].map(|axis| {
        Name::ident(format!(
            "rumoca_tile_{}_{}_{axis}",
            lowerer.temporary_namespace, lowerer.temporary_counter
        ))
    });
    // The strided writes cover all cells, but GALEC's definite-assignment
    // proof recognizes unit-stride axes. Define the destination first. It
    // is a separate local, unobservable until the assignment completes.
    let zero = store(
        Reference::Local(RefPart {
            name: assignment.target.clone(),
            subscripts: vec![index(&row, 0), index(&column, 0)],
            span,
        }),
        Expression::Real(0.0),
        span,
    );
    let line = bounded(column.clone(), product.columns, 1, vec![zero], span);
    let init = bounded(row.clone(), product.rows, 1, vec![line], span);
    let mut seeds = Vec::new();
    let mut updates = Vec::new();
    let mut results = Vec::new();
    for i in 0..WIDTH {
        for j in 0..WIDTH {
            let accumulator = Reference::local(
                lowerer.declare_contraction_accumulator(gast::ScalarType::Real, span),
            );
            seeds.push(store(accumulator.clone(), Expression::Real(0.0), span));
            let a = read(&product.left, index(&row, i), index(&term, 0));
            let b = if product.transposed {
                read(&product.right, index(&column, j), index(&term, 0))
            } else {
                read(&product.right, index(&term, 0), index(&column, j))
            };
            let sum = Expression::Ref(accumulator.clone());
            let next = Expression::binary(
                BinaryOp::Add,
                sum.clone(),
                Expression::binary(BinaryOp::Mul, a, b),
            );
            updates.push(store(accumulator, next, span));
            let destination = Reference::Local(RefPart {
                name: assignment.target.clone(),
                subscripts: vec![index(&row, i), index(&column, j)],
                span,
            });
            results.push(store(destination, sum, span));
        }
    }
    seeds.push(bounded(term, product.terms, 1, updates, span));
    seeds.extend(results);
    // Last base is extent - 2. The largest index is therefore exactly extent.
    let inner = bounded(column, product.columns - (WIDTH - 1), WIDTH, seeds, span);
    let outer = bounded(row, product.rows - (WIDTH - 1), WIDTH, vec![inner], span);
    LoweredTensorAssignment {
        before: vec![init],
        nested: Some(outer),
    }
}
