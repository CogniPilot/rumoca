// SPDX-License-Identifier: Apache-2.0
//! Bounded representation selection over an entire straight-line helper.
//! The caller supplies choices only. DAE identities, shapes and producer
//! order are reconstructed before emitting any replacement statement.
use super::*;
use crate::{ProductChoice, ProductOperation, ProductPlan, ProductSite, product_error};

const MAX_SITES: usize = 8;
const MAX_SCALAR_STATEMENTS: u32 = 128;

struct OrderedSite<'dae> {
    definition: dae::FunctionDefinitionView<'dae>,
    assignment: TensorAssignment<'dae, 'dae>,
    product: Option<Product<'dae>>,
    site: ProductSite,
}

fn producer<'dae>(
    view: dae::DaeView<'dae>,
    operand: dae::ExprId<'dae>,
    prior: &[OrderedSite<'dae>],
) -> Option<Option<usize>> {
    match view.expression(operand)?.operation() {
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(_)) => {
            Some(None)
        }
        dae::ExpressionOperation::FunctionValue { definition, .. } => prior
            .iter()
            .position(|site| site.definition.id() == definition.id())
            .map(Some),
        _ => None,
    }
}

// A bridge reads whole direct matrices and writes a fresh matrix. It keeps
// its ordinary checked assignment, including the original operand order.
fn bridge<'dae>(
    assignment: &TensorAssignment<'_, 'dae>,
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
) -> Option<(ProductOperation, [dae::ExprId<'dae>; 2])> {
    let [rows, columns] = *assignment.target_type.dimensions() else {
        return None;
    };
    let shape = [rows, columns];
    let node = lowerer.view.expression(assignment.expression)?;
    if shape.contains(&0)
        || assignment.target_type.scalar_type() != dae::ScalarType::Real
        || node.value_type().dimensions() != shape
        || node.value_type().scalar_type() != dae::ScalarType::Real
        || !lowerer.pending_prefix_statements.is_empty()
    {
        return None;
    }
    let dae::ExpressionOperation::Binary { operator, lhs, rhs } = node.operation() else {
        return None;
    };
    let operation = match operator {
        dae::BinaryOperator::Add => ProductOperation::Add(shape),
        dae::BinaryOperator::Subtract => ProductOperation::Subtract(shape),
        _ => return None,
    };
    for id in [lhs, rhs] {
        if operand(lowerer, id, shape)?.name.lexeme() == assignment.target.lexeme() {
            return None;
        }
    }
    Some((operation, [lhs, rhs]))
}

fn scalar_fits(product: &Product<'_>) -> bool {
    product
        .terms
        .checked_add(2)
        .and_then(|n| n.checked_mul(product.rows))
        .and_then(|n| n.checked_mul(product.columns))
        .is_some_and(|n| n <= MAX_SCALAR_STATEMENTS)
}

// Every pointwise site must feed a subsequent product directly.
fn bridges_consumed(ordered: &[OrderedSite<'_>]) -> bool {
    ordered.iter().enumerate().all(|(index, entry)| {
        entry.product.is_some()
            || ordered[index + 1..]
                .iter()
                .any(|later| later.product.is_some() && later.site.inputs.contains(&Some(index)))
    })
}

fn discover<'dae>(
    function: dae::FunctionView<'dae>,
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
    allow_tiles: bool,
) -> Option<Vec<OrderedSite<'dae>>> {
    let view = lowerer.view;
    let mut ordered = Vec::new();
    let mut targets = HashSet::new();
    for statement in function.statements() {
        let dae::FunctionStatementView::Assignment { definition } = statement else {
            return None;
        };
        // A later store to the same object could invalidate an SSA producer.
        if !targets.insert(definition.target()) {
            return None;
        }
        let target = function.values().find(|v| v.id() == definition.target())?;
        let assignment = TensorAssignment {
            target: value_name(target).ok()?,
            target_type: view.value_type(target.value_type())?,
            expression: definition.rhs(),
            span: definition.provenance().span(),
            record_field: None,
            aggregate: None,
        };
        let product = admitted(&assignment, lowerer);
        let (operation, [left, right]) = match &product {
            Some(p) => (
                ProductOperation::Multiply {
                    shape: [p.rows, p.terms, p.columns],
                    transpose_rhs: p.transposed,
                },
                p.operands,
            ),
            None => bridge(&assignment, lowerer)?,
        };
        let inputs = [
            producer(view, left, &ordered)?,
            producer(view, right, &ordered)?,
        ];
        // Don't absorb independent pointwise statements into the schedule.
        if product.is_none()
            && !inputs
                .iter()
                .flatten()
                .any(|&i| ordered[i].product.is_some())
        {
            return None;
        }
        let site = ProductSite {
            id: format!("f{}.d{}", function.id().index(), definition.id().ordinal()),
            inputs,
            operation,
            scalar: product.as_ref().is_some_and(scalar_fits),
            tiled: allow_tiles && product.as_ref().is_some_and(Product::tileable),
        };
        ordered.push(OrderedSite {
            definition,
            assignment,
            product,
            site,
        });
        if ordered.len() > MAX_SITES {
            // Lowering rejects an over-limit inventory before emission.
            return Some(ordered);
        }
    }
    (!ordered.is_empty() && bridges_consumed(&ordered)).then_some(ordered)
}

pub(in crate::lower::user_functions) fn lower<'dae>(
    function: dae::FunctionView<'dae>,
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
    plan: &mut ProductPlan<'_>,
) -> Result<Option<Vec<Spanned<Statement>>>, GalecTargetError> {
    let Some(ordered) = discover(function, lowerer, plan.allow_tiles) else {
        return Ok(None);
    };
    let base = plan.sites.len();
    let end = base + ordered.len();
    if end > MAX_SITES {
        return Err(product_error(format!(
            "expected at most {MAX_SITES} product sites across reachable helpers"
        )));
    }
    if !plan.choices.is_empty() && plan.choices.len() < end {
        return Err(product_error(format!(
            "expected at least {end} product choices, received {}",
            plan.choices.len()
        )));
    }
    let mut statements = Vec::new();
    for (index, mut entry) in ordered.into_iter().enumerate() {
        let choice = if plan.choices.is_empty() {
            ProductChoice::Portable
        } else {
            plan.choices[base + index]
        };
        emit(&entry, choice, lowerer, &mut statements)?;
        lowerer.finish_statement_group();
        // Producers are definition identities in this helper, never a
        // similarly numbered definition in another specialization.
        entry.site.inputs = entry.site.inputs.map(|input| input.map(|i| base + i));
        plan.sites.push(entry.site);
    }
    Ok(Some(statements))
}

fn emit<'dae>(
    entry: &OrderedSite<'dae>,
    choice: ProductChoice,
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
    statements: &mut Vec<Spanned<Statement>>,
) -> Result<(), GalecTargetError> {
    let assignment = &entry.assignment;
    match (choice, &entry.product) {
        (ProductChoice::Portable, _) => {
            return lower_function_assignment(lowerer.view, entry.definition, lowerer, statements);
        }
        (ProductChoice::Tiled, Some(product)) if entry.site.tiled => {
            let tiled = tile(assignment, lowerer, product);
            statements.extend(tiled.before);
            statements.extend(tiled.nested);
        }
        (ProductChoice::Scalar, Some(product)) if entry.site.scalar => {
            expand(assignment, product, lowerer, statements);
        }
        _ => {
            return Err(unsupported(
                "product-schedule",
                format!(
                    "{choice:?} is not admitted for {} with operation {:?}",
                    entry.site.id, entry.site.operation
                ),
                assignment.span,
            ));
        }
    }
    lowerer.remember_primitive_assignment(assignment.expression.index(), assignment.target.clone());
    Ok(())
}

fn literal(i: u32) -> Expression {
    Expression::Integer(i64::from(i))
}

fn scalar_term(product: &Product<'_>, i: u32, j: u32, k: u32) -> Expression {
    let left = read(&product.left, literal(i), literal(k));
    let (r, c) = if product.transposed { (j, k) } else { (k, j) };
    let right = read(&product.right, literal(r), literal(c));
    Expression::binary(BinaryOp::Mul, left, right)
}

fn expand<'dae>(
    assignment: &TensorAssignment<'_, 'dae>,
    product: &Product<'dae>,
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
    statements: &mut Vec<Spanned<Statement>>,
) {
    let span = assignment.span;
    let accumulator =
        Reference::local(lowerer.declare_contraction_accumulator(gast::ScalarType::Real, span));
    for i in 1..=product.rows {
        for j in 1..=product.columns {
            statements.push(store(accumulator.clone(), Expression::Real(0.0), span));
            for k in 1..=product.terms {
                let term = scalar_term(product, i, j, k);
                let sum =
                    Expression::binary(BinaryOp::Add, Expression::Ref(accumulator.clone()), term);
                statements.push(store(accumulator.clone(), sum, span));
            }
            let destination = Reference::Local(RefPart {
                name: assignment.target.clone(),
                subscripts: vec![literal(i), literal(j)],
                span,
            });
            statements.push(store(
                destination,
                Expression::Ref(accumulator.clone()),
                span,
            ));
        }
    }
}
