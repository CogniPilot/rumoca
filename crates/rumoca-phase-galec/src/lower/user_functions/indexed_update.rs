//! In-place projection of a function value's element writes.
//!
//! DAE keeps an indexed Modelica assignment as a compact tensor SSA node,
//! `ArrayUpdate(base, value, subscripts)`, so a branch of an MLS §11.5
//! conditional that runs several element writes in sequence leaves *one*
//! value per target: each write wraps the aggregate the previous one
//! produced. GALEC has no such value form — it owns statements — so the
//! projection has to unwrap that value back into the statement sequence it
//! stands for. Unwrapping only the outermost level keeps the branch's last
//! write and silently drops every earlier one, which is why the whole chain
//! is peeled here.

use super::*;
pub(super) use rumoca_phase_structural::preserves_function_target;
use rumoca_phase_structural::{InPlaceUpdates, RegionAxis, UpdateRegion};

pub(super) fn lower_indexed_function_update<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    target_type: &dae::ValueType,
    expression: dae::ExprId<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    span: Span,
) -> Result<Option<Vec<gast::Spanned<gast::Statement>>>, GalecTargetError> {
    if target_type.is_record() {
        return Ok(None);
    }
    let node = view
        .expression(expression)
        .expect("checked function assignment rhs resolves");
    if let dae::ExpressionOperation::Conditional(operands) = node.operation()
        && operands.len() == 3
    {
        return lower_conditional_indexed_function_update(
            view,
            target,
            target_type,
            operands,
            lowerer,
            span,
        );
    }
    lower_indexed_function_update_expression(view, target, expression, lowerer, span)
}

fn lower_conditional_indexed_function_update<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    target_type: &dae::ValueType,
    operands: dae::ExpressionOperands<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    span: Span,
) -> Result<Option<Vec<gast::Spanned<gast::Statement>>>, GalecTargetError> {
    let prefix_start = lowerer.pending_prefix_statements.len();
    let condition = lowerer.lower(
        operands
            .get(0)
            .expect("checked conditional update condition"),
    )?;
    require_boolean(&condition, span)?;

    let body_start = lowerer.pending_prefix_statements.len();
    let Some(updates) = lower_indexed_function_update_tree(
        view,
        target,
        target_type,
        operands.get(1).expect("checked conditional update value"),
        lowerer,
        span,
    )?
    else {
        lowerer.pending_prefix_statements.truncate(prefix_start);
        return Ok(None);
    };
    let mut body = lowerer.pending_prefix_statements.split_off(body_start);
    body.extend(updates);

    let else_start = lowerer.pending_prefix_statements.len();
    let fallback = operands
        .get(2)
        .expect("checked conditional update fallback");
    let else_body = match lower_indexed_function_update_tree(
        view,
        target,
        target_type,
        fallback,
        lowerer,
        span,
    )? {
        Some(updates) => {
            let mut statements = lowerer.pending_prefix_statements.split_off(else_start);
            statements.extend(updates);
            Some(statements)
        }
        None if preserves_function_target(view, target, fallback) => {
            lowerer.pending_prefix_statements.truncate(else_start);
            None
        }
        None => {
            lowerer.pending_prefix_statements.truncate(prefix_start);
            return Ok(None);
        }
    };
    Ok(Some(vec![gast::Spanned::new(
        gast::Statement::If(gast::IfStatement::new(
            vec![gast::IfBranch {
                condition: gast::Condition::Expression(condition.expression),
                body,
                span,
            }],
            else_body,
        )),
        span,
    )]))
}

fn lower_indexed_function_update_tree<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    target_type: &dae::ValueType,
    expression: dae::ExprId<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    span: Span,
) -> Result<Option<Vec<gast::Spanned<gast::Statement>>>, GalecTargetError> {
    if let dae::ExpressionOperation::Conditional(operands) = view
        .expression(expression)
        .expect("checked indexed update tree resolves")
        .operation()
        && operands.len() == 3
    {
        return lower_conditional_indexed_function_update(
            view,
            target,
            target_type,
            operands,
            lowerer,
            span,
        );
    }
    lower_indexed_function_update_expression(view, target, expression, lowerer, span)
}

/// Emit every element write one tensor SSA value stands for, in source order.
fn lower_indexed_function_update_expression<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    expression: dae::ExprId<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    span: Span,
) -> Result<Option<Vec<gast::Spanned<gast::Statement>>>, GalecTargetError> {
    // The proof is the shared structural one: this route only places and
    // prints the writes it admits.
    let Some(updates) = InPlaceUpdates::derive(view, target, expression) else {
        return Ok(None);
    };
    let target_type = updates.target_type();
    let scalar_type = scalar_type(
        target_type.scalar_type(),
        target.name().as_str(),
        target.declaration().span(),
    )?;
    let mut statements = Vec::new();
    for write in updates.in_execution_order() {
        let (value, subscripts, region) = (write.value, write.subscripts, write.region);
        // A later selector or RHS may call a function that faults. Keep each
        // write's prefixes at its own position, leaving the enclosing prefix
        // (for example a guard evaluation) for the caller.
        let prefix_start = lowerer.pending_prefix_statements.len();
        if !region.is_element() {
            let body = lower_region_write(
                lowerer,
                RegionWrite {
                    target: value_name(target)?,
                    region,
                    dimensions: target_type.dimensions(),
                    value,
                    scalar: scalar_type,
                    span,
                },
            )?;
            statements.extend(lowerer.pending_prefix_statements.split_off(prefix_start));
            statements.extend(body);
            continue;
        }
        let mut lowered_subscripts = Vec::with_capacity(subscripts.len());
        for (subscript, extent) in subscripts.iter().zip(target_type.dimensions()) {
            let dae::SubscriptView::Index { expression, .. } = subscript else {
                unreachable!("an element region has only index axes")
            };
            let index = lowerer.lower(expression)?.expression;
            if constant_integer(&index).is_none() {
                lowerer.prove_dynamic_index(&index, *extent, span)?;
            }
            lowered_subscripts.push(index);
        }
        let value = coerce(lowerer.lower(value)?, scalar_type, span)?;
        let body = lower_element_write(
            lowerer,
            ElementWrite {
                target: value_name(target)?,
                subscripts: &lowered_subscripts,
                dimensions: target_type.dimensions(),
                value,
                scalar: scalar_type,
                span,
            },
        )?;
        statements.extend(lowerer.pending_prefix_statements.split_off(prefix_start));
        statements.extend(body);
    }
    Ok(Some(statements))
}

/// One region write of a function-local aggregate, `target[s1, …, sn] := value`
/// with at least one range axis.
struct RegionWrite<'r, 'dae> {
    target: gast::Name,
    region: &'r UpdateRegion<'dae>,
    dimensions: &'r [u32],
    value: dae::ExprId<'dae>,
    scalar: gast::ScalarType,
    span: Span,
}

/// A direct aggregate RHS is one DAE call, before the projection loop even
/// exists. Materialize its owner at this write, after the selectors and
/// inside any enclosing guard. InPlaceUpdates proves the nonempty ranges and
/// unchanged reads. Leave lazy or element-dependent expressions to lower_at.
/// The existing call memo and assigned-value facts still own reuse.
fn lower_region_value<'dae>(
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
    value: dae::ExprId<'dae>,
    indices: &[gast::Expression],
    before: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<TypedExpression, GalecTargetError> {
    let node = lowerer
        .view
        .expression(value)
        .expect("checked region value");
    if let dae::ExpressionOperation::Call { function, .. } = node.operation()
        && lowerer.materialize_function_values
        && !node.value_type().dimensions().is_empty()
        && is_directly_lowerable(lowerer.view, function)
        && lowerer
            .assigned_primitive_expressions
            .read(value.index(), &lowerer.conditional_activation_path)
            .is_none()
    {
        let start = lowerer.pending_prefix_statements.len();
        lowerer.materialize_eager_call(value)?;
        before.extend(lowerer.pending_prefix_statements.split_off(start));
    }
    lowerer.lower_at(value, indices)
}

/// Emit a region write as one bounded loop nest over exactly the coordinates
/// it stores.
///
/// Each range axis gets a loop over its target coordinates in the range's own
/// direction (step -1 for a reversed range), outermost axis first, so the
/// value's elements are evaluated in ascending row-major value order, the
/// order the DAE evaluates the value in before it stores. The value index on
/// that axis is the coordinate's position in the range (`c - (start - 1)`, or
/// `(start + 1) - c` for a reversed range). An index axis stays a
/// subscript, and [`lower_element_write`] turns a computed one into the
/// bounded store GALEC admits. Elements outside the region are never visited,
/// so nothing is restored and no guard is evaluated. Statements the value's
/// projection needs per element stay inside the innermost loop.
fn lower_region_write<'dae>(
    lowerer: &mut ExpressionLowerer<'_, 'dae>,
    write: RegionWrite<'_, 'dae>,
) -> Result<Vec<gast::Spanned<gast::Statement>>, GalecTargetError> {
    let span = write.span;
    let bounds_depth = lowerer.loop_index_bounds.len();
    let mut loops = Vec::new();
    let mut target_subscripts = Vec::with_capacity(write.region.axes().len());
    let mut value_indices = Vec::new();
    let mut selectors = Vec::new();
    for (axis, extent) in write.region.axes().iter().zip(write.dimensions) {
        match axis {
            RegionAxis::Index(expression) => {
                let index = lowerer.lower(*expression)?.expression;
                if constant_integer(&index).is_some() {
                    target_subscripts.push(index);
                    continue;
                }
                lowerer.prove_dynamic_index(&index, *extent, span)?;
                // Bound once, ahead of the loops, so the selector is read at
                // the write's own position and every element stores at the same
                // coordinate even if the value's projection reads later state.
                let (binding, bound) = lowerer.bind_region_selector(index, span);
                selectors.push(binding);
                target_subscripts.push(bound);
            }
            RegionAxis::Range(interval) => {
                let dae::UnitInterval {
                    first,
                    last,
                    reversed,
                } = interval;
                let start = &interval.start();
                let iterator = gast::Name::ident(format!(
                    "rumoca_region_{}_{}_{}",
                    lowerer.temporary_namespace,
                    lowerer.temporary_counter,
                    loops.len()
                ));
                lowerer.loop_index_bounds.push(LoopIndexBound {
                    name: iterator.clone(),
                    minimum: *first,
                    maximum: *last,
                });
                let coordinate = gast::Expression::Ref(gast::Reference::local(iterator.clone()));
                value_indices.push(if *reversed {
                    gast::Expression::binary(
                        gast::BinaryOp::Sub,
                        gast::Expression::Integer(start + 1),
                        coordinate.clone(),
                    )
                } else if *start == 1 {
                    coordinate.clone()
                } else {
                    gast::Expression::binary(
                        gast::BinaryOp::Sub,
                        coordinate.clone(),
                        gast::Expression::Integer(start - 1),
                    )
                });
                target_subscripts.push(coordinate);
                // Walk the range in its own direction, so the value's elements
                // are evaluated in ascending value order on every axis, as the
                // DAE evaluates the value before it stores.
                loops.push(if *reversed {
                    (iterator, *last, Some(-1), *first)
                } else {
                    (iterator, *first, None, *last)
                });
            }
        }
    }
    lowerer.temporary_counter += 1;
    let prefix_start = lowerer.pending_prefix_statements.len();
    let value = lower_region_value(lowerer, write.value, &value_indices, &mut selectors);
    let mut body = lowerer.pending_prefix_statements.split_off(prefix_start);
    let lowered = value
        .and_then(|value| coerce(value, write.scalar, span))
        .and_then(|value| {
            lower_element_write(
                lowerer,
                ElementWrite {
                    target: write.target,
                    subscripts: &target_subscripts,
                    dimensions: write.dimensions,
                    value,
                    scalar: write.scalar,
                    span,
                },
            )
        });
    lowerer.loop_index_bounds.truncate(bounds_depth);
    body.extend(lowered?);
    for (iterator, from, step, to) in loops.into_iter().rev() {
        body = vec![gast::Spanned::new(
            gast::Statement::for_loop(gast::ForLoop::new(
                Some(iterator),
                gast::Expression::Integer(from),
                step.map(gast::Expression::Integer),
                gast::Expression::Integer(to),
                body,
            )),
            span,
        )];
    }
    selectors.extend(body);
    Ok(selectors)
}

/// One scalar element write of a function-local aggregate.
struct ElementWrite<'a> {
    target: gast::Name,
    /// One lowered subscript per declared dimension, in declaration order.
    subscripts: &'a [gast::Expression],
    /// The target's declared extents, parallel to `subscripts`.
    dimensions: &'a [u32],
    value: gast::Expression,
    scalar: gast::ScalarType,
    span: Span,
}

/// The largest number of candidate coordinates one element write may enumerate.
///
/// The expansion emits one branch per candidate, so the emitted statement count
/// is linear in this bound. A write whose dynamic axes span more coordinates is
/// refused instead of expanded into an unreviewable branch chain.
const MAX_WRITE_CANDIDATES: usize = 4096;

/// Emit one element write, expanding a proven dynamic subscript into the form
/// GALEC admits in an assignment target.
///
/// GALEC evaluates a target subscript at Production-Code-generation time
/// (§3.2.6 L-2, `EG022`), so only a literal or a loop iterator may stand there;
/// a function local may not, however well its range is proven. The read path
/// answers that requirement with a bounded selection over the extent, and this
/// is the statement form of the same answer: one branch per candidate
/// coordinate of each dynamic axis, every branch naming its element with
/// literals. The proven range is what makes the enumeration exhaustive, and
/// `prove_dynamic_index` has already refused any subscript that lacks one, so
/// the final candidate is the residual case and carries no condition of its own.
///
/// The value is bound to one local ahead of the branches: it is then evaluated
/// once, at the write's own position in the statement order, and the emitted
/// size stays linear in the candidate count rather than multiplying by it.
fn lower_element_write(
    lowerer: &mut ExpressionLowerer<'_, '_>,
    write: ElementWrite<'_>,
) -> Result<Vec<gast::Spanned<gast::Statement>>, GalecTargetError> {
    // Every axis whose subscript is not a loop iterator is enumerated over its
    // declared extent; a loop-iterator subscript stays as written.
    let extents = write
        .subscripts
        .iter()
        .zip(write.dimensions)
        .map(|(index, extent)| (!lowerer.is_loop_index_expression(index)).then_some(*extent))
        .collect::<Vec<_>>();
    let candidates = extents
        .iter()
        .flatten()
        .try_fold(1_usize, |count, extent| count.checked_mul(*extent as usize));
    match candidates {
        // A single candidate names the element outright, so the selection is
        // the literal subscript list and needs neither a branch nor a binding.
        Some(1) => {
            let subscripts = write
                .subscripts
                .iter()
                .zip(&extents)
                .map(|(index, extent)| match extent {
                    Some(extent) => gast::Expression::Integer(i64::from(*extent)),
                    None => index.clone(),
                })
                .collect();
            Ok(vec![element_assignment(
                &write,
                subscripts,
                write.value.clone(),
            )])
        }
        Some(count) if (2..=MAX_WRITE_CANDIDATES).contains(&count) => {
            let (binding, value) = lowerer.bind_element_write_value(&write);
            let target = gast::Reference::Local(gast::RefPart {
                name: write.target.clone(),
                subscripts: write.subscripts.to_vec(),
                span: write.span,
            });
            let store = gast::IfStatement::bounded_store(
                target,
                extents,
                value,
                write.span,
                MAX_WRITE_CANDIDATES,
            )
            .map_err(|error| {
                unsupported("dynamic-array-element-write", error.to_string(), write.span)
            })?;
            Ok(vec![
                binding,
                gast::Spanned::new(gast::Statement::If(store), write.span),
            ])
        }
        _ => Err(unsupported(
            "dynamic-array-element-write",
            format!(
                "a dynamic element write spans more than {MAX_WRITE_CANDIDATES} candidate coordinates"
            ),
            write.span,
        )),
    }
}

impl ExpressionLowerer<'_, '_> {
    /// Bind a region write's computed index selector to an Integer local,
    /// returning the binding and the reference the stores use.
    fn bind_region_selector(
        &mut self,
        index: gast::Expression,
        span: Span,
    ) -> (gast::Spanned<gast::Statement>, gast::Expression) {
        let name = gast::Name::ident(format!(
            "rumoca_{}_selector_{}",
            self.temporary_namespace, self.temporary_counter
        ));
        self.temporary_counter += 1;
        self.temporary_locals.push(gast::VariableDeclaration {
            ty: gast::TypeRef::Primitive(gast::ScalarType::Integer),
            name: name.clone(),
            dimensions: Vec::new(),
            range: gast::RangeAttributes::default(),
            span,
        });
        let binding = gast::Spanned::new(
            gast::Statement::Assignment {
                target: gast::Reference::local(name.clone()),
                value: index,
            },
            span,
        );
        (binding, gast::Expression::Ref(gast::Reference::local(name)))
    }

    /// Bind one element write's value to a local, and return the binding
    /// statement together with the reference the branches store from.
    ///
    /// Keep the binding with the branches so it runs once, after the
    /// selector and value prefixes of this write.
    fn bind_element_write_value(
        &mut self,
        write: &ElementWrite<'_>,
    ) -> (gast::Spanned<gast::Statement>, gast::Expression) {
        let name = gast::Name::ident(format!(
            "rumoca_{}_element_{}",
            self.temporary_namespace, self.temporary_counter
        ));
        self.temporary_counter += 1;
        self.temporary_locals.push(gast::VariableDeclaration {
            ty: gast::TypeRef::Primitive(write.scalar),
            name: name.clone(),
            dimensions: Vec::new(),
            range: gast::RangeAttributes::default(),
            span: write.span,
        });
        let binding = gast::Spanned::new(
            gast::Statement::Assignment {
                target: gast::Reference::local(name.clone()),
                value: write.value.clone(),
            },
            write.span,
        );
        (binding, gast::Expression::Ref(gast::Reference::local(name)))
    }
}

fn element_assignment(
    write: &ElementWrite<'_>,
    subscripts: Vec<gast::Expression>,
    value: gast::Expression,
) -> gast::Spanned<gast::Statement> {
    gast::Spanned::new(
        gast::Statement::Assignment {
            target: gast::Reference::Local(gast::RefPart {
                name: write.target.clone(),
                subscripts,
                span: write.span,
            }),
            value,
        },
        write.span,
    )
}
