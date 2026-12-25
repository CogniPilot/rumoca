//! Lowering a read of a shared record call (MLS §7.2.3).

use super::*;

/// A read of a shared call: the call, lowered once and read by every field.
///
/// A shared call reads no binder (Flatten makes one only from a model-level
/// record binding). Read outside any arm, it is lowered once at model scope,
/// where every arm may read it, and memoized per owner clock and attribute
/// scope: parameter attributes and equations decide differently whether a
/// conditional on a tunable parameter is kept (`retained_conditional`).
///
/// It lowers its own copy, as an unshared call would, when
/// - an arm is active (a call in an `if` arm): the arm guards its relations
///   and time events, so it must not be hoisted out of the arm;
/// - the lowering substitutes replayed values for reads (`symbols.values`),
///   which gives the call a different meaning.
pub(in crate::construction) fn lower_call_result<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: LoweringSymbols<'_, 'dae>,
    id: rumoca_core::CallResultId,
    span: Span,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let functions = symbols.functions;
    let Some(entry) = functions.flat.call_results.get(id) else {
        return Err(dae::DaeConstructionError::InvalidExpressionForm { span });
    };
    if symbols.function_body.is_some() {
        // Function bodies hold no shared call.
        return Err(dae::DaeConstructionError::InvalidExpressionForm { span });
    }
    let binders = HashMap::new();
    if symbols.values.is_some() || construction.in_model_arm() {
        return lower_expression_scoped(construction, symbols, &binders, &entry.call, None);
    }
    let key = (id, symbols.owner_clock, symbols.shapes.is_attribute_scope());
    if let Some(lowered) = functions.call_results.borrow().get(&key) {
        return Ok(*lowered);
    }
    let symbols = LoweringSymbols {
        source_comprehension_binders: None,
        ..symbols
    };
    let lowered = construction.at_model_scope(|construction| {
        lower_expression_scoped(construction, symbols, &binders, &entry.call, None)
    })?;
    functions.call_results.borrow_mut().insert(key, lowered);
    Ok(lowered)
}
