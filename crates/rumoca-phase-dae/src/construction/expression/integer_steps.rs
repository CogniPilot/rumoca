//! The MLS 3.7 §3.7.2 event surface of `floor`, `ceil`, and `integer`.
//!
//! "div, ceil, floor, integer can only change values at events and will
//! trigger events as needed." An occurrence over a varying argument `x` that
//! analysis proved to own an event (outside `noEvent`/`smooth`, at model
//! scope) owns a root on `0 >= s * |sin(pi*x)|`, where `s` is +1 when the
//! occurrence's step of `x` (floor, or ceil for `ceil`) is odd and -1 when
//! even. Away from the integers its truth is that of `sin(pi*x) >= 0`, the
//! indicator the dynamic quotients own. At an integer the sine in doubles is
//! a few ulps off zero with the sign it had before it, so only the step's
//! parity places the exact `x`: a switch reached exactly at a point is seen at
//! that point, with the step's exact value there. Function bodies are
//! event-free and own nothing. `Integer(e)` of an enumeration value is the
//! ordinal conversion of MLS §4.9.5, not a step of a Real argument, so it owns
//! nothing either.

use super::*;

/// Build the root of one `floor`/`ceil`/`integer` occurrence when analysis
/// planned it; `source` is the occurrence's Flat argument list and `lowered`
/// the checked arguments built from it.
pub(super) fn own_integer_step<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: LoweringSymbols<'_, 'dae>,
    builtin: dae::PureBuiltin,
    source: &[Expression],
    lowered: &[dae::ExprId<'dae>],
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    let ([source], [argument]) = (source, lowered) else {
        return Ok(());
    };
    let planned = matches!(
        symbols
            .functions
            .expression_events
            .plan(provenance.span(), &[source]),
        Some(ExpressionEventPlan::IntegerStep)
    );
    if !planned || symbols.function_body.is_some() {
        return Ok(());
    }
    let argument_type =
        construction.expressions(|expressions| expressions.value_type(*argument, provenance))?;
    if argument_type.scalar_type() == dae::ScalarType::Enumeration {
        return Ok(());
    }
    let at =
        dae::DaeProvenance::generated(dae::DaeGeneration::RuntimeDiscontinuity, provenance.span())?;
    // `integer` is `floor` (MLS §3.7.2); `ceil` switches on the other side.
    let step = if builtin == dae::PureBuiltin::Ceil {
        dae::PureBuiltin::Ceil
    } else {
        dae::PureBuiltin::Floor
    };
    let indicator = construction.expressions(|expressions| {
        use dae::BinaryOperator::{GreaterEqual, Multiply, Subtract};
        let real = |value| dae::DaeLiteral::Real(value);
        // The sign: +1 when step(x) is odd, -1 when even, on the exact x.
        let stepped = expressions.at(at).builtin(step, [*argument])?;
        let half = expressions.at(at).literal(real(0.5))?;
        let halved = expressions.at(at).binary(Multiply, stepped, half)?;
        let floored = expressions
            .at(at)
            .builtin(dae::PureBuiltin::Floor, [halved])?;
        let two = expressions.at(at).literal(real(2.0))?;
        let doubled = expressions.at(at).binary(Multiply, two, floored)?;
        let parity = expressions.at(at).binary(Subtract, stepped, doubled)?;
        let twice_parity = expressions.at(at).binary(Multiply, two, parity)?;
        let one = expressions.at(at).literal(real(1.0))?;
        let sign = expressions.at(at).binary(Subtract, twice_parity, one)?;
        // The magnitude: zero exactly where the step can change.
        let pi = expressions.at(at).literal(real(std::f64::consts::PI))?;
        let phase = expressions.at(at).binary(Multiply, pi, *argument)?;
        let sine = expressions.at(at).builtin(dae::PureBuiltin::Sin, [phase])?;
        let magnitude = expressions.at(at).builtin(dae::PureBuiltin::Abs, [sine])?;
        let signed = expressions.at(at).binary(Multiply, sign, magnitude)?;
        let zero = expressions.at(at).literal(real(0.0))?;
        expressions.at(at).binary(GreaterEqual, zero, signed)
    })?;
    lower_state_relation_root(construction, indicator, at)
}
