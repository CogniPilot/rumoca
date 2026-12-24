//! MLS §11.2.1.1: one call from the old state, then ordered receiver writes.
use super::*;

pub(super) fn lower_function_loop_multi_output_call<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: FunctionSymbols<'_, 'dae>,
    loop_body: &mut dae::FunctionLoop<'dae>,
    binders: &HashMap<VarName, dae::DomainBinderId<'dae>>,
    call: FunctionMultiOutputCall<'_>,
) -> Result<(), dae::DaeConstructionError> {
    let provenance = dae::DaeProvenance::source(call.span)?;
    require_proven_loop_reads(construction, symbols, loop_body, call.argument_reads)?;
    let assignments = lower_function_tuple_receivers(
        construction,
        symbols,
        loop_body.body(),
        binders,
        &call,
        provenance,
    )?;
    construction
        .functions(|functions| functions.assign_all_loop(loop_body, &assignments, provenance))?;
    Ok(())
}
