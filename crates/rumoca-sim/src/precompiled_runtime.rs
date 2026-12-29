//! Binary transport of checked construction inputs and original emitted programs.
//! No new derivative, storage, backend or numerical decisions.
use crate::{SimOptions, SimulationDiagnosticError, SimulationSessionLease};
use serde::{Serialize, de::DeserializeOwned};
#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests;
fn refusal(message: impl ToString) -> SimulationDiagnosticError {
    SimulationDiagnosticError::RuntimePreparation {
        message: message.to_string(),
        span: None,
    }
}
/// A borrowing reader lets serde visit field names and strings in the original
/// slice. rmp-serde exposes no cursor for this reader. Probe the next marker
/// with a scalar visitor, which cannot consume any nested markers. Only EOF
/// while fetching that marker means the product occupied the entire slice.
#[cfg(any(test, all(target_arch = "wasm32", feature = "solver-rk45")))]
fn decode_runtime<T: DeserializeOwned>(payload: &[u8]) -> Result<T, SimulationDiagnosticError> {
    use serde::Deserialize;
    let mut input = rmp_serde::Deserializer::from_read_ref(payload).with_human_readable();
    let value = T::deserialize(&mut input).map_err(refusal)?;
    match bool::deserialize(&mut input) {
        Err(rmp_serde::decode::Error::InvalidMarkerRead(e))
            if e.kind() == std::io::ErrorKind::UnexpectedEof =>
        {
            Ok(value)
        }
        _ => Err(refusal("trailing runtime bytes")),
    }
}

/// The solver profiles a precompiled browser product may declare: the
/// explicit plugins of the rk45 session. Both evaluate only state derivatives
/// (neither requests a model state Jacobian), so they prepare and replay the
/// same program inventory.
#[cfg(any(test, all(target_arch = "wasm32", feature = "solver-rk45")))]
pub(crate) fn admits_solver_profile(mode: crate::SimSolverMode) -> bool {
    matches!(
        mode,
        crate::SimSolverMode::RkLike | crate::SimSolverMode::FixedStep
    )
}
#[cfg(all(target_arch = "wasm32", feature = "solver-rk45"))]
pub(crate) mod browser {
    use super::*;
    use crate::wasm_execution::precompiled::{CorePrograms, ProgramScope};
    use rumoca_eval_solve::fmi_wire::{decode_fmi_capsule, encode_retained_fmi_capsule};
    use rumoca_ir_solve::fmi::FmiComponent;
    use serde::Deserialize;

    const RUNTIME_SCHEMA: u32 = 5;

    #[derive(Serialize)]
    struct RuntimeWireRef<'a, T> {
        version: u32,
        context: T,
        component: rumoca_eval_solve::fmi_wire::FmiComponentWireRef<'a>,
        programs: CorePrograms,
    }
    #[derive(Deserialize)]
    #[serde(deny_unknown_fields)]
    struct RuntimeWire<T> {
        #[serde(rename = "version", deserialize_with = "current_version")]
        _version: u32,
        context: T,
        #[serde(deserialize_with = "rumoca_eval_solve::fmi_wire::deserialize_fmi_component")]
        component: FmiComponent,
        programs: CorePrograms,
    }
    // Reject an unsupported producer version as soon as its field is read,
    // before replaying the component that follows it in the canonical wire.
    fn current_version<'de, D: serde::Deserializer<'de>>(reader: D) -> Result<u32, D::Error> {
        let version = u32::deserialize(reader)?;
        if version != RUNTIME_SCHEMA {
            return Err(serde::de::Error::custom(
                "unsupported precompiled runtime schema",
            ));
        }
        Ok(version)
    }
    fn encode(value: &impl Serialize) -> Result<Vec<u8>, SimulationDiagnosticError> {
        let mut bytes = Vec::new();
        // Named maps preserve optional/default fields and checked table read order.
        let mut writer = rmp_serde::Serializer::new(&mut bytes)
            .with_struct_map()
            .with_human_readable();
        value.serialize(&mut writer).map_err(refusal)?;
        Ok(bytes)
    }
    fn session(
        component: FmiComponent,
        opts: SimOptions,
    ) -> Result<crate::SimulationSession, SimulationDiagnosticError> {
        let root = component.runtime_view().retain_assertion_root();
        let backend =
            crate::wasm_execution::admitted_native_execution_backend(&opts, root.model())?;
        let receipt = crate::wasm_execution::execution_receipt(&opts, root.model());
        let artifact =
            rumoca_solver::fmi_me::MeModelArtifact::new(component).with_execution_receipt(receipt);
        crate::SimulationSession::from_prepared_rk(artifact, opts, backend)
    }
    pub(super) fn export<T: Serialize>(
        dae: &rumoca_ir_dae::Dae,
        opts: SimOptions,
        context: T,
    ) -> Result<Vec<u8>, SimulationDiagnosticError> {
        if !admits_solver_profile(opts.solver_mode) {
            return Err(refusal(
                "precompiled browser product requires the declared rk-like or fixed-step profile",
            ));
        }
        crate::backend_options::validate(&opts)?;
        let component_bytes = {
            let lowered =
                crate::solve_lowering::lower_correlated_for_simulation_with_overrides(dae, &opts)?;
            let component = crate::solve_lowering::finish_component(lowered)?;
            let root = component.runtime_view().retain_assertion_root();
            encode_retained_fmi_capsule(&root).map_err(refusal)?
        };
        // Export and browser load both use the same canonical checked replay.
        let replayed = decode_fmi_capsule(&component_bytes).map_err(refusal)?;
        drop(component_bytes);
        export_component(replayed, opts, context)
    }

    pub(crate) fn export_component<T: Serialize>(
        replayed: FmiComponent,
        opts: SimOptions,
        context: T,
    ) -> Result<Vec<u8>, SimulationDiagnosticError> {
        let root = replayed.runtime_view().retain_assertion_root();
        let scope = ProgramScope::capture().map_err(refusal)?;
        let prepared = session(replayed, opts)?;
        let _ = prepared.state()?;
        drop(prepared);
        let programs = scope.finish_capture().map_err(refusal)?;
        encode(&RuntimeWireRef {
            version: RUNTIME_SCHEMA,
            context,
            component: rumoca_eval_solve::fmi_wire::retained_fmi_component_wire(&root)
                .map_err(refusal)?,
            programs,
        })
    }
    pub(crate) fn load<T: DeserializeOwned, R>(
        payload: &[u8],
        configure: impl FnOnce(T) -> Result<SimOptions, SimulationDiagnosticError>,
        report: impl Fn(&'static str) + 'static,
        inspect: impl FnOnce(&rumoca_ir_solve::SolveModel) -> R,
    ) -> Result<(crate::SimulationSession, R), SimulationDiagnosticError> {
        let wire: RuntimeWire<T> = {
            let _parse =
                rumoca_core::browser_profile::Span::new("decode_binary_and_checked_replay");
            decode_runtime(payload)?
        };
        let options = configure(wire.context)?;
        let inspection = inspect(wire.component.runtime_view().model());
        report("binding");
        let scope =
            ProgramScope::load(wire.programs, move || report("initialization")).map_err(refusal)?;
        let prepared = {
            let _initialization =
                rumoca_core::browser_profile::Span::new("session_construct_and_init");
            session(wire.component, options)?
        };
        {
            let _initial_state = rumoca_core::browser_profile::Span::new("initial_observation");
            let _ = prepared.state()?;
        }
        scope.finish_load().map_err(refusal)?;
        Ok((prepared, inspection))
    }
}
/// Build one binary payload with typed context and component (no escaped JSON).
pub fn export_precompiled_runtime<T: Serialize>(
    dae: &rumoca_ir_dae::Dae,
    opts: SimOptions,
    context: T,
) -> Result<Vec<u8>, SimulationDiagnosticError> {
    #[cfg(all(target_arch = "wasm32", feature = "solver-rk45"))]
    {
        browser::export(dae, opts, context)
    }
    #[cfg(not(all(target_arch = "wasm32", feature = "solver-rk45")))]
    {
        let _ = (dae, opts, context);
        Err(refusal(
            "precompiled browser export requires the wasm32 rk-like build",
        ))
    }
}
/// Read the same checked wire and bind the original complete module inventory.
pub fn load_precompiled_runtime<T: DeserializeOwned>(
    payload: &[u8],
    configure: impl FnOnce(T) -> SimOptions,
) -> Result<SimulationSessionLease, SimulationDiagnosticError> {
    #[cfg(all(target_arch = "wasm32", feature = "solver-rk45"))]
    {
        browser::load(payload, |context| Ok(configure(context)), |_| {}, |_| ())
            .map(|(session, ())| SimulationSessionLease::from_prepared(session))
    }
    #[cfg(not(all(target_arch = "wasm32", feature = "solver-rk45")))]
    {
        let _ = (payload, configure);
        Err(refusal(
            "precompiled browser load requires the wasm32 rk-like build",
        ))
    }
}
