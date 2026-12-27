//! Actual native entry outcomes remain bound to the prepared product and lease.

use rumoca_ir_solve::{NativeDerivedOutput, SolveValueKind};

use super::{NativeInvocationLease, transport::NativeTransport};
use crate::WasmCompileError;

/// A zero-status kernel outcome, retaining exclusive entry until consumption.
/// It grants no FMI lifecycle or accepted-transaction publication authority.
pub struct NativeInvocationOutcome<'call> {
    lease: NativeInvocationLease<'call>,
}

impl<'call> NativeInvocationLease<'call> {
    pub fn execute(self, time: f64) -> Result<NativeInvocationOutcome<'call>, WasmCompileError> {
        self.execute_at(time, None, None)
    }

    /// Evaluate at the retained integrator's current trial state. Only the
    /// private invocation buffer sees this prefix until a successful commit.
    pub fn execute_fmi(
        self,
        time: f64,
        states: &[f64],
    ) -> Result<NativeInvocationOutcome<'call>, WasmCompileError> {
        self.execute_at(time, Some(states), None)
    }

    /// A solver may reject any trial. Borrow its parameters, and expose only
    /// the checked derivatives. The lease ends here without publishing any
    /// trial coordinates or refreshing the accepted output buffers.
    pub fn evaluate_fmi_derivatives(
        self,
        time: f64,
        states: &[f64],
        parameters: &[f64],
        derivatives: &mut [f64],
    ) -> Result<(), WasmCompileError> {
        if derivatives.len() != states.len() || parameters.len() != self.transport.storage.p.len() {
            return Err(WasmCompileError::Input(
                "native FMI trial buffers differ from the schedule".into(),
            ));
        }
        let outcome = self.execute_at(time, Some(states), Some(parameters))?;
        for (slot, value) in derivatives.iter_mut().zip(outcome.derivatives()) {
            *slot = value;
        }
        Ok(())
    }

    fn execute_at(
        self,
        time: f64,
        states: Option<&[f64]>,
        parameters: Option<&[f64]>,
    ) -> Result<NativeInvocationOutcome<'call>, WasmCompileError> {
        if let Some(states) = states
            && states.len() != self.product().inputs().schedule().derivative_count()
        {
            return Err(WasmCompileError::Input(
                "native FMI state extent differs from the schedule".into(),
            ));
        }
        #[cfg(any(
            all(target_arch = "wasm32", target_os = "unknown"),
            host_engine,
            all(
                feature = "fixed-native-guest-receiver",
                target_arch = "wasm32",
                target_os = "wasi",
                target_env = "p2"
            )
        ))]
        {
            let transport = &mut *self.transport;
            if let Some(states) = states.filter(|states| !states.is_empty()) {
                // The checked complete plan owns every remaining output.
                transport.storage.work_y[..states.len()].copy_from_slice(states);
            } else {
                transport.storage.work_y.clone_from(&transport.storage.y);
            }
            transport
                .storage
                .work_lanes
                .clone_from(&transport.storage.lanes);
            let status = transport.product.code.call(
                &mut transport.storage.work_y,
                parameters.unwrap_or(&transport.storage.p),
                time,
                &mut transport.storage.scratch,
                &mut transport.storage.work_lanes,
            )?;
            if status != 0 {
                return Err(transport.product.compiled().status_error(status));
            }
            validate_outputs(transport)?;
            Ok(NativeInvocationOutcome { lease: self })
        }
        #[cfg(not(any(
            all(target_arch = "wasm32", target_os = "unknown"),
            host_engine,
            all(
                feature = "fixed-native-guest-receiver",
                target_arch = "wasm32",
                target_os = "wasi",
                target_env = "p2"
            )
        )))]
        {
            let _ = (time, parameters);
            Err(WasmCompileError::Input(
                "retained native WASM execution requires a concrete wasm32 engine".into(),
            ))
        }
    }
}

impl NativeInvocationOutcome<'_> {
    pub fn product(&self) -> &super::CompiledRetainedNativeProgramWasm {
        self.lease.product()
    }

    pub fn y(&self) -> &[f64] {
        #[cfg(any(
            all(target_arch = "wasm32", target_os = "unknown"),
            host_engine,
            all(
                feature = "fixed-native-guest-receiver",
                target_arch = "wasm32",
                target_os = "wasi",
                target_env = "p2"
            )
        ))]
        {
            &self.lease.transport.storage.work_y
        }
        #[cfg(not(any(
            all(target_arch = "wasm32", target_os = "unknown"),
            host_engine,
            all(
                feature = "fixed-native-guest-receiver",
                target_arch = "wasm32",
                target_os = "wasi",
                target_env = "p2"
            )
        )))]
        {
            unreachable!("native outcomes have no native-host constructor")
        }
    }

    /// Commit the checked value buffers. FMI publication remains the caller's
    /// existing transaction, which can restore its same-resource snapshot.
    pub fn commit_buffers(self) {
        #[cfg(any(
            all(target_arch = "wasm32", target_os = "unknown"),
            host_engine,
            all(
                feature = "fixed-native-guest-receiver",
                target_arch = "wasm32",
                target_os = "wasi",
                target_env = "p2"
            )
        ))]
        {
            let transport = &mut *self.lease.transport;
            transport.storage.y.clone_from(&transport.storage.work_y);
            transport
                .storage
                .lanes
                .clone_from(&transport.storage.work_lanes);
            transport.storage.outputs_present = true;
        }
    }

    /// Derivatives in the original state order. These remain private to the
    /// invocation until the caller consumes its lease.
    pub fn derivatives(&self) -> impl ExactSizeIterator<Item = f64> + '_ {
        derivative_values(self.lease.transport)
    }

    /// Read original output descriptors and actual typed cells, without a
    /// duplicate output inventory or an Integer-to-Float64 conversion.
    pub fn derived_outputs(&self) -> impl Iterator<Item = (&NativeDerivedOutput, SolveValueKind)> {
        let transport = &*self.lease.transport;
        transport
            .product
            .inputs()
            .schedule()
            .derived_outputs()
            .iter()
            .map(move |output| (output, read_output(transport, output)))
    }
}

#[cfg(any(
    all(target_arch = "wasm32", target_os = "unknown"),
    host_engine,
    all(
        feature = "fixed-native-guest-receiver",
        target_arch = "wasm32",
        target_os = "wasi",
        target_env = "p2"
    )
))]
fn validate_outputs(transport: &NativeTransport) -> Result<(), WasmCompileError> {
    if !derivative_values(transport).all(f64::is_finite) {
        return Err(WasmCompileError::Backend(
            "FMI state derivative is not finite".into(),
        ));
    }
    for output in transport.product.inputs().schedule().derived_outputs() {
        if super::cells::decode(output_bits(transport, output), output.lane()).is_none() {
            return Err(WasmCompileError::Backend(
                "native entry returned a non-Boolean typed output cell".into(),
            ));
        }
    }
    Ok(())
}

fn derivative_values(transport: &NativeTransport) -> impl ExactSizeIterator<Item = f64> + '_ {
    let schedule = transport.product.inputs().schedule();
    let base = schedule.input_lane_bytes() / size_of::<u64>();
    (0..schedule.derivative_count())
        .map(move |index| f64::from_bits(output_word(transport, base + index)))
}

fn output_bits(transport: &NativeTransport, output: &NativeDerivedOutput) -> u64 {
    let offset = transport.product.inputs().schedule().input_lane_bytes() + output.lane_offset();
    let word = output_word(transport, offset / 8);
    super::cells::bits(std::slice::from_ref(&word), offset % 8, output.lane())
}

fn output_word(transport: &NativeTransport, index: usize) -> u64 {
    #[cfg(any(
        all(target_arch = "wasm32", target_os = "unknown"),
        host_engine,
        all(
            feature = "fixed-native-guest-receiver",
            target_arch = "wasm32",
            target_os = "wasi",
            target_env = "p2"
        )
    ))]
    let word = transport.storage.work_lanes[index];
    #[cfg(not(any(
        all(target_arch = "wasm32", target_os = "unknown"),
        host_engine,
        all(
            feature = "fixed-native-guest-receiver",
            target_arch = "wasm32",
            target_os = "wasi",
            target_env = "p2"
        )
    )))]
    let word = transport.storage.lanes[index];
    word
}

fn read_output(transport: &NativeTransport, output: &NativeDerivedOutput) -> SolveValueKind {
    super::cells::decode(output_bits(transport, output), output.lane())
        .expect("typed output decoding follows the complete checked Boolean validation")
}
