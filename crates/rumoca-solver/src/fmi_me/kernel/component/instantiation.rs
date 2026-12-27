use super::*;

impl SolveMeKernel {
    /// P is part of the instance snapshot. Replaying initialization, including
    /// homotopy passes, reuses exactly the same host inputs.
    pub(super) fn install_initialization_inputs(&mut self) -> Result<(), MeError> {
        let layout = &self.runtime.model().problem.solve_layout;
        let mut snapshot = None;
        for (variable, declaration) in layout.variable_declarations.iter().enumerate() {
            let Some(source) = declaration.initialization_input() else {
                continue;
            };
            let Some(rumoca_ir_solve::ScalarSlot::P { index, .. }) =
                layout.variable_scalar_slot(variable, 0)
            else {
                return Err(contract("host initialization input has no P storage"));
            };
            let sample = match snapshot {
                Some(sample) => sample,
                None => {
                    let sample = HostSnapshot::read()?;
                    snapshot = Some(sample);
                    sample
                }
            };
            let parameter = Rc::make_mut(&mut self.params)
                .get_mut(index)
                .ok_or_else(|| contract("host initialization input exceeds P storage"))?;
            *parameter = sample.value(source);
        }
        Ok(())
    }

    #[cfg(feature = "native-wasm")]
    pub(super) fn finalize_native_transport(
        runtime: &SolveRuntime,
        initial_y: &[f64],
        params: &[f64],
        adoption: &mut Option<rumoca_exec_wasm::NativeTransport>,
    ) -> Result<Option<RefCell<rumoca_exec_wasm::NativeTransport>>, MeError> {
        match adoption.take() {
            Some(transport) => Ok(Some(RefCell::new(transport))),
            None => runtime
                .native_host()
                .map(|host| {
                    host.transport_from_source(initial_y, params)
                        .map(RefCell::new)
                        .map_err(native_typed::transport_error)
                })
                .transpose(),
        }
    }

    pub(super) fn instantiation_coordinates(
        runtime: &SolveRuntime,
        #[cfg(feature = "native-wasm")] adoption: Option<&rumoca_exec_wasm::NativeTransport>,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        #[cfg(feature = "native-wasm")]
        if let Some(transport) = adoption {
            let host = runtime.native_host().ok_or_else(|| {
                contract("native adoption requires the actual native runtime owner")
            })?;
            if !std::ptr::eq(host.product(), transport.product()) {
                return Err(contract(
                    "native adoption transport belongs to another prepared product",
                ));
            }
            let (y, p) = transport.coordinates();
            return Ok((y.to_vec(), p.to_vec()));
        }
        Ok((
            runtime.model().initial_y.to_vec(),
            runtime.model().parameters.to_vec(),
        ))
    }
}

#[derive(Clone, Copy)]
struct HostSnapshot {
    milliseconds: u32,
    process_id: u32,
}

impl HostSnapshot {
    #[cfg(not(all(target_arch = "wasm32", target_os = "unknown")))]
    fn read() -> Result<Self, MeError> {
        let elapsed = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map_err(|_| contract("host clock precedes the Unix epoch"))?;
        Ok(Self {
            milliseconds: (elapsed.as_millis() % 86_400_000) as u32,
            process_id: std::process::id(),
        })
    }

    #[cfg(all(target_arch = "wasm32", target_os = "unknown"))]
    fn read() -> Result<Self, MeError> {
        Err(contract(
            "this host provides no process id for initialization",
        ))
    }

    fn value(self, source: rumoca_core::initialization_input::InitializationInput) -> f64 {
        use rumoca_core::initialization_input::InitializationInput;
        match source {
            InitializationInput::MillisecondsOfDay => f64::from(self.milliseconds),
            InitializationInput::ProcessId => f64::from(self.process_id),
        }
    }
}
