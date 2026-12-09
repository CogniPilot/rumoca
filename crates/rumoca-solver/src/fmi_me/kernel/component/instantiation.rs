use super::*;

impl SolveMeKernel {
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
