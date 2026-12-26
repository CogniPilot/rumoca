// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional module symbols for deployments with multiple supported kernel layouts.

use crate::{CUdeviceptr, CUmodule, CudaDriver, CudaError};

pub(super) const GET_FUNCTION: &str = "cuModuleGetFunction";
pub(super) const GET_GLOBAL: &str = "cuModuleGetGlobal";
const CUDA_ERROR_NOT_FOUND: i32 = 500;

// A context or copy error is never evidence that the module lacks a symbol.
fn optional_symbol<T>(
    operation: &'static str,
    result: Result<T, CudaError>,
) -> Result<Option<T>, CudaError> {
    match result {
        Ok(value) => Ok(Some(value)),
        Err(CudaError::ToolFailed {
            tool,
            code: CUDA_ERROR_NOT_FOUND,
            ..
        }) if tool == operation => Ok(None),
        Err(error) => Err(error),
    }
}

fn read_u32(
    name: &str,
    symbol: Result<(CUdeviceptr, usize), CudaError>,
    read: impl FnOnce(&mut [u8], CUdeviceptr) -> Result<(), CudaError>,
) -> Result<Option<u32>, CudaError> {
    let Some((address, size)) = optional_symbol(GET_GLOBAL, symbol)? else {
        return Ok(None);
    };
    let mut bytes = [0; size_of::<u32>()];
    if size != bytes.len() || address == 0 {
        return Err(CudaError::InvalidInput {
            operation: GET_GLOBAL,
            message: format!(
                "expected a non-null u32 descriptor for {name}, got {address:#x} with {size} bytes"
            ),
        });
    }
    read(&mut bytes, address)?;
    Ok(Some(u32::from_le_bytes(bytes)))
}

impl CudaDriver {
    /// Check kernel availability, propagating errors other than a missing entry.
    pub fn has_function(&self, module: CUmodule, name: &str) -> Result<bool, CudaError> {
        Ok(optional_symbol(GET_FUNCTION, self.get_function(module, name))?.is_some())
    }

    /// Read a single device u32. Only an absent symbol permits an older layout.
    pub fn optional_global_u32(
        &self,
        module: CUmodule,
        name: &str,
    ) -> Result<Option<u32>, CudaError> {
        read_u32(name, self.module_global(module, name), |bytes, address| {
            self.copy_bytes_d2h(bytes, address)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn failure(tool: &'static str, code: i32) -> CudaError {
        CudaError::ToolFailed {
            tool,
            code,
            stderr: String::new(),
        }
    }

    #[test]
    fn only_missing_entries_from_the_expected_lookup_allow_fallback() {
        for operation in [GET_GLOBAL, GET_FUNCTION] {
            assert!(matches!(optional_symbol(operation, Ok(7)), Ok(Some(7))));
            let missing = Err::<(), _>(failure(operation, CUDA_ERROR_NOT_FOUND));
            assert!(matches!(optional_symbol(operation, missing), Ok(None)));
            for error in [
                failure(operation, 1),
                failure("cuCtxPopCurrent", CUDA_ERROR_NOT_FOUND),
                CudaError::MissingSymbol("driver function".into()),
            ] {
                assert!(optional_symbol::<()>(operation, Err(error)).is_err());
            }
        }
    }

    #[test]
    fn missing_and_malformed_descriptors_never_trigger_reads() {
        let unread = |_: &mut [u8], _: CUdeviceptr| -> Result<(), CudaError> {
            panic!("unexpected descriptor read")
        };
        let missing = Err(failure(GET_GLOBAL, CUDA_ERROR_NOT_FOUND));
        assert!(matches!(read_u32("layout", missing, unread), Ok(None)));
        for symbol in [(0, 4), (1, 0), (1, 8)] {
            assert!(read_u32("layout", Ok(symbol), unread).is_err());
        }
    }

    #[test]
    fn descriptor_values_and_copy_errors_are_preserved() -> Result<(), CudaError> {
        let value = read_u32("layout", Ok((17, 4)), |bytes, ptr| {
            assert_eq!(ptr, 17);
            bytes.copy_from_slice(&[5, 0, 18, 0]);
            Ok(())
        })?;
        assert_eq!(value, Some(5 | (18 << 16)));
        assert!(
            read_u32("layout", Ok((17, 4)), |_, _| {
                Err(failure("cuMemcpyDtoH", CUDA_ERROR_NOT_FOUND))
            })
            .is_err()
        );
        Ok(())
    }
}
