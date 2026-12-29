// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use std::cell::RefCell;

type Trace = RefCell<Vec<&'static str>>;
struct Buffer<'a> {
    trace: &'a Trace,
    device: Option<CUdeviceptr>,
    busy: bool,
}

fn failure() -> CudaError {
    CudaError::InvalidInput {
        operation: "test",
        message: "driver error".into(),
    }
}

impl HostAllocation for Buffer<'_> {
    fn addresses(&self) -> Result<(CUdeviceptr, CUdeviceptr), CudaError> {
        self.trace.borrow_mut().push("map");
        Ok((17, self.device.ok_or_else(failure)?))
    }

    fn synchronize(&self) -> Result<(), CudaError> {
        self.trace.borrow_mut().push("sync");
        if self.busy { Err(failure()) } else { Ok(()) }
    }
}

impl Drop for Buffer<'_> {
    fn drop(&mut self) {
        self.trace.borrow_mut().push("free");
    }
}

#[test]
fn requires_host_mapping_and_unified_addressing_before_allocation() {
    for caps in [[0, 0], [1, 0], [0, 1]] {
        let result = Mapping::<Buffer<'_>>::new(caps, || panic!("unsupported allocation"));
        assert!(result.is_err());
    }
    assert!(Mapping::<Buffer<'_>>::new([1, 1], || Err(failure())).is_err());
}

#[test]
fn rejected_addresses_leave_no_pinned_allocation() {
    for device in [None, Some(0), Some(18)] {
        let trace = Trace::default();
        let result = Mapping::new([1, 1], || {
            Ok(Buffer {
                trace: &trace,
                device,
                busy: false,
            })
        });
        assert!(result.is_err());
        assert_eq!(&*trace.borrow(), &["map", "free"]);
    }
}

#[test]
fn owner_survives_until_all_streams_are_quiescent() -> Result<(), CudaError> {
    let trace = Trace::default();
    let mapping = Mapping::new([1, 1], || {
        Ok(Buffer {
            trace: &trace,
            device: Some(17),
            busy: false,
        })
    })?;
    assert_eq!(mapping.address, 17);
    assert_eq!(&*trace.borrow(), &["map"]);
    drop(mapping);
    assert_eq!(&*trace.borrow(), &["map", "sync", "free"]);
    Ok(())
}

#[test]
fn failed_synchronization_must_not_free_live_storage() -> Result<(), CudaError> {
    let trace = Trace::default();
    let mapping = Mapping::new([1, 1], || {
        Ok(Buffer {
            trace: &trace,
            device: Some(17),
            busy: true,
        })
    })?;
    drop(mapping);
    assert_eq!(&*trace.borrow(), &["map", "sync"]);
    Ok(())
}
