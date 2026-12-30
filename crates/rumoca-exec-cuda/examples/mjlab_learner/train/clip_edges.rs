// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Untimed binary32 checks at the critic's clipping boundary.

use super::super::{Buffer, Layout, Result, launch, update_checks::check_tensor};
use rumoca_exec_cuda::{CUmodule, CUstream, CudaDriver};
use std::path::Path;

pub(super) fn check(driver: &CudaDriver, gradient: CUmodule, layout: Layout) -> Result<()> {
    // The first three lanes exercise one ULP below the
    // clamp, exactly on it and one ULP above. In lane four the subtraction
    // itself rounds to the boundary. The last four lanes mirror their signs.
    let signed = |bits: [u32; 4]| {
        let data = bits.map(f32::from_bits);
        let mut values = [0.; 8];
        values[..4].copy_from_slice(&data);
        for i in 0..4 {
            if data[i] != 0. {
                values[4 + i] = -data[i];
            }
        }
        values
    };
    let upload = |bits| -> Result<Buffer<'_>> {
        let result = Buffer::matrix(driver, 8, 1)?;
        driver.copy_h2d(result.data, &signed(bits))?;
        Ok(result)
    };
    let prediction = upload([0x3e4ccccc, 0x3e4ccccd, 0x3e4cccce, 0x3e5c9c8d])?;
    let previous = upload([0, 0, 0, 0x3c7cfc06])?;
    let target = upload([0x3f800000, 0x3f800000, 0x3f800000, 0x3fb3ae7f])?;
    let slope = Buffer::matrix(driver, 8, 1)?;
    let terms = Buffer::matrix(driver, 8, 4)?;
    launch(
        driver,
        driver.get_function(gradient, "mlp_value_grad_metrics")?,
        CUstream::null(),
        1,
        128,
        &[&prediction, &previous, &target, &slope, &terms],
        &[8],
    )?;
    driver.synchronize()?;
    let mut actual = [f32::NAN; 8];
    driver.copy_d2h(&mut actual, slope.data)?;
    // Torch 2.9.1+cu128 retains the clamped branch at equality, 2.14.0+cu130
    // drops it. Both use the same max tie split and forward values.
    let expected = if layout.per_step() {
        [0xbe4ccccd, 0xbe4ccccd, 0, 0xbe981aed]
    } else {
        [0xbe4ccccd, 0xbdcccccd, 0, 0xbe181aed]
    };
    check_tensor(Path::new("clamp gradient"), &actual, &signed(expected))?;
    driver.copy_d2h(&mut actual, terms.data)?;
    let expected = [0x3f23d70b, 0x3f23d70b, 0x3f23d70b, 0x3fb4bff9].map(f32::from_bits);
    for lane in actual.as_chunks::<4>().0.iter() {
        check_tensor(Path::new("clipped critic loss"), lane, &expected)?;
    }
    Ok(())
}
