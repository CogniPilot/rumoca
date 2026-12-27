// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate all four ticks separately from the final-output timer.

pub(crate) mod rollout;
mod split;

use super::super::{
    Args, CUfunction, CudaDriver, Output, PHYSICAL, Result, STRIDE, TRACE, execute,
};
use rumoca_exec_cuda::CudaStagePair;

pub(crate) const FINAL: usize = PHYSICAL + 3;

fn exact(what: &str, actual: &[f32], expected: &[f32]) -> Result<()> {
    if actual.is_empty() || actual.len() != expected.len() {
        return Err(format!("missing or incomplete {what}").into());
    }
    for (index, (&x, &y)) in actual.iter().zip(expected).enumerate() {
        if !x.is_finite() || x.to_bits() != y.to_bits() {
            return Err(format!("{what} differs at word {index}, {x} vs {y}").into());
        }
    }
    Ok(())
}

fn final_state(trace: &[f32], output: &[f32], status: &[i32]) -> Result<()> {
    if status.is_empty()
        || trace.len() != status.len() * TRACE
        || output.len() != status.len() * FINAL
    {
        return Err("incomplete timed G1 workload".into());
    }
    for (world, &code) in status.iter().enumerate() {
        if code != 0 {
            return Err(format!("timed G1 world {world} returned {code}").into());
        }
        let start = (world + 1) * TRACE - STRIDE;
        exact(
            "timed G1 final output",
            &output[world * FINAL..(world + 1) * FINAL],
            &trace[start..start + FINAL],
        )
        .map_err(|e| format!("world {world}: {e}"))?;
    }
    Ok(())
}

pub(crate) enum Expected<'a> {
    Trace(&'a [f32]),
    Final(&'a [f32]),
}

pub(crate) fn replay(
    driver: &CudaDriver,
    kernels: [CUfunction; 2],
    pair: Option<CudaStagePair>,
    args: &Args,
    name: &str,
    inputs: [Vec<f32>; 6],
    reference: Expected<'_>,
) -> Result<Output> {
    let [diagnostic, timed] = kernels;
    let check = Args {
        trace_cubin: None,
        warp_maps: false,
        split: false,
        check_only: true,
        ..args.clone()
    };
    let (trace, codes, _) = execute(driver, diagnostic, &check, name, inputs.clone())?;
    if codes.iter().any(|&x| x != 0) {
        return Err("G1 diagnostic status failure".into());
    }
    match reference {
        Expected::Trace(ticks) => exact("four-tick G1 trace vs NablaEngine", &trace, ticks)?,
        Expected::Final(state) => final_state(&trace, state, &codes)?,
    }
    let (output, status, elapsed) = if let Some(pair) = pair {
        split::execute(driver, pair, args, name, inputs, &trace)?
    } else {
        execute(driver, timed, args, name, inputs)?
    };
    final_state(&trace, &output, &status)?;
    println!(
        "{name}: {} trace and {} final words matched bitwise",
        trace.len(),
        output.len()
    );
    Ok((trace, status, elapsed))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_world_must_report_the_exact_last_state_and_counters() {
        let mut trace = vec![0.; TRACE * 2];
        trace[TRACE - STRIDE] = 7.;
        trace[2 * TRACE - 2] = 4.;
        let mut output = vec![0.; FINAL * 2];
        output[0] = 7.;
        output[2 * FINAL - 1] = 4.;
        final_state(&trace, &output, &[0, 0]).unwrap();
        assert!(final_state(&trace, &output, &[0, 1]).is_err());
        assert!(final_state(&trace, &output[..FINAL], &[0, 0]).is_err());
        output[2 * FINAL - 1] = 5.;
        assert!(final_state(&trace, &output, &[0, 0]).is_err());
        assert!(exact("trace", &[0.], &[-0.]).is_err());
        assert!(exact("trace", &[f32::NAN], &[f32::NAN]).is_err());
    }
}
