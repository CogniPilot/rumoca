// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Damped integration consumes the solution on the same device.

use super::{Arg, Buffers, CudaDriver, Result, Trace, kernel, read, real, scatter::Scatter};
use rumoca_exec_cuda::{CUmodule, CudaGraphStage as Stage, CudaKernelStage};

// A live scratch block holds both the initial Newton state and all subsequent
// sweeps. Neither the staged solve nor its conditional loop needs host readback.
pub(super) struct Solver<'a> {
    driver: &'a CudaDriver,
    module: CUmodule,
    worlds: usize,
    args: Vec<Arg>,
    repeat: [Arg; 1],
    scatter: &'a Scatter<'a>,
}

impl<'a> Solver<'a> {
    pub(super) fn new(
        driver: &'a CudaDriver,
        module: CUmodule,
        batch: &Buffers,
        trace: &Trace,
        scatter: &'a Scatter<'a>,
    ) -> Result<Self> {
        use Arg::{Address, Unsigned};
        let n = batch.samples;
        let input = |name, count| real(driver, &trace.reals(name, count)?);
        let remaining = driver.alloc_bytes(size_of::<i32>())?;
        let mut args = vec![
            Address(batch.smooth),
            Address(batch.rows),
            Address(batch.warm),
            Address(batch.qpos),
            Address(batch.velocity),
            Address(batch.actuation.damping),
            Address(input("tolerance", 1)?),
            Address(input("ls_tolerance", 1)?),
            Address(input("timestep", 1)?),
            Address(batch.advanced),
            Address(batch.status),
            Address(batch.cursor),
            Unsigned(batch.worlds as u32),
            Address(batch.reset),
            Unsigned(u32::try_from(n)?),
            Address(driver.alloc::<f32>(batch.worlds * 1024)?),
            Address(remaining),
        ];

        args.extend(scatter.pointers().map(Address));
        Ok(Self {
            driver,
            module,
            worlds: batch.worlds,
            args,
            repeat: [Address(remaining)],
            scatter,
        })
    }

    fn lanes(&self, name: &str, per_world: usize, after: &'static [usize]) -> Result<Stage<'_>> {
        Ok(kernel(
            self.driver.get_function(self.module, name)?,
            self.worlds * per_world,
            256,
            &self.args,
            after,
        ))
    }

    fn tile(
        &self,
        name: &str,
        threads: u32,
        bytes: u32,
        after: &'static [usize],
    ) -> Result<Stage<'_>> {
        Ok(Stage::Kernel(CudaKernelStage {
            function: self.driver.get_function(self.module, name)?,
            grid: [self.worlds as u32, 1, 1],
            block: [threads, 1, 1],
            shared_bytes: bytes,
            arguments: &self.args,
            predecessors: after,
        }))
    }

    pub(super) fn iteration(&self) -> Result<Vec<Stage<'_>>> {
        let [keys, count] = self.scatter.reset_stages();
        Ok(vec![
            self.lanes("MicroDuckRay", 21, &[])?,
            self.tile("MicroDuckLine", 32, 0, &[0])?,
            self.lanes("MicroDuckConstraint", 64, &[1])?,
            self.lanes("MicroDuckChangeHessian", 231, &[2])?,
            self.lanes("MicroDuckTranspose", 21, &[2])?,
            self.lanes("MicroDuckScale", 1, &[4])?,
            keys,
            count,
            self.lanes("MicroDuckGradient", 21, &[5, 6, 7])?,
            self.scatter.stage(&[8]),
            self.tile("MicroDuckSearch", 32, 2512, &[3, 9])?,
            self.lanes("MicroDuckDone", 1, &[10])?,
        ])
    }

    pub(super) fn solve<'s>(&'s self, body: &'s [Stage<'s>]) -> Result<Vec<Stage<'s>>> {
        let [keys, count] = self.scatter.reset_stages();
        let repeat = CudaKernelStage {
            function: self.driver.get_function(self.module, "MicroDuckContinue")?,
            grid: [1; 3],
            block: [1; 3],
            shared_bytes: 0,
            arguments: &self.repeat,
            predecessors: &[],
        };
        Ok(vec![
            self.tile("MicroDuckSmoothSolve", 32, 3744, &[])?,
            self.lanes("MicroDuckInit", 1, &[])?,
            self.lanes("MicroDuckSeed", 21, &[0, 1])?,
            self.lanes("MicroDuckResidual", 64, &[2])?,
            self.lanes("MicroDuckMomentum", 21, &[2])?,
            self.lanes("MicroDuckConstraint", 64, &[3])?,
            self.lanes("MicroDuckTranspose", 21, &[5])?,
            keys,
            count,
            self.lanes("MicroDuckGradient", 21, &[4, 6, 7, 8])?,
            self.scatter.stage(&[9]),
            self.tile("MicroDuckHessian", 128, 7744, &[5])?,
            self.tile("MicroDuckSearch", 32, 2512, &[10, 11])?,
            Stage::While {
                body,
                repeat,
                predecessors: &[12],
            },
            self.lanes("MicroDuckRecover", 21, &[13])?,
        ])
    }

    pub(super) fn integrate<'s>(
        &'s self,
        mut solve: Vec<Stage<'s>>,
        next: &'s [Arg],
    ) -> Result<Vec<Stage<'s>>> {
        // A forward refresh ends at force recovery. Only real ticks advance
        // the state history and cursor.
        solve.push(self.tile("MicroDuckDampedSolve", 32, 3744, &[14])?);
        solve.push(self.lanes("MicroDuckIntegrate", 1, &[15])?);
        solve.push(kernel(
            self.driver.get_function(self.module, "MicroDuckNext")?,
            1,
            1,
            next,
            &[16],
        ));
        Ok(solve)
    }
}

pub(super) fn compare(batch: &Buffers, driver: &CudaDriver, trace: &Trace) -> Result<()> {
    let n = batch.samples;
    let advanced = read(driver, batch.advanced, n * 193)?;
    let counts = trace.ints("nefc", n)?;
    let mut failures = 0;
    for (key, width, offset) in [
        ("qacc_smooth", 21, 0),
        ("next_qacc_warmstart", 21, 21),
        ("qfrc_constraint", 21, 42),
        ("efc_force", 64, 63),
        ("next_qpos", 22, 127),
        ("next_qvel", 21, 149),
        // MuJoCo publishes the Newton acceleration in both fields. The
        // implicit damping correction is private to its velocity update.
        ("qacc", 21, 21),
        ("solver_niter", 1, 191),
        ("nefc", 1, 192),
    ] {
        let expected = if offset >= 191 {
            trace.ints(key, n)?.into_iter().map(|v| v as f32).collect()
        } else {
            trace.reals(key, n * width)?
        };
        let mut mismatch = 0;
        let mut checked = 0;
        let mut peak = 0.0_f32;
        for (index, &target) in expected.iter().enumerate() {
            if key == "efc_force" && index % 64 >= counts[index / 64] as usize {
                continue;
            }
            let value = advanced[(index / width) * 193 + offset + index % width];
            checked += 1;
            if target.to_bits() == value.to_bits() {
                continue;
            }
            if mismatch == 0 {
                eprintln!("{key} at {index}: expected {target}, got {value}");
            }
            peak = peak.max((target - value).abs());
            mismatch += 1;
        }
        println!("{key} mismatched {mismatch}/{checked} values, peak absolute difference {peak}");
        failures += mismatch;
    }
    if failures > 0 {
        return Err(format!("{failures} differing solve outputs").into());
    }
    Ok(())
}
