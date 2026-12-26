// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The BAM motor drives control, dry friction and viscous damping together.

use crate::{
    Arg, Buffers, CUdeviceptr, CUfunction, CudaDriver, Path, Result, Trace, episodes::Episodes,
    read, real, upload32,
};

pub(crate) struct Actuation {
    pub control: CUdeviceptr,
    pub dry: CUdeviceptr,
    pub damping: CUdeviceptr,
    pub servo: Option<Servo>,
}

pub(crate) struct Servo {
    pub function: CUfunction,
    pub held: CUfunction,
    pub forward: Vec<bool>,
    seeded: CUdeviceptr,
    motor: CUdeviceptr,
    supply: CUdeviceptr,
    pub(crate) target: CUdeviceptr,
    history: CUdeviceptr,
    load: CUdeviceptr,
}

fn schedule(episodes: &Episodes) -> (Vec<i32>, Vec<bool>) {
    // Mjlab reapplies the command to every actuator when any lane resets.
    // That extra call initializes the next batch's gearbox history.
    episodes
        .reset
        .chunks_exact(episodes.worlds)
        .enumerate()
        .map(|(tick, row)| {
            let seed = row.contains(&1);
            (i32::from(seed), tick % 4 == 0 && !seed)
        })
        .unzip()
}

#[test]
fn refresh_forces_once_per_decision_unless_a_lane_resets() {
    let mut flags = vec![0; 24];
    flags[0..2].fill(1);
    flags[17] = 1;
    let episodes = Episodes::new(flags).unwrap();
    let (seeds, refresh) = schedule(&episodes);
    assert_eq!(seeds, [1, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0]);
    assert!(refresh[4]);
    assert_eq!(refresh.iter().filter(|&&b| b).count(), 1);
}

impl Actuation {
    pub(crate) fn new(
        driver: &CudaDriver,
        trace: &Trace,
        episodes: &Episodes,
        servo: Option<&Path>,
        policy: bool,
    ) -> Result<Self> {
        let n = episodes.reset.len();
        let input = |name, count| real(driver, &trace.reals(name, count)?);
        let Some(cubin) = servo else {
            return Ok(Self {
                control: input("ctrl", n * 15)?,
                dry: input("dof_frictionloss", n * 21)?,
                damping: input("dof_damping", n * 21)?,
                servo: None,
            });
        };
        let module = driver.load_cubin(cubin)?;
        let (seeded, forward) = schedule(episodes);
        let width = 45 * episodes.worlds;
        let starts = trace.reals(
            "bam_history_start",
            width * seeded.iter().filter(|&&s| s == 1).count(),
        )?;
        let mut history = vec![f32::NAN; n * 45];
        let dest = history
            .chunks_exact_mut(width)
            .zip(&seeded)
            .filter(|(_, s)| **s == 1);
        for ((dst, _), src) in dest.zip(starts.chunks_exact(width)) {
            dst.copy_from_slice(src);
        }
        Ok(Self {
            control: driver.alloc::<f32>(n * 15)?,
            dry: real(driver, &vec![0.; n * 21])?,
            damping: real(driver, &vec![0.; n * 21])?,
            servo: Some(Servo {
                function: driver.get_function(module, "MicroDuckServo")?,
                held: driver.get_function(module, "MicroDuckHeldControl")?,
                forward,
                seeded: upload32(driver, &seeded)?,
                motor: input("bam_motor", 15 * 16)?,
                supply: input("bam_supply", n * 7)?,
                target: if policy {
                    real(driver, &vec![f32::NAN; n * 15])?
                } else {
                    input("bam_target", n * 15)?
                },
                history: real(driver, &history)?,
                load: driver.alloc::<f32>(n)?,
            }),
        })
    }

    pub(crate) fn arguments(&self, batch: &Buffers) -> Vec<Arg> {
        use Arg::{Address, Unsigned};
        let Some(servo) = &self.servo else {
            return vec![];
        };
        vec![
            Address(servo.motor),
            Address(servo.supply),
            Address(servo.target),
            Address(batch.qpos),
            Address(batch.velocity),
            Address(servo.history),
            Address(self.control),
            Address(self.dry),
            Address(self.damping),
            Address(servo.load),
            Address(batch.status),
            Address(batch.cursor),
            Unsigned(batch.worlds as u32),
            Address(batch.smooth),
            Address(batch.advanced),
            Address(servo.seeded),
        ]
    }

    fn fields(&self, servo: &Servo) -> [(&'static str, CUdeviceptr, usize); 6] {
        [
            ("bam_target", servo.target, 15),
            ("bam_history", servo.history, 45),
            ("bam_load", servo.load, 1),
            ("ctrl", self.control, 15),
            ("dof_frictionloss", self.dry, 21),
            ("dof_damping", self.damping, 21),
        ]
    }

    pub(crate) fn check_atomic(
        &self,
        driver: &CudaDriver,
        trace: &Trace,
        batch: &Buffers,
        warmup: bool,
    ) -> Result<()> {
        let servo = self
            .servo
            .as_ref()
            .ok_or("atomic training requires BAM actuation")?;
        for (key, ptr, width) in self.fields(servo) {
            let count = batch.samples * width;
            let actual = read(driver, ptr, count)?;
            if let Some(i) = actual.iter().position(|v| !v.is_finite()) {
                return Err(format!("nonfinite atomic {key}[{i}]").into());
            }
            // The first motor tick precedes any differences in solver reductions.
            if warmup {
                let first = batch.worlds * width;
                let expected = trace.real_range(key, count, 0..first)?;
                check_rows(key, width, &expected, &actual[..first])?;
            }
        }
        Ok(())
    }

    pub(crate) fn compare(&self, driver: &CudaDriver, trace: &Trace, n: usize) -> Result<()> {
        let Some(servo) = &self.servo else {
            return Ok(());
        };
        for (key, ptr, width) in self.fields(servo) {
            let actual = read(driver, ptr, n * width)?;
            let expected = trace.reals(key, n * width)?;
            check_rows(key, width, &expected, &actual)?;
            println!("{} {key} values matched bitwise", expected.len());
        }
        Ok(())
    }
}

fn check_rows(key: &str, width: usize, expected: &[f32], actual: &[f32]) -> Result<()> {
    for (lane, (target, value)) in expected
        .chunks_exact(width)
        .zip(actual.chunks_exact(width))
        .enumerate()
    {
        super::verify::same(key, lane, target, value)?;
    }
    Ok(())
}
