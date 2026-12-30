// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional pose snapshots from the actual post-step kinematics saved for reverse AD.
//! No renderer or network operations run in the training loop.

use super::{
    Args, CudaDriver, H, Plan, Result, Rng, Session, Tape, Weights, enqueue, rollout::Rollout,
};
use std::{fs, path::Path};

const CACHE_WORDS: usize = 509;
const LINKS: usize = 30;
const LANES_PER_FRAME: u32 = 512;
// Retain at least four samples per world for interpolation on a full deployment.
pub(super) const MAX_LANES: u32 = LANES_PER_FRAME * H / 4;
const BYTES_PER_POSE: usize = (LINKS + 1) * 7 * 4;

pub(super) fn restore(driver: &CudaDriver, actor: &Weights, path: &Path) -> Result<()> {
    let bytes = fs::read(path)?;
    if bytes.len() != actor.len() as usize * 4
        || !bytes
            .as_chunks::<4>()
            .0
            .iter()
            .all(|&b| f32::from_le_bytes(b).is_finite())
    {
        return Err("invalid carry policy checkpoint".into());
    }
    driver.copy_bytes_h2d(actor.values, &bytes)?;
    driver.copy_bytes_h2d(actor.average, &bytes)?;
    Ok(())
}

// The first 97 values are post-step state and load feedback. The 30 link
// records contain position, wxyz orientation and both velocities.
fn append(out: &mut Vec<u8>, row: &[f32]) -> Result<()> {
    for pose in row[97..487]
        .as_chunks::<13>()
        .0
        .iter()
        .map(|x| &x[..7])
        .chain([&row[36..43]])
    {
        if pose.iter().any(|x| !x.is_finite()) {
            return Err("nonfinite carry pose".into());
        }
        for &v in pose {
            out.extend_from_slice(&v.to_le_bytes());
        }
    }
    Ok(())
}

// Bound readback by reducing the temporal sampling rate, never the requested
// lane count. The viewer interpolates poses over the same 64-decision window.
fn sample_stride(count: usize) -> u32 {
    (count
        .div_ceil(LANES_PER_FRAME as usize)
        .max(1)
        .next_power_of_two()) as u32
}

// A cached pose precedes the reset in carry_finish. Mark the *next* visible
// pose even if the termination happened at an unsampled physics decision.
fn reset_flags(metrics: &[f32], width: usize, count: usize, stride: usize, out: &mut Vec<u8>) {
    out.extend(std::iter::repeat_n(0, count));
    let intervals = metrics.chunks_exact(8 * width * stride);
    for interval in intervals.take(H as usize / stride - 1) {
        for i in 0..count {
            let reset = interval
                .chunks_exact(8 * width)
                .any(|row| row[8 * i + 2] != 0.);
            out.push(u8::from(reset));
        }
    }
}

pub(super) fn publish(
    args: &Args,
    t: &Tape,
    driver: &CudaDriver,
    update: u32,
    metrics: &[f32],
) -> Result<()> {
    let count = args.preview_worlds as usize;
    let stride = sample_stride(count);
    let frames = H / stride;
    let mut bytes = Vec::with_capacity(16 + count * frames as usize * (BYTES_PER_POSE + 1));
    bytes.extend_from_slice(b"G1P2");
    for word in [update, args.preview_worlds, frames] {
        bytes.extend_from_slice(&word.to_le_bytes());
    }
    let mut rows = vec![0f32; count * CACHE_WORDS];
    for tick in (0..H).step_by(stride as usize) {
        let offset = u64::from(tick * t.n) * CACHE_WORDS as u64 * 4;
        driver.copy_d2h(&mut rows, t.cache + offset)?;
        for row in rows.as_chunks::<CACHE_WORDS>().0 {
            append(&mut bytes, row)?;
        }
    }
    reset_flags(metrics, t.n as usize, count, stride as usize, &mut bytes);
    let tmp = args.output.join("poses.tmp");
    fs::write(&tmp, &bytes)?;
    fs::rename(tmp, args.output.join("poses.bin"))?;
    Ok(())
}

/// Replay the policy without exploration noise, from frame zero. This one
/// nominal trajectory is for inspection, separate from the perturbed trials.
pub(super) fn clip(
    args: &Args,
    session: &Session<'_, '_>,
    rollout: &Rollout<'_>,
    rng: &mut Rng,
    average: bool,
) -> Result<()> {
    let t = session.t;
    let driver = session.driver;
    let mut p = Plan::new(driver, session.m.fit);
    session.actor.pack(&mut p, average)?;
    let packed = p.capture(session.blas)?;
    enqueue(&packed)?;
    t.begin(driver, session.m, 3, 0, 0, rng)?;
    let mut bytes = Vec::with_capacity(16 + 656 * BYTES_PER_POSE);
    bytes.extend_from_slice(b"G1P1");
    bytes.extend_from_slice(&0u32.to_le_bytes());
    bytes.extend_from_slice(&1u32.to_le_bytes());
    bytes.extend_from_slice(&0u32.to_le_bytes());
    // Only complete H-step windows need a successor. For an even H the
    // rolling history already occupies slot zero when the cursor rewinds.
    const { assert!(H.is_multiple_of(2)) };
    let mut state = vec![0f32; t.replay.state_words() * t.n as usize];
    let mut metrics = vec![0f32; 8 * H as usize * t.n as usize];
    let mut count = 0u32;
    let mut reward = 0.;
    'windows: while count < 656 {
        let steps = H.min(656 - count);
        rollout.forward(steps, average)?;
        driver.synchronize()?;
        session.check()?;
        driver.copy_d2h(&mut metrics[..(8 * steps * t.n) as usize], t.metrics)?;
        for tick in 0..steps {
            let mut row = [0f32; CACHE_WORDS];
            let offset = u64::from(tick * t.n) * CACHE_WORDS as u64 * 4;
            driver.copy_d2h(&mut row, t.cache + offset)?;
            append(&mut bytes, &row)?;
            count += 1;
            let m = (8 * tick * t.n) as usize;
            reward += f64::from(metrics[m]);
            if metrics[m + 2] != 0. {
                break 'windows;
            }
        }
        // Retain all physical state, including contact warm starts and progress.
        let last = t.states + u64::from(steps) * state.len() as u64 * 4;
        driver.copy_d2h(&mut state, last)?;
        driver.copy_h2d(t.states, &state)?;
        driver.copy_bytes_h2d(t.clock, &0u32.to_le_bytes())?;
    }
    bytes[12..16].copy_from_slice(&count.to_le_bytes());
    println!(
        "Nominal policy replay {count}/656 decisions, return {:.6}",
        reward / (656. * 0.14)
    );
    let tmp = args.output.join("clip.tmp");
    fs::write(&tmp, &bytes)?;
    fs::rename(tmp, args.output.join("clip.bin"))?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn every_lane_fits_the_pose_budget() {
        for n in 1..=MAX_LANES as usize {
            let stride = sample_stride(n);
            assert_eq!(H % stride, 0);
            assert!(H / stride >= 4);
            let bytes = 16 + H as usize / stride as usize * n * (BYTES_PER_POSE + 1);
            assert!(bytes <= 28 * 1024 * 1024);
        }
    }
    #[test]
    fn reset_between_samples_applies_to_the_next_frame_of_only_that_lane() {
        let mut metrics = vec![0.; H as usize * 8 * 3];
        for (tick, lane) in [(0, 0), (3, 1), (4, 0), (7, 2), (63, 0)] {
            metrics[8 * (tick * 3 + lane) + 2] = 1.;
        }
        let mut flags = vec![];
        reset_flags(&metrics, 3, 2, 4, &mut flags);
        assert_eq!(flags.len(), 32);
        assert_eq!(&flags[..6], &[0, 0, 1, 1, 1, 0]);
        assert!(flags[6..].iter().all(|&flag| flag == 0));
    }

    #[test]
    fn skips_velocities_and_appends_box_at_end() {
        let row: Vec<_> = (0..CACHE_WORDS).map(|v| v as f32).collect();
        let mut bytes = Vec::new();
        append(&mut bytes, &row).unwrap();
        assert_eq!(bytes.len(), BYTES_PER_POSE);
        let words: Vec<_> = bytes
            .as_chunks::<4>()
            .0
            .iter()
            .map(|&v| f32::from_le_bytes(v))
            .collect();
        assert_eq!(words[7], 110.);
        assert_eq!(&words[210..], &row[36..43]);
    }
}
