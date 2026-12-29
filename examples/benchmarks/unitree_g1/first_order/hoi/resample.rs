// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Read the pinned clip, evaluate the generated Modelica sampling function
//! and pack solver inputs. Use one-sided stencils only at the endpoints.
mod motion;

use std::{env, fs};

const RAW: usize = 395;
const FPS: usize = 30;
const HZ: usize = 50;
const FRAMES: usize = 1 + (RAW - 1) * HZ / FPS;
type Pose = [f64; 43];
type Rates = [f64; 41];

fn frame(
    rows: &[Pose],
    index: usize,
    last: &Pose,
    first: &Pose,
    width: usize,
) -> Result<(Pose, Rates), motion::SolveError> {
    let lo = (index * FPS / HZ).min(RAW - 2);
    let left = lo as f64 / FPS as f64;
    let elapsed = index as f64 * (1.0 / HZ as f64) - left;
    let period = (lo + 1) as f64 / FPS as f64 - left;
    let duration = width as f64 / HZ as f64;
    let (q, v) = motion::apply(
        &rows[lo],
        &rows[lo + 1],
        last,
        first,
        &[elapsed, period, duration],
    )?;
    let q = Pose::try_from(q).map_err(|_| motion::SolveError::FunctionFault)?;
    let v = Rates::try_from(v).map_err(|_| motion::SolveError::FunctionFault)?;
    Ok((q, v))
}

fn resample(rows: &[Pose]) -> Result<Vec<u8>, motion::SolveError> {
    let mut poses = vec![[0.; 43]; FRAMES];
    let mut rates = vec![[0.; 41]; FRAMES];
    for i in 0..FRAMES {
        let last = i.saturating_sub(1);
        let earlier = i.saturating_sub(2);
        let (pose, v) = frame(rows, i, &poses[last], &poses[earlier], (i - earlier).max(1))?;
        poses[i] = pose;
        rates[last] = v;
    }
    let end = FRAMES - 1;
    rates[end] = frame(rows, end, &poses[end - 1], &poses[end - 1], 1)?.1;
    let mut output = Vec::with_capacity(FRAMES * 84 * 4);
    for (q, v) in poses.iter().zip(rates.iter()) {
        for &x in q.iter().chain(v) {
            output.extend_from_slice(&(x as f32).to_le_bytes());
        }
    }
    Ok(output)
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let source = env::args_os().nth(1).ok_or("missing pose data")?;
    let output = env::args_os().nth(2).ok_or("missing output path")?;
    let bytes = fs::read(source)?;
    if bytes.len() != RAW * 43 * 8 {
        return Err("wrong motion clip length".into());
    }
    let mut rows = vec![[0.; 43]; RAW];
    for (dst, src) in rows.iter_mut().flatten().zip(bytes.as_chunks::<8>().0) {
        *dst = f64::from_le_bytes(*src);
    }
    let result = resample(&rows).map_err(|e| format!("motion operator failed {e:?}"))?;
    if result
        .as_chunks::<4>()
        .0
        .iter()
        .any(|&b| !f32::from_le_bytes(b).is_finite())
    {
        return Err("motion reference has a non-finite component".into());
    }
    fs::write(output, result)?;
    Ok(())
}
