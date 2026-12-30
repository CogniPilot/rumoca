// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare an implicit constrained step and its full state/control pullback
//! with independent perturbations. Keep the Newton warm start fixed.
#![allow(unsafe_code)]

mod action_targets;
mod actor_regression;
mod carry;
mod g1_plant;
mod g1_sensitivity;
mod training_cost;
mod training_host;
mod training_plan;
mod training_residency;

use g1_plant::{DIFF, INPUT, NQ, NU, NV, OUTPUT, Result, Rule, STATE};
use g1_sensitivity::{Batch, evaluate};
use rumoca_exec_cuda::{CUmodule, CudaDriver};
use std::{env, fs, path::Path};

fn home(file: &Path) -> Result<[f32; NQ]> {
    let source = fs::read_to_string(file)?;
    let (_, rest) = source
        .split_once("constant Real home[36] = {")
        .ok_or("expected G1 home pose")?;
    let (values, _) = rest.split_once('}').ok_or("incomplete home pose")?;
    let q = values
        .split(',')
        .map(|s| s.trim().parse::<f32>())
        .collect::<std::result::Result<Vec<_>, _>>()?;
    Ok(q.try_into().map_err(|_| "incorrect home pose width")?)
}

fn sample(q: &[f32; NQ], height: f32, stop: bool) -> [f32; INPUT] {
    let mut data = [0.; INPUT];
    data[..NQ].copy_from_slice(q);
    data[2] += height;
    if stop {
        data[10] = -0.1;
    }
    for j in 0..NV {
        data[NQ + j] = 0.08 * (1.1 * j as f32).cos();
    }
    for j in 0..NU {
        data[STATE + NV + j] = data[7 + j] + 0.004 * (j as f32).sin();
    }
    data[STATE + NV + NU..].copy_from_slice(&[1., 0.002, -0.001, 0.003]);
    data
}

fn index(j: usize) -> usize {
    if j < STATE { j } else { j + NV }
}

fn differential(x: &[f32], next: &[f32], j: usize, seed: &[f32], first: usize) -> f64 {
    let dx = f64::from(x[first * INPUT + index(j)]) - f64::from(x[(first + 1) * INPUT + index(j)]);
    (0..STATE)
        .map(|k| {
            let dy =
                f64::from(next[first * OUTPUT + k]) - f64::from(next[(first + 1) * OUTPUT + k]);
            dy * f64::from(seed[k]) / dx
        })
        .sum()
}

fn check(
    driver: &CudaDriver,
    module: CUmodule,
    point: [f32; INPUT],
    transition: bool,
) -> Result<f64> {
    let seed: Vec<f32> = (0..STATE)
        .map(|j| 0.25 * (0.37 * (j + 1) as f32).sin())
        .collect();
    let mut x = point.to_vec();
    // The contact impedance transition is one millimetre wide. Perturb
    // the configuration on a finer grid there. The step for rates and
    // commands remains larger to keep subtraction noise small in FP32.
    const H: f32 = 1. / 1024.;
    for j in 0..DIFF {
        // Translating vertically changes every foot gap one for one.
        let h = match j {
            2 if transition => H / 32.,
            j if transition && j < NQ => H / 16.,
            _ => H,
        };
        for sign in [1., -1.] {
            let mut row = point;
            row[index(j)] += h * sign;
            x.extend(row);
        }
    }
    let Batch { next, gradient, .. } = evaluate(
        driver,
        module,
        &x,
        &seed.repeat(x.len() / INPUT),
        Rule::Exact,
    )?;
    let counts = STATE + NV + 1..STATE + NV + 3;
    if next
        .as_chunks::<OUTPUT>()
        .0
        .iter()
        .any(|row| row[counts.clone()] != next[counts.clone()])
    {
        return Err("perturbation changed the contact or constraint row count".into());
    }
    let mut worst = (0., 0, 0., 0.);
    for (j, &adj) in gradient[..DIFF].iter().enumerate() {
        let fd = differential(&x, &next, j, &seed, 1 + 2 * j);
        let bar = f64::from(adj);
        let scaled = (bar - fd).abs() / (1. + fd.abs().max(bar.abs()));
        if !scaled.is_finite() {
            return Err("invalid difference".into());
        }
        if scaled > worst.0 {
            worst = (scaled, j, bar, fd);
        }
    }
    let stats = &next[STATE + NV..STATE + NV + 3];
    println!(
        "z={} knee={} transition={transition} stats={stats:?} max_scaled={:.6e} j={} vjp={:.6e} fd={:.6e}",
        point[2], point[10], worst.0, worst.1, worst.2, worst.3,
    );
    Ok(worst.0)
}

fn check_policy(driver: &CudaDriver, module: CUmodule, q: &[f32; NQ]) -> Result<()> {
    let mut x = sample(q, 0.5, false);
    // Zero rates and setpoints isolate the saturated drive. Both feedback
    // forms must then round to the same effort on every joint.
    x[NQ..STATE + NV + NU].fill(0.);
    x[STATE + NV] = 4.;
    let mut seed = [0.; STATE];
    seed[NQ + 6] = 1.;
    let exact = evaluate(driver, module, &x, &seed, Rule::Exact)?;
    let training = evaluate(driver, module, &x, &seed, Rule::Walking)?;
    if exact.next != training.next
        || exact.gradient[STATE] != 0.
        || training.gradient[STATE] != 0.
        || training.gradient[NQ + 6] == exact.gradient[NQ + 6]
    {
        return Err("expected a change only in the saturated drive gradient".into());
    }
    Ok(())
}

fn main() -> Result<()> {
    let mut args = env::args_os().skip(1);
    let cubin = args.next().ok_or("missing cubin")?;
    let mode = args.next().ok_or("missing Data.mo or --objective")?;
    let objective = mode == "--objective" || mode == "--cycle";
    let driver = CudaDriver::new()?;
    driver.in_context(|| {
        let module = driver.load_cubin(Path::new(&cubin))?;
        match mode.to_str() {
            Some("--compare-normalized") => {
                return actor_regression::normalized::device::check(&driver, module, args);
            }
            Some("--carry-train") => return carry::train::run(&driver, module, args),
            Some("--starts") => return carry::starts::run(&driver, module, args),
            Some("--carry") => return carry::run(&driver, module, args),
            Some("--window") => return g1_sensitivity::window::run(&driver, module, args),
            _ => {}
        }
        if objective {
            let physics = if mode == "--cycle" {
                let cubin = args.next().ok_or("missing interval module")?;
                Some(driver.load_cubin(Path::new(&cubin))?)
            } else {
                None
            };
            let source = args.next().ok_or("missing tree inputs")?;
            let n = args
                .next()
                .ok_or("missing world count")?
                .to_string_lossy()
                .parse()?;
            if !args.next().is_some_and(|s| s == "--walking") {
                return Err("missing --walking".into());
            }
            let root = args.next().ok_or("missing task directory")?;
            if let Some(physics) = physics {
                return g1_sensitivity::cycle::check(
                    &driver,
                    physics,
                    module,
                    n,
                    Path::new(&source),
                    Path::new(&root),
                    args,
                );
            }
            return g1_sensitivity::objective::check(&driver, module, n, Path::new(&root), args);
        }
        let q = home(Path::new(&mode))?;
        check_policy(&driver, module, &q)?;
        if let Some(dir) = args.next() {
            let n = args
                .next()
                .ok_or("missing world count")?
                .to_string_lossy()
                .parse::<usize>()?;
            let mut rest = args.peekable();
            let walking = rest
                .next_if(|s| s == "--walking")
                .map(|_| rest.next().ok_or("missing walking reference"))
                .transpose()?;
            let measure = rest.next_if(|s| s == "--time-interval").is_some();
            let mut ok = true;
            if n == 0 || n > 1 << 20 || rest.peek().is_none() {
                return Err("invalid G1 reference batch".into());
            }
            for name in rest {
                ok &= g1_sensitivity::replay::compare(
                    &driver,
                    module,
                    &Path::new(&dir).join(&name),
                    n,
                    walking
                        .as_ref()
                        .map(|root| Path::new(root).join(&name))
                        .as_deref(),
                    measure,
                )?;
            }
            if !ok {
                return Err("G1 four-tick comparison failed".into());
            }
            return Ok(());
        }
        let mut worst = 0.0f64;
        for (height, stop) in [(0.5, false), (0.5, true), (-0.005, false), (0., false)] {
            worst = worst.max(check(
                &driver,
                module,
                sample(&q, height, stop),
                height == 0.,
            )?);
        }
        if worst > 0.002 {
            return Err("constrained pullback differs from central differences".into());
        }
        Ok(())
    })
}
