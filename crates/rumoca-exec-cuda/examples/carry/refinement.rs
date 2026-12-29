// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fixed-duration step refinement on the same held command, primal and cotangent.
use super::{
    Capture, INPUT, N, Path, Result,
    carry_interval::gradient::inputs,
    field,
    guards::{self, screen},
    status,
};
use crate::{
    g1_plant::{Interval, Rule, Scene},
    g1_sensitivity::checkpoint,
};
use rumoca_exec_cuda::{CUmodule, CudaDriver, CudaGraph};

const SCENE: Scene = Scene::new(true);
const STATE: usize = SCENE.state();
const OUTPUT: usize = SCENE.output();
const GRAD: usize = SCENE.gradient();
const TICKS: [usize; 4] = [2, 4, 8, 16];
const BASE: usize = 1;

struct Run {
    states: Vec<Vec<f32>>,
    gradient: Vec<f32>,
}

fn capture<'a>(physics: &'a mut Interval<'_>, data: &Capture) -> Result<CudaGraph<'a>> {
    let (record, ..) = checkpoint(physics)?;
    let driver = physics.pool.driver();
    let (initial, seed) = inputs(data);
    driver.copy_h2d(physics.frames[0].x, &initial)?;
    driver.copy_h2d(physics.seed, &seed)?;
    driver.copy_bytes_h2d(physics.status, &vec![0xff; N * 4])?;
    let mut ops = Vec::new();
    physics.append_step(&mut ops, Rule::Exact, true, Some(record))?;
    physics.append_pullback(&mut ops, Rule::Exact, Some(record))?;
    physics.capture(&ops)
}

fn read(physics: &Interval<'_>) -> Result<Run> {
    let driver = physics.pool.driver();
    status(driver, physics.status, N)?;
    let mut states = vec![vec![f32::NAN; N * OUTPUT]; physics.frames.len()];
    for (frame, out) in physics.frames.iter().zip(&mut states) {
        driver.copy_d2h(out, frame.z)?;
        if out
            .as_chunks::<OUTPUT>()
            .0
            .iter()
            .any(|x| !x[..STATE].iter().all(|v| v.is_finite()))
        {
            return Err("non-finite state during step refinement".into());
        }
    }
    let mut gradient = vec![f32::NAN; N * GRAD];
    driver.copy_d2h(&mut gradient, physics.frames[0].gradient)?;
    if !gradient.iter().all(|v| v.is_finite()) {
        return Err("non-finite gradient during step refinement".into());
    }
    Ok(Run { states, gradient })
}

impl Run {
    fn last(&self, i: usize) -> &[f32] {
        &self.states[self.states.len() - 1][i * OUTPUT..i * OUTPUT + STATE]
    }

    fn action(&self, i: usize) -> &[f32] {
        &self.gradient[i * GRAD + STATE..(i + 1) * GRAD]
    }

    // The semi-implicit position update is an independent duration witness
    // in a replay. Using a wrong cubin for a tick count invalidates the sweep.
    fn verify_duration(&self, data: &Capture) -> Result<()> {
        let h = 0.02_f32 / self.states.len() as f32;
        let mut moved = false;
        for (i, row) in data.inputs.as_chunks::<INPUT>().0.iter().enumerate() {
            moved |= self.verify_hinges(i, h, &row[7..36])?;
        }
        if !moved {
            return Err("no observable hinge motion to verify step size".into());
        }
        Ok(())
    }

    fn verify_hinges<'a>(&'a self, i: usize, h: f32, mut q: &'a [f32]) -> Result<bool> {
        let mut moved = false;
        for out in &self.states {
            let p = &out[i * OUTPUT..(i + 1) * OUTPUT];
            let next = &p[7..36];
            if !consistent(h, q, &p[49..78], next) {
                return Err(format!("wrong step size at sample {i} for {h} s").into());
            }
            moved |= q != next;
            q = next;
        }
        Ok(moved)
    }

    fn verify(&self, dir: &Path) -> Result<()> {
        const ROW: usize = 254;
        let expected = field(dir, "step4", N * ROW)?;
        for (i, row) in expected.as_chunks::<ROW>().0.iter().enumerate() {
            let gradient = &self.gradient[i * GRAD..(i + 1) * GRAD];
            let actual = self.last(i).iter().chain(gradient);
            let target = row[..STATE].iter().chain(&row[ROW - GRAD..]);
            if actual.zip(target).any(|(x, y)| x.to_bits() != y.to_bits()) {
                return Err(format!("step refinement baseline disagrees at sample {i}").into());
            }
        }
        Ok(())
    }
}

fn consistent(h: f32, q: &[f32], v: &[f32], next: &[f32]) -> bool {
    q.iter()
        .zip(v)
        .zip(next)
        .all(|((&x, &rate), &result)| h.mul_add(rate, x).to_bits() == result.to_bits())
}

fn square(x: &[f32], y: &[f32]) -> f64 {
    x.iter()
        .zip(y)
        .map(|(&a, &b)| (f64::from(a) - f64::from(b)).powi(2))
        .sum()
}

fn report(run: &Run, fine: &Run, group: &str, include: impl Fn(usize) -> bool) {
    let mut distances = Vec::new();
    let mut rates = 0.;
    let mut action = 0.;
    let mut power = 0.;
    for i in (0..N).filter(|&i| include(i)) {
        let x = run.last(i);
        let y = fine.last(i);
        distances.push(1000. * square(&x[36..39], &y[36..39]).sqrt());
        rates += square(&x[78..81], &y[78..81]);
        action += square(run.action(i), fine.action(i));
        power += fine
            .action(i)
            .iter()
            .map(|&v| f64::from(v).powi(2))
            .sum::<f64>();
    }
    let n = distances.len();
    if n == 0 {
        return;
    }
    distances.sort_unstable_by(f64::total_cmp);
    let p95 = distances[(95 * n).div_ceil(100) - 1];
    let rms_speed = (rates / n as f64).sqrt();
    let error = (action / power).sqrt();
    let ticks = run.states.len();
    println!(
        "step comparison ticks={ticks} group={group} samples={n} box_p95_mm={p95:.6} box_velocity_rms_m_s={rms_speed:.6} command_vjp_relative_l2={error:.6}"
    );
}

pub(super) fn run(
    driver: &CudaDriver,
    base: CUmodule,
    data: &Capture,
    dir: &Path,
    path: &Path,
    floor: &Path,
) -> Result<()> {
    let module = driver.load_cubin(floor)?;
    let mut trials = Vec::new();
    for ticks in TICKS {
        let cubin = if ticks == 4 {
            base
        } else {
            driver.load_cubin(&path.join(format!("{ticks}-ticks/carry.cubin")))?
        };
        trials.push(Interval::for_scene(driver, cubin, SCENE, N, ticks)?);
    }
    let [a, b, c, d] = trials.as_mut_slice() else {
        return Err("invalid refinement sweep".into());
    };
    let times = guards::measure(
        driver,
        &[
            capture(a, data)?,
            capture(b, data)?,
            capture(c, data)?,
            capture(d, data)?,
        ],
    )?;
    let runs = trials.iter().map(read).collect::<Result<Vec<_>>>()?;
    runs[BASE].verify(dir)?;
    for r in &runs {
        r.verify_duration(data)?;
    }
    let fine = &runs[3];
    let fine_points = guards::endpoints(driver, module, data, &fine.states, OUTPUT)?;
    let truth = screen::changes(&fine_points);
    for (i, r) in runs.iter().enumerate() {
        let ticks = TICKS[i];
        println!(
            "step refinement ticks={ticks} worlds={N} forward_reverse_ns={}",
            times[i]
        );
        if i == 3 {
            continue;
        }
        screen::same_path(driver, module, &fine_points, ticks)?;
        let points = guards::endpoints(driver, module, data, &r.states, OUTPUT)?;
        let flags = screen::screen(driver, module, &points, &truth)?;
        report(r, fine, "all", |_| true);
        report(r, fine, "screen-clear", |j| flags[j] == 0);
        report(r, fine, "no-fine-sign-change", |j| truth[j] == 0);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    #[test]
    fn rejects_wrong_duration_or_velocity() {
        let q = [1., -1.];
        let v = [1., 2.];
        let y = [1.005, -0.99];
        assert!(super::consistent(0.005, &q, &v, &y));
        assert!(!super::consistent(0.01, &q, &v, &y));
        assert!(!super::consistent(0.005, &q, &[1., -2.], &y));
    }
}
