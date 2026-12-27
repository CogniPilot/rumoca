// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Four physical steps at fixed control, external end-state seed. Read the
//! same pinned trace as the forward gate, outside any timed region.
use super::{
    Batch, DIFF, INPUT, NQ, NU, NV, OUTPUT, Result, Rule, STATE, evaluate, evaluate_interval,
};
use rumoca_exec_cuda::{CUmodule, CudaDriver};
use std::{fs, path::Path};

const TICKS: usize = 4;
const RECORD: usize = STATE + NV + 4;

fn read(dir: &Path, key: &str, count: usize) -> Result<Vec<f32>> {
    let file = dir.join(format!("{key}.bin"));
    let bytes = fs::read(&file)?;
    let values = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect::<Vec<_>>();
    if bytes.len() != count * 4 || !values.iter().all(|v| v.is_finite()) {
        return Err(format!("invalid trajectory field {}", file.display()).into());
    }
    Ok(values)
}

fn gather(dir: &Path, n: usize, keys: &[(&str, usize)]) -> Result<Vec<f32>> {
    let stride = keys.iter().map(|(_, len)| *len).sum::<usize>();
    let mut out = vec![0.; stride * n];
    let mut at = 0;
    for &(key, len) in keys {
        let field = read(dir, key, n * len)?;
        for (row, source) in out.chunks_exact_mut(stride).zip(field.chunks_exact(len)) {
            row[at..at + len].copy_from_slice(source);
        }
        at += len;
    }
    Ok(out)
}

#[derive(Default)]
struct Delta {
    error: f64,
    norm: f64,
    max: f64,
    scaled: f64,
    worst: (usize, f32, f32),
    changed: usize,
}
impl Delta {
    fn update(&mut self, k: usize, a: f32, b: f32) {
        let diff = (f64::from(a) - f64::from(b)).abs();
        let scaled = diff / (1. + f64::from(b.abs()));
        self.error += diff * diff;
        self.norm += f64::from(b).powi(2);
        self.max = self.max.max(diff);
        self.changed += usize::from(a.to_bits() != b.to_bits());
        if self.scaled < scaled {
            self.scaled = scaled;
            self.worst = (k, a, b);
        }
    }
    fn relative(&self) -> f64 {
        (self.error / self.norm.max(f64::EPSILON)).sqrt()
    }
    fn report(&self, key: &str) {
        println!(
            "{key} relL2={:.5e} max={:.5e} scaled={:.5e} changed={} worst={:?}",
            self.relative(),
            self.max,
            self.scaled,
            self.changed,
            self.worst
        );
    }
}

fn check_flags(dir: &Path, n: usize) -> Result<()> {
    let flags = fs::read(dir.join("adjoint_flags.bin"))?;
    let tape = fs::read(dir.join("flags.bin"))?;
    if flags.len() != 4 * n || tape.len() != 4 * TICKS * n {
        return Err("invalid G1 reference status shape".into());
    }
    let mut diagnostics = [0; 3];
    for (word, records) in flags
        .as_chunks::<4>()
        .0
        .iter()
        .zip(tape.as_chunks::<{ 4 * TICKS }>().0.iter())
    {
        let mask = u32::from_le_bytes(*word);
        let all = records
            .as_chunks::<4>()
            .0
            .iter()
            .fold(0, |bits, f| bits | u32::from_le_bytes(*f));
        // Upstream tape.py flags. Keep all refactors, unconverged solves and
        // singular systems in the comparison. Reject skipped or mismatched rows.
        if mask != all || mask & !0x700 != 0 {
            return Err(format!("invalid adjoint flags {mask:#x}, tape {all:#x}").into());
        }
        for (i, c) in diagnostics.iter_mut().enumerate() {
            *c += usize::from(mask & (1 << (8 + i)) != 0);
        }
    }
    println!(
        "reference refactors={} nonconverged={} singular={}",
        diagnostics[0], diagnostics[1], diagnostics[2]
    );
    Ok(())
}

fn walking_ticks(dir: &Path, walking: &Batch, n: usize) -> Result<bool> {
    let expected = read(dir, "ticks", n * TICKS * RECORD)?;
    let mut state = Delta::default();
    let mut counts = 0;
    for (i, row) in walking.next.as_chunks::<OUTPUT>().0.iter().enumerate() {
        let at = (i % n * TICKS + i / n) * RECORD;
        let tick = &expected[at..at + RECORD];
        for k in 0..STATE + NV {
            state.update(at + k, row[k], tick[k]);
        }
        counts += usize::from(row[STATE + NV..STATE + NV + 3] != tick[STATE + NV..STATE + NV + 3]);
    }
    state.report("forest ticks");
    println!("forest changed counts={counts}");
    Ok(state.changed == 0 && counts == 0)
}

fn walking_check(dir: &Path, walking: &Batch, n: usize) -> Result<bool> {
    let state = gather(dir, n, &[("next_q", NQ), ("next_v", NV), ("next_w", NV)])?;
    let grad = gather(dir, n, &[("grad_q", NQ), ("grad_v", NV), ("grad_u", NU)])?;
    let mut deltas: [Delta; 6] = Default::default();
    let last = &walking.next[(TICKS - 1) * n * OUTPUT..];
    for (w, row) in last.as_chunks::<OUTPUT>().0.iter().enumerate() {
        for k in 0..STATE + NV {
            let flat = w * (STATE + NV) + k;
            deltas[usize::from(k >= NQ) + usize::from(k >= STATE)].update(
                flat,
                row[k],
                state[flat],
            );
        }
    }
    for (k, (&actual, &reference)) in walking.gradient.iter().zip(&grad).enumerate() {
        let j = k % DIFF;
        deltas[3 + usize::from(j >= NQ) + usize::from(j >= STATE)].update(k, actual, reference);
    }
    println!(
        "forest walking {}",
        dir.file_name().unwrap_or_default().to_string_lossy()
    );
    for (key, part) in ["next_q", "next_v", "next_w", "grad_q", "grad_v", "grad_u"]
        .iter()
        .zip(&deltas)
    {
        part.report(key);
    }
    Ok(walking_ticks(dir, walking, n)?
        && deltas[..3].iter().all(|d| d.changed == 0)
        && deltas[3..]
            .iter()
            .all(|d| d.relative() < 1e-4 && d.scaled < 1e-3))
}

pub(crate) fn compare(
    driver: &CudaDriver,
    module: CUmodule,
    dir: &Path,
    n: usize,
    walking: Option<&Path>,
) -> Result<bool> {
    let mut x = gather(
        dir,
        n,
        &[
            ("q", NQ),
            ("v", NV),
            ("w", NV),
            ("u", NU),
            ("friction", 1),
            ("com", 3),
        ],
    )?;
    let mut seed = gather(dir, n, &[("cot_q", NQ), ("cot_v", NV)])?;
    let reference = gather(dir, n, &[("grad_q", NQ), ("grad_v", NV), ("grad_u", NU)])?;
    let ticks = read(dir, "ticks", n * TICKS * RECORD)?;
    check_flags(dir, n)?;
    let resident = evaluate_interval(driver, module, &x, &seed, Rule::Exact, TICKS)?;
    let mut ok = true;
    if let Some(reference) = walking {
        let batch = evaluate_interval(driver, module, &x, &seed, Rule::Walking, TICKS)?;
        ok = walking_check(reference, &batch, n)?;
    }
    let mut gradients = vec![0.; n * DIFF];
    let mut state = Delta::default();
    let mut counts = 0usize;
    let mut frames = Vec::new();
    for t in 0..TICKS {
        let step = evaluate(driver, module, &x, &seed, Rule::Exact)?;
        Batch::same_bits(
            &step.next,
            &resident.next[t * n * OUTPUT..(t + 1) * n * OUTPUT],
        )?;
        for (w, (input, next)) in x
            .as_chunks_mut::<INPUT>()
            .0
            .iter_mut()
            .zip(step.next.as_chunks::<OUTPUT>().0.iter())
            .enumerate()
        {
            let offset = (w * TICKS + t) * RECORD;
            for k in 0..STATE + NV {
                state.update(offset + k, next[k], ticks[offset + k]);
            }
            if next[STATE + NV..STATE + NV + 3]
                != ticks[offset + STATE + NV..offset + STATE + NV + 3]
            {
                counts += 1;
            }
            let old = frames.len();
            frames.extend_from_slice(input);
            debug_assert_eq!(frames.len() - old, INPUT);
            input[..STATE + NV].copy_from_slice(&next[..STATE + NV]);
        }
    }
    for frame in frames.rchunks_exact(n * INPUT) {
        let step = evaluate(driver, module, frame, &seed, Rule::Exact)?;
        for ((previous, total), bar) in seed
            .as_chunks_mut::<STATE>()
            .0
            .iter_mut()
            .zip(gradients.as_chunks_mut::<DIFF>().0.iter_mut())
            .zip(step.gradient.as_chunks::<DIFF>().0.iter())
        {
            previous.copy_from_slice(&bar[..STATE]);
            total[..STATE].copy_from_slice(previous);
            for j in STATE..DIFF {
                total[j] += bar[j];
            }
        }
    }
    Batch::same_bits(&gradients, &resident.gradient)?;
    let mut parts: [Delta; 3] = Default::default();
    for (k, (&a, &b)) in gradients.iter().zip(&reference).enumerate() {
        let j = k % DIFF;
        parts[usize::from(j >= NQ) + usize::from(j >= STATE)].update(k, a, b);
    }
    println!(
        "case={} worlds={n} changed counts={counts} resident=bitwise",
        dir.file_name().unwrap_or_default().to_string_lossy()
    );
    state.report("state");
    for (key, part) in ["q", "v", "u"].iter().zip(&parts) {
        part.report(key);
    }
    Ok(ok
        && counts == 0
        && state.max < 1e-4
        && parts.iter().all(|d| d.relative() < 1e-4 && d.scaled < 1e-3))
}
