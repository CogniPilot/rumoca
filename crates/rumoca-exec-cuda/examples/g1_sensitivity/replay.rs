// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Four physical steps at fixed control, external end-state seed. Read the
//! same pinned trace as the forward gate, outside any timed region.
mod timing;

use super::{
    BODY_ROWS, Batch, DIFF, INPUT, NQ, NU, NV, OUTPUT, Result, Rule, STATE, evaluate,
    evaluate_interval,
};
use rumoca_exec_cuda::{CUmodule, CudaDriver};
use std::{fs, path::Path};

const TICKS: usize = 4;
const RECORD: usize = STATE + NV + 4;

pub(super) fn read(dir: &Path, key: &str, count: usize) -> Result<Vec<f32>> {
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
pub(super) struct Delta {
    error: f64,
    norm: f64,
    max: f64,
    scaled: f64,
    first: Option<(usize, f32, f32)>,
    worst: (usize, f32, f32),
    changed: usize,
}
impl Delta {
    pub(super) fn update(&mut self, k: usize, a: f32, b: f32) {
        let diff = (f64::from(a) - f64::from(b)).abs();
        let scaled = diff / (1. + f64::from(b.abs()));
        self.error += diff * diff;
        self.norm += f64::from(b).powi(2);
        self.max = self.max.max(diff);
        if a.to_bits() != b.to_bits() {
            self.first.get_or_insert((k, a, b));
            self.changed += 1;
        }
        if self.scaled < scaled {
            self.scaled = scaled;
            self.worst = (k, a, b);
        }
    }
    fn relative(&self) -> f64 {
        (self.error / self.norm.max(f64::EPSILON)).sqrt()
    }
    fn identical(&self) -> bool {
        self.changed == 0 && self.error.is_finite()
    }
    pub(super) fn within(&self, relative: f64, floor: f64) -> bool {
        self.error.is_finite()
            && self.norm.is_finite()
            && self.scaled < relative
            && (self.relative() < relative || self.scaled < floor)
    }
    pub(super) fn report(&self, key: &str) {
        println!(
            "{key} relL2={:.5e} max={:.5e} scaled={:.5e} changed={} worst={:?} first={:?}",
            self.relative(),
            self.max,
            self.scaled,
            self.changed,
            self.worst,
            self.first,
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
    Ok(state.identical() && counts == 0)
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
    Ok(walking_ticks(dir, walking, n)? && deltas.iter().all(Delta::identical))
}

const CHANNELS: [(&str, usize); 5] = [
    ("qn", NQ),
    ("xp", BODY_ROWS * 3),
    ("xq", BODY_ROWS * 4),
    ("cv", BODY_ROWS * 6),
    ("sc", BODY_ROWS * 3),
];

fn check_channels(
    dir: &Path,
    n: usize,
    channels: &[(&str, usize)],
    actual: &[f32],
) -> Result<bool> {
    let expected = gather(dir, n, channels)?;
    if expected.len() != actual.len() {
        return Err("invalid motion width".into());
    }
    let stride = actual.len() / n;
    let mut left = 0;
    let mut ok = true;
    for &(key, width) in channels {
        let mut delta = Delta::default();
        for w in 0..n {
            let offset = w * stride + left;
            for k in offset..offset + width {
                delta.update(k, actual[k], expected[k]);
            }
        }
        delta.report(key);
        ok &= delta.identical();
        left += width;
    }
    Ok(ok)
}

fn motion_check(
    driver: &CudaDriver,
    module: CUmodule,
    dir: &Path,
    x: &[f32],
    seed: &[f32],
    walking: &Batch,
) -> Result<bool> {
    let n = x.len() / INPUT;
    let names = CHANNELS.map(|(key, width)| (format!("cot_{key}"), width));
    let cotangent = gather(
        dir,
        n,
        &names.each_ref().map(|(key, width)| (key.as_str(), *width)),
    )?;
    let full = super::evaluate_seeded(
        driver,
        module,
        x,
        super::Seed::Motion(seed, &cotangent),
        Rule::Walking,
        TICKS,
    )?;
    Batch::same_bits(&walking.next, &full.next)?;
    let mut ok = check_channels(dir, n, &CHANNELS, &full.motion)?;
    let kin = [("kin_q", NQ), ("kin_v", NV)];
    ok &= check_channels(dir, n, &kin, &full.combined)?;
    let fields = [("full_q", NQ), ("full_v", NV), ("full_u", NU)];
    ok &= check_channels(dir, n, &fields, &full.gradient)?;
    Ok(ok)
}

pub(crate) fn compare(
    driver: &CudaDriver,
    module: CUmodule,
    dir: &Path,
    n: usize,
    walking: Option<&Path>,
    measure: bool,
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
    let seed = gather(dir, n, &[("cot_q", NQ), ("cot_v", NV)])?;
    let reference = gather(dir, n, &[("grad_q", NQ), ("grad_v", NV), ("grad_u", NU)])?;
    let ticks = read(dir, "ticks", n * TICKS * RECORD)?;
    check_flags(dir, n)?;
    let resident = evaluate_interval(driver, module, &x, &seed, Rule::Exact, TICKS)?;
    let mut ok = true;
    if let Some(reference) = walking {
        let batch = evaluate_interval(driver, module, &x, &seed, Rule::Walking, TICKS)?;
        ok = walking_check(reference, &batch, n)?;
        ok &= motion_check(driver, module, reference, &x, &seed, &batch)?;
    }
    let mut gradients = Vec::new();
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
        // Pass the incoming control gradient to each independent launch. A
        // separate host sum would round the actuator product before addition.
        let input = if gradients.is_empty() {
            super::Seed::State(&seed)
        } else {
            super::Seed::Tail(&gradients)
        };
        gradients = super::evaluate_seeded(driver, module, frame, input, Rule::Exact, 1)?.gradient;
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
    ok &= counts == 0 && state.identical() && parts.iter().all(Delta::identical);
    if ok && measure {
        timing::run(driver, module, &frames[..n * INPUT], &seed, &resident)?;
    }
    Ok(ok)
}

#[cfg(test)]
mod tests {
    use super::Delta;

    #[test]
    fn task_tolerance_checks_both_the_peak_and_the_group_error() {
        let mut group = Delta::default();
        group.update(0, 1e-7, 0.);
        assert!(group.within(1e-4, 1e-6));
        group.update(1, 3e-6, 0.);
        assert!(!group.within(1e-4, 1e-6));
        group.update(2, 100., 100.);
        assert!(group.within(1e-4, 1e-6));
        group.update(3, 2e-4, 0.);
        assert!(!group.within(1e-4, 1e-6));
        for value in [f32::INFINITY, f32::NEG_INFINITY, f32::NAN] {
            let mut invalid = Delta::default();
            invalid.update(0, value, value);
            assert!(!invalid.within(1e-4, 1e-6));
        }
    }

    #[test]
    fn exact_replay_rejects_one_ulp_signed_zero_and_matching_nonfinite_values() {
        for (actual, reference) in [
            (1.0_f32.next_up(), 1.0_f32),
            (-0.0, 0.0),
            (f32::NAN, f32::NAN),
            (f32::INFINITY, f32::INFINITY),
        ] {
            let mut group = Delta::default();
            group.update(0, 1., 1.);
            assert!(group.identical());
            group.update(1, actual, reference);
            assert!(!group.identical());
        }
    }
}
