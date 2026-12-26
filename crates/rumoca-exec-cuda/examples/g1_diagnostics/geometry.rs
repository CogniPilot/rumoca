// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare contact rows using stable pair and endpoint identities. Report order
//! separately because it still matters for floating-point reductions.
use super::{CONTACTS, PHYSICAL, ROWS, Result, STRIDE, field};
use std::{collections::BTreeMap, fs, path::Path};

const POINT: usize = 80;
const SLOTS: usize = 3 + 2 * ROWS;
const POINTS: usize = SLOTS + CONTACTS;
pub(crate) const GEOMETRY: usize = POINTS + POINT * CONTACTS;

#[derive(Default, Clone, Copy)]
struct Difference {
    n: usize,
    changed: usize,
    peak: f64,
    step: usize,
    column: usize,
}

impl Difference {
    fn add(&mut self, i: usize, x: &[f32], y: &[f32]) {
        assert_eq!(x.len(), y.len());
        for (j, (&a, &b)) in x.iter().zip(y).enumerate() {
            self.n += 1;
            self.changed += usize::from(a.to_bits() != b.to_bits());
            let delta = (f64::from(a) - f64::from(b)).abs();
            if delta > self.peak {
                self.peak = delta;
                self.step = i;
                self.column = j;
            }
        }
    }

    fn report(&self, case: &str, label: &str) -> bool {
        if self.n > 0 {
            println!(
                "{case} Nabla {label}, {}/{} different FP32 values, peak |Δ|={:.6e} at step {}, column {}",
                self.changed, self.n, self.peak, self.step, self.column
            );
        }
        self.changed == 0
    }
}

type Identity = (i32, i32);

struct Frame<'a> {
    points: &'a [f32],
    slots: Vec<i32>,
    weights: &'a [f32],
    targets: &'a [f32],
    limits: usize,
    rows: usize,
}

fn integer(x: f32, bound: usize) -> Result<usize> {
    if x.fract() != 0. || !(0.0..=bound as f32).contains(&x) {
        return Err(format!("invalid G1 stage index {x} beyond {bound}").into());
    }
    Ok(x as usize)
}

impl Frame<'_> {
    fn offsets(&self) -> Result<BTreeMap<Identity, (usize, usize)>> {
        let mut map = BTreeMap::new();
        let mut r = self.limits;
        for (i, point) in self.points.as_chunks::<POINT>().0.iter().enumerate() {
            let key = (integer(point[0], 501)? as i32, self.slots[i]);
            if !(0..4).contains(&key.1) || map.insert(key, (i, r)).is_some() {
                return Err(format!("invalid or duplicate G1 pair and slot {key:?}").into());
            }
            r += match integer(point[1], 3)? {
                1 => 1,
                3 => 4,
                _ => return Err("invalid G1 contact dimension".into()),
            };
        }
        if r != self.rows {
            return Err("G1 contact and limit rows do not partition the solver input".into());
        }
        Ok(map)
    }

    fn point(&self, i: usize) -> &[f32] {
        &self.points[i * POINT..(i + 1) * POINT]
    }
}

const LABELS: [&str; 10] = [
    "gap",
    "position",
    "frame",
    "support",
    "Jacobian",
    "limit weights",
    "limit targets",
    "contact weights",
    "contact targets",
    "targets in solver order",
];

#[derive(Default)]
struct Audit {
    delta: [Difference; LABELS.len()],
    reordered: usize,
}

impl Audit {
    fn compare(&mut self, i: usize, a: Frame<'_>, b: Frame<'_>) -> Result<()> {
        let left = a.offsets()?;
        let right = b.offsets()?;
        if left.keys().ne(right.keys()) {
            return Err(format!("G1 contact identity mismatch at step {i}").into());
        }
        self.reordered += usize::from(left != right);
        let d = &mut self.delta;
        d[5].add(i, &a.weights[..a.limits], &b.weights[..b.limits]);
        d[6].add(i, &a.targets[..a.limits], &b.targets[..b.limits]);
        d[9].add(i, &a.targets[..a.rows], &b.targets[..b.rows]);
        for (key, (l, r)) in left {
            let (m, s) = right[&key];
            let (x, y) = (a.point(l), b.point(m));
            if x[1..3] != y[1..3] {
                return Err(
                    format!("G1 contact dimension or support mismatch at {i}, {key:?}").into(),
                );
            }
            let n = integer(x[2], 16)?;
            d[0].add(i, &x[3..4], &y[3..4]);
            d[1].add(i, &x[4..7], &y[4..7]);
            d[2].add(i, &x[7..16], &y[7..16]);
            d[3].add(i, &x[16..16 + n], &y[16..16 + n]);
            for k in [32, 48, 64] {
                d[4].add(i, &x[k..k + n], &y[k..k + n]);
            }
            let width = if x[1] == 1. { 1 } else { 4 };
            d[7].add(i, &a.weights[r..r + width], &b.weights[s..s + width]);
            d[8].add(i, &a.targets[r..r + width], &b.targets[s..s + width]);
        }
        Ok(())
    }
}

struct Tape {
    points: Vec<f32>,
    rows: Vec<f32>,
    pairs: Vec<i32>,
    cursor: usize,
}

impl Tape {
    fn read(dir: &Path, steps: usize) -> Result<Self> {
        let path = dir.join("contacts.bin");
        let size = usize::try_from(path.metadata()?.len())?;
        if size > steps * POINT * CONTACTS * 4 || size % (POINT * 4) != 0 {
            return Err("invalid G1 contact tape size".into());
        }
        let pairs = fs::read(dir.join("pairs.bin"))?;
        if pairs.len() != steps * CONTACTS * 2 * 4 {
            return Err("invalid G1 pair table length".into());
        }
        Ok(Self {
            points: field(dir, "contacts", size / 4)?,
            rows: field(dir, "rows", steps * 2 * ROWS)?,
            pairs: pairs
                .as_chunks::<4>()
                .0
                .iter()
                .copied()
                .map(i32::from_le_bytes)
                .collect(),
            cursor: 0,
        })
    }

    fn sample(&mut self, i: usize, tick: &[f32]) -> Result<Frame<'_>> {
        let n = integer(tick[PHYSICAL + 1], CONTACTS)?;
        let rows = integer(tick[PHYSICAL + 2], ROWS)?;
        let limits = integer(tick[PHYSICAL + 3], rows)?;
        let range = self.cursor..self.cursor + n * POINT;
        self.cursor = range.end;
        let points = self.points.get(range).ok_or("short G1 contact tape")?;
        let coeff = &self.rows[i * 2 * ROWS..];
        let mut slots = Vec::with_capacity(n);
        for (j, point) in points.as_chunks::<POINT>().0.iter().enumerate() {
            let offset = 2 * (i * CONTACTS + j);
            if point[0] != self.pairs[offset] as f32 {
                return Err("G1 contact replay and tape disagree on pair ID".into());
            }
            slots.push(self.pairs[offset + 1]);
        }
        Ok(Frame {
            points,
            slots,
            weights: &coeff[..ROWS],
            targets: &coeff[ROWS..ROWS * 2],
            limits,
            rows,
        })
    }
}

fn sample<'a>(record: &'a [f32], tick: &[f32]) -> Result<Frame<'a>> {
    if record[..3] != tick[PHYSICAL + 1..PHYSICAL + 4] {
        return Err("different contact, row or limit counts".into());
    }
    let n = integer(record[0], CONTACTS)?;
    let slots = record[SLOTS..SLOTS + n]
        .iter()
        .map(|&s| integer(s, 3).map(|slot| slot as i32))
        .collect::<Result<_>>()?;
    Ok(Frame {
        points: &record[POINTS..POINTS + n * POINT],
        slots,
        weights: &record[3..3 + ROWS],
        targets: &record[3 + ROWS..SLOTS],
        limits: integer(record[2], ROWS)?,
        rows: integer(record[1], ROWS)?,
    })
}

pub(super) fn check(dir: &Path, case: &str, state: &[f32], ticks: &[f32]) -> Result<()> {
    let steps = ticks.len() / STRIDE;
    if steps == 0 || !ticks.len().is_multiple_of(STRIDE) || state.len() != steps * GEOMETRY {
        return Err("invalid G1 geometry array".into());
    }
    let mut tape = Tape::read(dir, steps)?;
    let mut audit = Audit::default();
    for (i, (record, tick)) in state
        .as_chunks::<GEOMETRY>()
        .0
        .iter()
        .zip(ticks.as_chunks::<STRIDE>().0.iter())
        .enumerate()
    {
        audit.compare(i, sample(record, tick)?, tape.sample(i, tick)?)?;
    }
    if tape.cursor != tape.points.len() {
        return Err("unused G1 contacts in capture".into());
    }
    println!(
        "{case} reordered {}/{steps} G1 contact lists",
        audit.reordered
    );
    let mut ok = audit.reordered == 0;
    for (label, d) in LABELS.into_iter().zip(audit.delta) {
        ok &= d.report(case, label);
    }
    if !ok {
        return Err("G1 contact stages differ".into());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture() -> ([f32; GEOMETRY], [f32; STRIDE]) {
        let mut record = [0.; GEOMETRY];
        let mut tick = [0.; STRIDE];
        // One limit, a normal, and a four-row pyramid.
        record[..3].copy_from_slice(&[2., 6., 1.]);
        tick[PHYSICAL + 1..].copy_from_slice(&record[..3]);
        for base in [3, 3 + ROWS] {
            record[base..base + 6].copy_from_slice(&[10., 20., 30., 40., 50., 60.]);
        }
        record[POINTS..POINTS + 4].copy_from_slice(&[14., 1., 1., -0.005]);
        record[POINTS + POINT..POINTS + POINT + 4].copy_from_slice(&[33., 3., 2., -0.02]);
        record[SLOTS + 1] = 1.;
        (record, tick)
    }

    #[test]
    fn align_rows_by_pair_and_endpoint_but_report_different_solver_order() -> Result<()> {
        let (a, tick) = fixture();
        let mut b = a;
        b[SLOTS..SLOTS + 2].swap(0, 1);
        b[POINTS..POINTS + 2 * POINT].rotate_left(POINT);
        for base in [3, 3 + ROWS] {
            b[base + 1..base + 6].rotate_left(1);
        }
        let mut audit = Audit::default();
        audit.compare(7, sample(&a, &tick)?, sample(&b, &tick)?)?;
        assert_eq!(audit.reordered, 1);
        assert!(audit.delta[..9].iter().all(|field| field.changed == 0));
        assert_eq!(audit.delta[9].changed, 5);
        Ok(())
    }

    #[test]
    fn slot_support_and_jacobian_are_independent_checks() -> Result<()> {
        let (a, tick) = fixture();
        for offset in [SLOTS, POINTS + 2] {
            let mut b = a;
            b[offset] += 1.;
            assert!(
                Audit::default()
                    .compare(0, sample(&a, &tick)?, sample(&b, &tick)?)
                    .is_err()
            );
        }
        let mut b = a;
        b[POINTS + POINT + 65] = f32::EPSILON;
        let mut audit = Audit::default();
        audit.compare(9, sample(&a, &tick)?, sample(&b, &tick)?)?;
        assert_eq!(audit.delta[4].changed, 1);
        assert_eq!(audit.delta[4].n, 9);
        assert_eq!(audit.delta[4].step, 9);
        Ok(())
    }
}
