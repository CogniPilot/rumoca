// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The sampler addresses batches in FIFO order. The shared representation
//! leaves the previous episode's frames in place until no sample can use them.
use super::super::super::{FRAMES, PELVIS, SENSOR, SNAP};
use super::{A, CRITIC, HORIZON, Kernel, Pool, Ptr, Result, U, Window};

const CAPACITY: u32 = 1000;
const THREADS: u32 = 256;

#[derive(Clone, Copy)]
pub(in crate::g1_sensitivity::window) enum Layout {
    Expanded,
    Shared,
}

impl Layout {
    pub(in crate::g1_sensitivity::window) fn from_version(version: usize) -> Result<Self> {
        match version {
            4 => Ok(Self::Expanded),
            6 => Ok(Self::Shared),
            _ => Err("unknown collector layout".into()),
        }
    }

    fn words(self) -> usize {
        match self {
            Self::Expanded => SNAP + CRITIC + FRAMES * SENSOR + PELVIS * 2,
            Self::Shared => SNAP + 2,
        }
    }

    fn slots(self) -> u32 {
        match self {
            Self::Expanded => CAPACITY,
            Self::Shared => CAPACITY + PELVIS as u32 - 1,
        }
    }

    fn reserve(self, updates: u32, full: bool) -> u32 {
        if full {
            return self.slots();
        }
        // The independent parity audit reconstructs a complete rollout.
        // Expanded rows include their own prefixes and can reuse slot zero.
        let audit = match self {
            Self::Expanded => 1,
            Self::Shared => HORIZON + 1,
        };
        let reachable = 1 + 2 * updates + updates / 2;
        reachable.max(audit).min(self.slots())
    }
}

#[derive(Default)]
struct Cursor {
    collected: u32,
}

impl Cursor {
    fn slot(&self, layout: Layout) -> u32 {
        self.collected % layout.slots()
    }

    fn filled(&self) -> u32 {
        (self.collected + 1).min(CAPACITY)
    }

    fn advance(&mut self) {
        self.collected += 1;
    }
}

// The reference calls its collector 1/0.4 times per update on average.
pub(super) fn steps(update: u32) -> u32 {
    2 + update % 2
}

pub(super) struct Replay {
    cursor: Cursor,
    pool: Ptr,
    n: u32,
    allocated: u32,
    layout: Layout,
}

impl Replay {
    pub(super) fn new(
        pool: &mut Pool<'_>,
        layout: Layout,
        updates: u32,
        full: bool,
    ) -> Result<Self> {
        let allocated = layout.reserve(updates, full);
        let stride = 4 * layout.words() * allocated as usize;
        let buffer = pool.rows(stride)?;
        let n = u32::try_from(pool.worlds())?;
        eprintln!(
            "collector storage {} bytes, {allocated} slots of {} words per lane",
            stride * n as usize,
            layout.words()
        );
        Ok(Self {
            cursor: Cursor::default(),
            pool: buffer,
            n,
            allocated,
            layout,
        })
    }

    pub(super) fn len(&self) -> u32 {
        self.n * self.cursor.filled()
    }

    fn row(&self) -> Result<Ptr> {
        let slot = self.cursor.slot(self.layout);
        if slot >= self.allocated {
            return Err("collector exceeded the planned horizon".into());
        }
        Ok(self.pool + 4 * self.layout.words() as u64 * u64::from(self.n) * u64::from(slot))
    }

    pub(super) fn read(
        &self,
        k: &Kernel<'_>,
        w: &Window<'_>,
        indices: Option<Ptr>,
        controls: Ptr,
        status: Ptr,
    ) -> Result<()> {
        let (pool, len) = match (self.layout, indices) {
            (Layout::Expanded, None) => (self.row()?, self.n),
            _ => (self.pool, self.len()),
        };
        let args = [
            A(pool),
            A(indices.unwrap_or(0)),
            U(len),
            A(controls),
            A(w.states),
            A(w.pre),
            A(w.hist),
            A(w.pelvis),
            A(status),
            U(self.cursor.collected),
            U(CAPACITY),
            U(self.allocated),
        ];
        let input = match self.layout {
            Layout::Expanded => &args[..9],
            Layout::Shared => &args[..],
        };
        k.launch("rmc_replay_read", self.n, THREADS, input)
    }

    pub(super) fn initialize(&mut self, k: &Kernel<'_>, w: &Window<'_>) -> Result<()> {
        self.cursor = Cursor::default();
        k.launch(
            "rmc_init_window",
            self.n.div_ceil(32),
            32,
            &[
                A(w.reset),
                A(w.reset),
                A(w.pre),
                A(w.restart_obs),
                A(w.error),
                U(self.n),
            ],
        )?;
        w.status()?;
        self.write(k, w, w.reset, w.pre)
    }

    pub(super) fn audit_next(&mut self, k: &Kernel<'_>, w: &Window<'_>) -> Result<()> {
        if matches!(self.layout, Layout::Expanded) {
            return self.write(k, w, w.last(w.states, SNAP, 1)?, w.last(w.pre, CRITIC, 1)?);
        }
        self.push(k, w)
    }

    pub(super) fn push(&mut self, k: &Kernel<'_>, w: &Window<'_>) -> Result<()> {
        self.cursor.advance();
        self.write(k, w, w.last(w.states, SNAP, 1)?, w.last(w.pre, CRITIC, 1)?)
    }

    pub(super) fn write(&self, k: &Kernel<'_>, w: &Window<'_>, state: Ptr, pre: Ptr) -> Result<()> {
        let args = [A(self.row()?), A(state), A(pre), A(w.hist), A(w.pelvis)];
        let input = match self.layout {
            Layout::Expanded => &args[..],
            Layout::Shared => &args[..3],
        };
        k.launch("rmc_replay_write", self.n, THREADS, input)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn preserves_every_sample_after_multiple_wraps() {
        let mut c = Cursor::default();
        let mut snapshots = vec![u32::MAX; Layout::Shared.slots() as usize];
        let mut samples = vec![u32::MAX; CAPACITY as usize];
        for tick in 0..=15000 {
            snapshots[c.slot(Layout::Shared) as usize] = tick;
            samples[c.slot(Layout::Expanded) as usize] = tick;
            assert_eq!(c.filled(), (tick + 1).min(CAPACITY));
            for row in 0..c.filled() {
                let t = tick - (tick + CAPACITY - row) % CAPACITY;
                assert_eq!(t, samples[row as usize]);
                for lag in [0, FRAMES as u32 - 1, PELVIS as u32 - 1] {
                    let source = t.saturating_sub(lag);
                    assert_eq!(
                        snapshots[(source % Layout::Shared.slots()) as usize],
                        source
                    );
                }
            }
            c.advance();
        }
    }

    #[test]
    fn reservation_covers_audit_and_reachable_writes() {
        assert!(Layout::from_version(5).is_err());
        assert_eq!(Layout::Expanded.reserve(10, false), 26);
        assert_eq!(Layout::Shared.reserve(10, false), 65);
        assert_eq!(Layout::Shared.reserve(10, true), 1095);
        assert_eq!(Layout::Shared.words(), 306);
        assert_eq!(Layout::Expanded.words(), 1596);
        let mut c = Cursor::default();
        for it in 0..6000 {
            for _ in 0..steps(it) {
                c.advance();
                for layout in [Layout::Shared, Layout::Expanded] {
                    assert!(c.slot(layout) < layout.reserve(it + 1, false));
                }
            }
            assert_eq!(c.collected, 5 * (it + 1) / 2);
        }
    }
}
