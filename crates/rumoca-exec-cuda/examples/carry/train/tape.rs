// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Native clip, collected states, and reverse sweep tape.
use super::{
    A, Args, Blas, CudaDriver, CudaGraph, H, Modules, Plan, Pool, Ptr, Result, Rng, Session, U,
    rollout::Rollout,
};
use crate::carry::{
    floats,
    starts::{upload, upload_labels},
};
use crate::training_host;
use std::fs;

const FRAME_WORDS: usize = 93;
const HISTORY_WORDS: usize = 10 * FRAME_WORDS;
const STATE_WORDS: usize = 125 + 29 + 13 + 4;
const DYNAMIC_WORDS: u32 = 93 + 51 + 39;

#[derive(Clone, Copy, Debug, PartialEq)]
enum Layout {
    Full,
    Recent,
    Window,
    First,
    Columns,
    JointFrame,
}

/// The original draw distribution needs nine older rows before its oldest
/// sample. Each row retains one observation, or just gravity if the other
/// channels can be reconstructed from the saved state and action.
#[derive(Clone, Copy)]
pub(super) struct Replay {
    capacity: u32,
    slots: u32,
    words: usize,
    layout: Layout,
}

impl Replay {
    fn new(
        capacity: u32,
        history_words: Option<u32>,
        state_words: Option<u32>,
        post_words: Option<u32>,
        collect: [bool; 3],
    ) -> Result<Self> {
        // Each supported ABI has one set of dimensions and gather kernels.
        // Reject conflicting declarations before allocating the tape.
        let ports = (history_words, state_words, post_words, collect);
        let layout = match ports {
            (None, None, None, [false, false, false]) => Layout::Full,
            (Some(264), None, None, [false, false, false]) => Layout::Recent,
            (Some(264), Some(171), None, [false, false, false]) => Layout::Window,
            (Some(264), Some(171), None, [true, false, false]) => Layout::First,
            (Some(264), Some(171), Some(DYNAMIC_WORDS), [false, true, true]) => Layout::Columns,
            (Some(174), Some(171), Some(DYNAMIC_WORDS), [false, true, true]) => Layout::JointFrame,
            _ => return Err("inconsistent carry state, history or observation bindings".into()),
        };
        Self::from_layout(layout, capacity)
    }

    fn from_layout(layout: Layout, capacity: u32) -> Result<Self> {
        let slots = if layout == Layout::Full {
            capacity
        } else {
            capacity.checked_add(9).ok_or("history slot overflow")?
        };
        let words = STATE_WORDS
            + match layout {
                Layout::Full => HISTORY_WORDS,
                Layout::JointFrame => 3,
                _ => FRAME_WORDS,
            };
        Ok(Self {
            capacity,
            slots,
            words,
            layout,
        })
    }

    fn bind(driver: &CudaDriver, modules: Modules, capacity: u32) -> Result<Self> {
        let has = |name| driver.has_function(modules.task, name);
        let words = |name| driver.optional_global_u32(modules.task, name);
        let replay = Self::new(
            capacity,
            words("carry_history_words")?,
            words("carry_state_words")?,
            words("carry_post_words")?,
            [
                has("carry_collect_pre")?,
                has("carry_collect_inputs")?,
                has("carry_collect_post")?,
            ],
        )?;
        for name in [
            "carry_begin",
            "carry_begin_history",
            "carry_begin_window",
            "carry_begin_columns",
            "carry_begin_joint_frame",
        ] {
            if has(name)? != (name == replay.begin_kernel()) {
                return Err(format!("inconsistent carry start binding {name}").into());
            }
        }
        Ok(replay)
    }

    pub(super) fn packed(self) -> bool {
        matches!(self.layout, Layout::Columns | Layout::JointFrame)
    }

    pub(super) fn collect_pre(self) -> bool {
        self.layout == Layout::First || self.packed()
    }

    fn rolling(self) -> bool {
        !matches!(self.layout, Layout::Full | Layout::Recent)
    }

    fn window_words(self) -> usize {
        if self.rolling() { 2 * HISTORY_WORDS } else { 0 }
    }

    pub(super) fn state_words(self) -> usize {
        if self.rolling() {
            STATE_WORDS
        } else {
            STATE_WORDS + HISTORY_WORDS
        }
    }

    fn depth(updates: u32) -> u32 {
        (1 + (5 * updates) / 2).min(1000)
    }

    pub(super) fn mapped_stride(updates: u32) -> Result<u64> {
        let layout = Self::from_layout(Layout::JointFrame, Self::depth(updates))?;
        Ok(layout.mapped_size(1)?.get().try_into()?)
    }

    fn mapped_size(self, worlds: usize) -> Result<std::num::NonZeroUsize> {
        if self.layout != Layout::JointFrame {
            return Err("mapped replay requires the joint frame gather".into());
        }
        worlds
            .checked_mul(self.slots as usize)
            .and_then(|rows| rows.checked_mul(self.words))
            .and_then(|words| words.checked_mul(4))
            .and_then(std::num::NonZeroUsize::new)
            .ok_or_else(|| "invalid replay allocation size".into())
    }

    fn allocate(self, pool: &mut Pool<'_>, mapped: bool) -> Result<Ptr> {
        if !mapped {
            return pool.rows(4 * self.words * self.slots as usize);
        }
        let bytes = self.mapped_size(pool.worlds())?;
        let budget = training_host::budget()?;
        if bytes.get() as u64 > budget {
            return Err(
                format!("mapped replay needs {bytes} bytes, host budget {budget} bytes").into(),
            );
        }
        eprintln!("Mapped replay requires {bytes} host bytes with budget {budget}");

        pool.allocate_bytes(bytes.get(), mapped)
    }

    fn begin_kernel(self) -> &'static str {
        match self.layout {
            Layout::Full => "carry_begin",
            Layout::Recent => "carry_begin_history",
            Layout::Window | Layout::First => "carry_begin_window",
            Layout::Columns => "carry_begin_columns",
            Layout::JointFrame => "carry_begin_joint_frame",
        }
    }

    /// Convert a logical draw to the latest occurrence of its slot. The
    /// world index is independent of wraparound in either ring.
    fn address(self, latest: u32, worlds: u32, draw: u32) -> u32 {
        let age = (latest + self.capacity - draw / worlds) % self.capacity;
        ((latest - age) % self.slots) * worlds + draw % worlds
    }

    pub(super) fn slots(self) -> u32 {
        self.slots
    }

    pub(super) fn capacity(self) -> u32 {
        self.capacity
    }
}

pub(super) struct Tape {
    pub n: u32,
    pub task_block: u32,
    pub replay: Replay,
    pub ptr: Ptr,
    pub scale: Ptr,
    pub history: Ptr,
    pub goal: Ptr,
    pub pre: Ptr,
    pub post: Ptr,
    pub action: Ptr,
    pub gradient: Ptr,
    pub metrics: Ptr,
    pub error: Ptr,
    pub cache: Ptr,
    pub states: Ptr,
    pub clock: Ptr,
    valid: Vec<u32>,
    draws: Ptr,
    noise: Ptr,
}

impl Tape {
    pub(super) fn new(pool: &mut Pool<'_>, args: &Args, modules: Modules) -> Result<Self> {
        let n = args.worlds;
        let capacity = Replay::depth(args.updates);
        let layout = Replay::bind(pool.driver(), modules, capacity)?;
        let mask = fs::read(args.task.join("valid.u8"))?;
        let valid: Vec<_> = mask
            .iter()
            .enumerate()
            .filter(|(_, ok)| **ok == 1)
            .map(|(i, _)| i as u32)
            .collect();
        if mask.len() != 657
            || valid.is_empty()
            || mask.iter().any(|x| *x > 1)
            || mask[655..] != [0, 0]
        {
            return Err("invalid start mask".into());
        }
        let mut table = |name, width: usize| upload(pool, &floats(&args.task, name, 657 * width)?);
        let motion = table("motion.f32", 84)?;
        let goals = table("goal.f32", 68)?;
        let labels = upload_labels(pool, modules.task, &args.task)?;
        let links = pool.bytes(4 * 657 * 390)?;
        let scale = pool.bytes(4 * 29)?;
        let states = pool.rows(4 * layout.state_words() * (H + 1) as usize)?;
        let window = if layout.rolling() {
            pool.rows(4 * layout.window_words())?
        } else {
            0
        };
        let replay = layout.allocate(pool, args.mapped_replay)?;
        let commands = pool.rows(4 * 87 * H as usize)?;
        let bar = pool.rows(4 * 1121)?;
        let columns = if layout.packed() {
            DYNAMIC_WORDS as usize
        } else {
            918
        };
        let pre = pool.rows(4 * columns * if layout.collect_pre() { 1 } else { H as usize })?;
        let mut slab = |bytes: usize| pool.rows(bytes * H as usize);
        let post = slab(4 * columns)?;
        let action = slab(4 * 29)?;
        let metrics = slab(4 * 8)?;
        let gradient = slab(4 * 29)?;
        let noise = slab(4 * 29)?;
        let (history, goal) = if layout.packed() {
            // Nine preceding samples and the newest sample of each decision.
            // The goal already exists in the pre-step observation.
            (pool.rows(2 * FRAME_WORDS * (H as usize + 9))?, 0)
        } else {
            (slab(2 * super::HISTORY as usize)?, slab(2 * 786)?)
        };
        let draws = pool.rows(4 * 4)?;
        let clock = pool.bytes(12)?;
        let error = pool.bytes(4)?;
        pool.driver().copy_bytes_h2d(error, &[0; 4])?;
        let initial = pool.bytes(4 * 918 * 657)?;
        let cache = pool.rows(4 * 509 * H as usize)?;
        let fields = [
            motion, labels, goals, links, scale, states, replay, commands, bar, pre, post, action,
            metrics, gradient, noise, history, goal, draws, clock, error, initial, cache, window,
        ]
        .map(u64::to_le_bytes);
        // Original modules do not include the trailing history pointer.
        let bytes = fields[..22 + usize::from(layout.rolling())].as_flattened();
        let ptr = pool.bytes(bytes.len())?;
        pool.driver().copy_bytes_h2d(ptr, bytes)?;
        Ok(Self {
            n,
            task_block: args.task_worlds_per_block,
            cache,
            states,
            clock,
            replay: layout,
            ptr,
            scale,
            history,
            goal,
            pre,
            post,
            action,
            gradient,
            metrics,
            error,
            valid,
            draws,
            noise,
        })
    }

    pub(super) fn init<'d>(
        &self,
        driver: &'d CudaDriver,
        m: Modules,
        blas: &Blas,
    ) -> Result<CudaGraph<'d>> {
        let mut p = Plan::new(driver, m.task);
        p.map_worlds("carry_table", 657, self.task_block, vec![A(self.ptr)])?;
        p.map_worlds("carry_initial", 657, self.task_block, vec![A(self.ptr)])?;
        p.capture(blas)
    }

    pub(super) fn begin(
        &self,
        driver: &CudaDriver,
        m: Modules,
        mode: u32,
        slot: u32,
        filled: u32,
        rng: &mut Rng,
    ) -> Result<()> {
        let draws = Draws::new(self.n, &self.valid, mode, filled, rng);
        self.submit(driver, m, slot, draws)
    }

    pub(super) fn window(&self, it: u32, prefetch: bool, rng: &mut Rng) -> Window {
        Window::new(self.n, &self.valid, self.replay.capacity, it, prefetch, rng)
    }

    fn submit(&self, driver: &CudaDriver, m: Modules, latest: u32, mut draws: Draws) -> Result<()> {
        let n = self.n;
        let mode = draws.mode;
        let layout = self.replay;
        let compact = layout.slots != layout.capacity;
        if compact && mode == 2 && latest >= layout.capacity {
            for index in &mut draws.indices[..n as usize] {
                *index = layout
                    .address(latest, n, u32::from_le_bytes(*index))
                    .to_le_bytes();
            }
        }
        driver.copy_bytes_h2d(self.draws, draws.indices.as_flattened())?;
        if !draws.noise.is_empty() {
            driver.copy_h2d(self.noise, &draws.noise)?;
        }
        let mut args = vec![A(self.ptr), U(n), U(mode), U(latest % layout.slots)];
        let name = layout.begin_kernel();
        let blocks = if compact {
            args.push(U(layout.slots));
            n
        } else {
            n.div_ceil(128)
        };
        let kernel = driver.get_function(m.task, name)?;
        // SAFETY: draws refer to populated replay rows or pre-screened starts.
        // The driver takes a snapshot of scalar parameters. Tape storage lives through synchronization.
        unsafe {
            driver.enqueue_arguments(
                kernel,
                [blocks, 1, 1],
                [128, 1, 1],
                rumoca_exec_cuda::CUstream::null(),
                &args,
                name,
            )?;
        }
        Ok(())
    }
}

// Only the indices and independent exploration noise can move across an update.
// The device still reads replay states after collection, on the original stream.
struct Draws {
    mode: u32,
    indices: Vec<[u8; 4]>,
    noise: Vec<f32>,
}

impl Draws {
    fn new(n: u32, valid: &[u32], mode: u32, filled: u32, rng: &mut Rng) -> Self {
        let starts = if mode == 1 { 4 * n } else { 2 * n };
        let indices = (0..starts)
            .map(|i| {
                let row = if mode == 2 && i < n {
                    rng.below(filled * n)
                } else {
                    valid[rng.below(valid.len() as u32) as usize]
                };
                row.to_le_bytes()
            })
            .collect();
        let ticks = match mode {
            1 => 3,
            2 => H,
            _ => 0,
        };
        let noise = (0..n * 29 * ticks).map(|_| 0.1 * rng.normal()).collect();
        Self {
            mode,
            indices,
            noise,
        }
    }
}

pub(super) struct Window {
    start: u32,
    end: u32,
    steps: u32,
    filled: u32,
    collector: Draws,
    learner: Option<Draws>,
}

impl Window {
    fn new(n: u32, valid: &[u32], capacity: u32, it: u32, prefetch: bool, rng: &mut Rng) -> Self {
        // Alternating 2 and 3 collector steps, with one populated slot at initialization.
        let before = 5 * it / 2;
        let after = 5 * (it + 1) / 2;
        let filled = (1 + after).min(capacity);
        let collector = Draws::new(n, valid, 1, 0, rng);
        let learner = prefetch.then(|| Draws::new(n, valid, 2, filled, rng));
        Self {
            start: before,
            end: after,
            steps: after - before,
            filled,
            collector,
            learner,
        }
    }

    pub(super) fn forward(
        self,
        session: &Session<'_, '_>,
        rollout: &Rollout<'_>,
        rng: &mut Rng,
    ) -> Result<()> {
        let t = session.t;
        t.submit(session.driver, session.m, self.start, self.collector)?;
        rollout.forward(self.steps, false)?;
        let learner = self
            .learner
            .unwrap_or_else(|| Draws::new(t.n, &t.valid, 2, self.filled, rng));
        t.submit(session.driver, session.m, self.end, learner)?;
        rollout.forward(H, false)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn bound(layout: Layout, capacity: u32) -> Result<Replay> {
        let args = match layout {
            Layout::Full => (None, None, None, [false; 3]),
            Layout::Recent => (Some(264), None, None, [false; 3]),
            Layout::Window => (Some(264), Some(171), None, [false; 3]),
            Layout::First => (Some(264), Some(171), None, [true, false, false]),
            Layout::Columns => (Some(264), Some(171), Some(183), [false, true, true]),
            Layout::JointFrame => (Some(174), Some(171), Some(183), [false, true, true]),
        };
        Replay::new(capacity, args.0, args.1, args.2, args.3)
    }

    #[test]
    fn only_matching_tape_dimensions_and_gathers_are_accepted() -> Result<()> {
        for (layout, begin) in [
            (Layout::Full, "carry_begin"),
            (Layout::Recent, "carry_begin_history"),
            (Layout::Window, "carry_begin_window"),
            (Layout::First, "carry_begin_window"),
            (Layout::Columns, "carry_begin_columns"),
            (Layout::JointFrame, "carry_begin_joint_frame"),
        ] {
            let replay = bound(layout, 1000)?;
            assert_eq!(replay.layout, layout);
            assert_eq!(replay.begin_kernel(), begin);
            assert_eq!(
                replay.collect_pre(),
                matches!(layout, Layout::First | Layout::Columns | Layout::JointFrame)
            );
            assert_eq!(
                replay.packed(),
                matches!(layout, Layout::Columns | Layout::JointFrame)
            );
        }
        for mask in 0..8 {
            let collect = [mask & 1 != 0, mask & 2 != 0, mask & 4 != 0];
            for (words, expected) in [
                (None, mask <= 1),
                (Some(183), mask == 6),
                (Some(918), false),
            ] {
                let replay = Replay::new(1000, Some(264), Some(171), words, collect);
                assert_eq!(replay.is_ok(), expected);
                let frame = Replay::new(1000, Some(174), Some(171), words, collect);
                assert_eq!(frame.is_ok(), words == Some(183) && mask == 6);
            }
        }
        for (history, state) in [(None, 171), (Some(264), 1101), (Some(264), 0)] {
            assert!(Replay::new(1000, history, Some(state), None, [false; 3]).is_err());
        }
        assert!(Replay::new(1000, Some(264), None, Some(183), [false, true, true]).is_err());
        Ok(())
    }

    #[test]
    fn rolling_history_changes_only_the_forward_state_layout() -> Result<()> {
        let old = bound(Layout::Recent, 1000)?;
        assert_eq!(old.window_words(), 0);
        assert_eq!(old.state_words(), 1101);
        for layout in [Layout::Window, Layout::First, Layout::Columns] {
            let new = bound(layout, 1000)?;
            assert_eq!((old.words, old.slots), (new.words, new.slots));
            assert_eq!(new.window_words(), 2 * 930);
            assert_eq!(new.state_words(), 171);
        }
        Ok(())
    }

    #[test]
    fn mapped_replay_keeps_every_frame_and_the_same_gather() -> Result<()> {
        let frame = bound(Layout::JointFrame, 1000)?;
        assert_eq!(frame.mapped_size(5120)?.get(), 5120 * 1009 * 174 * 4);
        assert_eq!(Replay::mapped_stride(600)?, 1009 * 174 * 4);
        assert_eq!(Replay::mapped_stride(5)?, 22 * 174 * 4);
        assert_eq!(frame.begin_kernel(), "carry_begin_joint_frame");
        assert!(frame.mapped_size(usize::MAX).is_err());
        assert!(frame.mapped_size(0).is_err());
        assert!(bound(Layout::Columns, 1000)?.mapped_size(5120).is_err());
        Ok(())
    }

    #[test]
    fn joint_replay_keeps_state_and_gravity_only() -> Result<()> {
        let frame = bound(Layout::JointFrame, 1000)?;
        let old = bound(Layout::Columns, 1000)?;
        assert_eq!(frame.slots, old.slots);
        assert_eq!(frame.state_words(), old.state_words());
        assert_eq!(frame.window_words(), old.window_words());
        assert_eq!(frame.words, 174);
        assert_eq!(old.words - frame.words, 90);
        assert!(bound(Layout::JointFrame, u32::MAX).is_err());
        for history in [171, 173, 175] {
            assert!(
                Replay::new(
                    1000,
                    Some(history),
                    Some(171),
                    Some(183),
                    [false, true, true]
                )
                .is_err()
            );
        }
        Ok(())
    }

    #[test]
    fn alternating_histories_retain_each_lane_through_resets_and_clip_rewinds() -> Result<()> {
        let layout = bound(Layout::JointFrame, 1000)?;
        let slots = layout.window_words() / HISTORY_WORDS;
        let lanes = 3;
        let mut rows = vec![[usize::MAX; 10]; slots * lanes];
        let mut resets = [0; 3];
        for tick in 0..656usize {
            let cursor = tick % (H as usize);
            for (lane, reset) in resets.iter_mut().enumerate() {
                let source = cursor % slots * lanes + lane;
                let dest = (cursor + 1) % slots * lanes + lane;
                assert_ne!(source, dest);
                // Exercise consecutive resets, resets around the 64-step
                // boundary and a continuous clip on independent lanes.
                if tick.is_multiple_of([1, 21, 656][lane]) {
                    *reset = tick;
                    rows[source].fill(tick);
                }
                for (prior, &frame) in rows[source].iter().rev().enumerate() {
                    assert_eq!(frame, tick.saturating_sub(prior).max(*reset));
                }
                rows[dest] = rows[source];
                rows[dest].rotate_left(1);
                rows[dest][9] = tick + 1;
            }
        }
        Ok(())
    }

    #[test]
    fn compressed_input_tape_rebuilds_observations_without_crossing_resets() {
        // Each token stands for one 93-word BF16 frame, including distinguishable
        // first frames for samples that began before this replay window.
        let lanes = 4usize;
        let steps = H as usize;
        let mut frames = vec![usize::MAX; (steps + 9) * lanes];
        let mut observed = vec![[0usize; 10]; steps * lanes];
        let mut age = vec![0usize; steps * lanes];
        for lane in 0..lanes {
            let mut history = [0; 10];
            let mut episode: usize = [0, 1, 7, 301][lane];
            for (j, frame) in history.iter_mut().enumerate() {
                *frame = (9 - (9 - j).min(episode)) * lanes + lane;
            }
            for tick in 0..steps {
                let row = tick * lanes + lane;
                if tick > 0 {
                    let value = row + 9 * lanes;
                    if tick.is_multiple_of([1, 2, 17, 47][lane]) {
                        episode = 0;
                        history.fill(value);
                    } else {
                        episode += 1;
                        history.rotate_left(1);
                        history[9] = value;
                    }
                }
                observed[row] = history;
                age[row] = episode;
                if tick == 0 {
                    for j in 0..9 {
                        frames[row + j * lanes] = history[j];
                    }
                }
                frames[row + 9 * lanes] = history[9];
            }
        }
        for row in (0..observed.len()).rev() {
            for j in 0..10 {
                let lag = (9 - j).min(age[row]);
                let source = row + (9 - lag) * lanes;
                assert_eq!(frames[source], observed[row][j]);
            }
        }
    }

    #[test]
    fn history_prefixes_survive_eviction_and_never_cross_a_reset() -> Result<()> {
        let worlds = 3;
        for capacity in [3, 8, 1000] {
            let compact = bound(Layout::JointFrame, capacity)?;
            let expanded = bound(Layout::Full, capacity)?;
            let slots = compact.slots;
            let mut ring = vec![u32::MAX; (slots * worlds) as usize];
            for tick in 0..3 * slots {
                for w in 0..worlds {
                    ring[((tick % slots) * worlds + w) as usize] = tick * worlds + w;
                }
                // Check the oldest sample (all nine predecessors are still
                // live), the most recent and an interior sample in each lane.
                let oldest = (tick + 1).saturating_sub(capacity);
                for source in [oldest, (oldest + tick) / 2, tick] {
                    for w in 0..worlds {
                        let draw = source % capacity * worlds + w;
                        assert_eq!(expanded.address(tick, worlds, draw), draw);
                        let row = compact.address(tick, worlds, draw);
                        let reset = source - source % (7 + 5 * w);
                        for prior in 0..10 {
                            let lag = prior.min(source - reset);
                            let slot = (row / worlds + slots - lag) % slots;
                            let value = ring[(slot * worlds + row % worlds) as usize];
                            assert_eq!(value, source.saturating_sub(prior).max(reset) * worlds + w);
                        }
                    }
                }
            }
        }
        assert!(Replay::new(1000, Some(263), None, None, [false; 3]).is_err());
        Ok(())
    }

    #[test]
    fn scheduled_draws_match_incremental_replay_through_wraparound() {
        let valid = [2, 5, 13, 21];
        for (capacity, updates) in [(3, 1), (8, 5), (1000, 600)] {
            let mut serial = Rng {
                state: 42,
                spare: None,
            };
            let mut ahead = Rng {
                state: 42,
                spare: None,
            };
            let mut slot = 0;
            let mut filled = 1;
            for it in 0..updates {
                let window = Window::new(3, &valid, capacity, it, true, &mut ahead);
                let k = 2 + it % 2;
                assert_eq!((window.start % capacity, window.steps), (slot, k));
                let c = Draws::new(3, &valid, 1, filled, &mut serial);
                slot = (slot + k) % capacity;
                filled = capacity.min(filled + k);
                assert_eq!((window.end % capacity, window.filled), (slot, filled));
                let l = Draws::new(3, &valid, 2, filled, &mut serial);
                for (prefetched, expected) in [(window.collector, c), (window.learner.unwrap(), l)]
                {
                    assert_eq!(prefetched.indices, expected.indices);
                    assert_eq!(prefetched.noise, expected.noise);
                }
                // Intervening optimizer samples also see the same random sequence.
                assert_eq!(serial.next(), ahead.next());
                assert_eq!(serial.spare, ahead.spare);
            }
        }
    }
}
