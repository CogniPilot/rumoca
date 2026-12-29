//! A music transport sharing the session output device. The audio worker
//! decodes and resamples ahead of the callback. The callback only reads a
//! bounded stereo queue and atomic controls, including during track changes.
use super::{
    clip::{OpusStream, Result},
    music::MusicPlayer,
};
use rtrb::{Consumer, Producer, RingBuffer};
use std::{
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{
            AtomicBool, AtomicU32,
            Ordering::{Acquire, Release},
        },
        mpsc,
    },
    time::Duration,
};

const BLOCK: usize = 256;
type Frame = [f32; 2];

struct Block {
    id: u32,
    len: usize,
    frames: [Frame; BLOCK],
}

impl Block {
    fn empty(id: u32) -> Self {
        Self {
            id,
            len: 0,
            frames: [[0.; 2]; BLOCK],
        }
    }
}

#[derive(Default)]
struct State {
    id: AtomicU32,
    gain: AtomicU32,
    time: AtomicU32,
    duration: AtomicU32,
    ended: AtomicU32,
    failed: AtomicU32,
    unavailable: AtomicBool,
}

struct Request {
    id: u32,
    path: PathBuf,
}

pub struct Playback {
    state: Arc<State>,
    requests: mpsc::Sender<Request>,
    revision: Option<u32>,
}

#[derive(PartialEq, Eq, Debug)]
pub enum Status {
    Active,
    Paused,
    Ended,
    Failed,
}

impl Playback {
    /// Seconds presented to the DAC and total seconds in the selected track.
    pub fn position(&self) -> (f32, f32) {
        if self.revision.is_none() {
            return (0., 0.);
        }
        (
            f32::from_bits(self.state.time.load(Acquire)),
            f32::from_bits(self.state.duration.load(Acquire)),
        )
    }

    pub fn unavailable(&self) -> bool {
        self.state.unavailable.load(Acquire)
    }
    pub fn update(
        &mut self,
        player: &MusicPlayer,
        directory: &Path,
        audible: bool,
        gain: f32,
    ) -> Status {
        let playing = audible && player.playing();
        if self.revision.is_some_and(|r| r != player.revision()) {
            self.cancel();
        }
        if !playing {
            self.state.gain.store((-1f32).to_bits(), Release);
            return Status::Paused;
        }
        if self.unavailable() {
            return Status::Failed;
        }
        if self.revision.is_none() {
            let id = self.next_id();
            let path = directory.join(&player.current().file);
            if self.requests.send(Request { id, path }).is_err() {
                return Status::Failed;
            }
            self.revision = Some(player.revision());
        }
        let id = self.state.id.load(Acquire);
        if self.state.failed.load(Acquire) == id {
            self.cancel();
            return Status::Failed;
        }
        if self.state.ended.load(Acquire) == id {
            self.cancel();
            return Status::Ended;
        }
        self.state.gain.store(gain.clamp(0., 1.).to_bits(), Release);
        Status::Active
    }

    fn next_id(&self) -> u32 {
        let id = self.state.id.load(Acquire).wrapping_add(1).max(1);
        self.state.id.store(id, Release);
        id
    }

    pub fn cancel(&mut self) {
        self.state.gain.store((-1f32).to_bits(), Release);
        if self.revision.take().is_some() {
            self.next_id();
        }
        self.state.time.store(0, Release);
        self.state.duration.store(0, Release);
    }
}

pub(super) struct Worker {
    state: Arc<State>,
    requests: mpsc::Receiver<Request>,
    output: Producer<Block>,
}

pub(super) struct Bus {
    state: Arc<State>,
    input: Consumer<Block>,
    current: Block,
    cursor: usize,
    frames: u64,
    gain: f32,
    target: f32,
}

pub(super) fn channel() -> (Playback, Worker, Bus) {
    let state = Arc::new(State {
        gain: AtomicU32::new((-1f32).to_bits()),
        ..State::default()
    });
    let (tx, rx) = mpsc::channel();
    let (output, input) = RingBuffer::new(64);
    (
        Playback {
            state: state.clone(),
            requests: tx,
            revision: None,
        },
        Worker {
            state: state.clone(),
            requests: rx,
            output,
        },
        Bus {
            state,
            input,
            current: Block::empty(0),
            cursor: 0,
            frames: 0,
            gain: 0.,
            target: -1.,
        },
    )
}

impl Drop for Playback {
    fn drop(&mut self) {
        self.cancel();
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        self.state.unavailable.store(true, Release);
    }
}

impl Worker {
    pub(super) fn run(mut self, rate: u32) {
        while let Ok(request) = self.requests.recv() {
            if self.state.id.load(Acquire) != request.id {
                continue;
            }
            if let Err(error) = self.stream(&request, rate) {
                eprintln!("Cannot play {}: {error}", request.path.display());
                self.state.failed.store(request.id, Release);
            }
        }
    }

    fn send(&mut self, block: Block) -> bool {
        while self.output.is_full() {
            if self.state.id.load(Acquire) != block.id
                || self.output.is_abandoned()
                || self.state.unavailable.load(Acquire)
            {
                return false;
            }
            let paused = f32::from_bits(self.state.gain.load(Acquire)) < 0.;
            std::thread::sleep(Duration::from_millis(if paused { 40 } else { 4 }));
        }
        self.output.push(block).is_ok()
    }

    fn stream(&mut self, request: &Request, rate: u32) -> Result<()> {
        let mut stream = OpusStream::open(&request.path)?;
        let duration = stream.duration(&request.path)?;
        if self.state.id.load(Acquire) != request.id {
            return Ok(());
        }
        self.state.duration.store(duration.to_bits(), Release);
        let mut packet = Block::empty(request.id);
        let channels = stream.channels;
        let step = 48_000. / f64::from(rate);
        let mut previous: Option<Frame> = None;
        let mut phase = 1.;
        while let Some(frame) = stream.next()? {
            if self.state.id.load(Acquire) != request.id {
                return Ok(());
            }
            for data in frame.chunks_exact(channels) {
                let current = [data[0], data[channels - 1]];
                let before = previous.replace(current).unwrap_or(current);
                while phase <= 1. {
                    let out = std::array::from_fn(|i| {
                        before[i] + (current[i] - before[i]) * phase as f32
                    });
                    packet.frames[packet.len] = out;
                    packet.len += 1;
                    if packet.len == BLOCK {
                        if !self.send(packet) {
                            return Ok(());
                        }
                        packet = Block::empty(request.id);
                    }
                    phase += step;
                }
                phase -= 1.;
            }
        }
        if packet.len > 0 && !self.send(packet) {
            return Ok(());
        }
        // An empty block follows the very last sample, including when the
        // decoder has already read past audio buffered during a pause.
        self.send(Block::empty(request.id));
        Ok(())
    }
}

impl Bus {
    pub(super) fn disconnect_handler(&self) -> impl Fn() + Send + 'static {
        let state = self.state.clone();
        move || state.unavailable.store(true, Release)
    }

    pub(super) fn begin(&mut self) {
        let id = self.state.id.load(Acquire);
        if id != self.current.id {
            self.current = Block::empty(id);
            self.frames = 0;
            self.cursor = 0;
            self.gain = 0.;
            while self.input.peek().is_ok_and(|b| b.id != id) && self.state.id.load(Acquire) == id {
                let _ = self.input.pop();
            }
        }
        self.target = f32::from_bits(self.state.gain.load(Acquire));
        if self.target < 0. {
            self.gain = 0.;
        }
    }

    fn refill(&mut self) -> bool {
        if self.input.is_empty() || self.state.id.load(Acquire) != self.current.id {
            return false;
        }
        let Ok(next) = self.input.pop() else {
            return false;
        };
        if next.id != self.current.id {
            return false;
        }
        if next.len == 0 {
            self.state.ended.store(next.id, Release);
            return false;
        }
        self.current = next;
        self.cursor = 0;
        true
    }

    pub(super) fn mix(&mut self, frame: &mut Frame) {
        if self.target < 0. || (self.cursor >= self.current.len && !self.refill()) {
            return;
        }
        self.gain += (self.target - self.gain) * 0.002;
        for (sample, source) in frame.iter_mut().zip(self.current.frames[self.cursor]) {
            *sample += self.gain * source;
        }
        self.cursor += 1;
        self.frames += 1;
    }

    pub(super) fn finish(&self, rate: u32) {
        if self.state.id.load(Acquire) == self.current.id {
            self.state
                .time
                .store((self.frames as f32 / rate as f32).to_bits(), Release);
        }
    }
}

#[cfg(test)]
mod tests;
