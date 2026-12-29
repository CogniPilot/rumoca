// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! External comparison adapter for the Modelica interval and its pullback.
//! The caller owns the saved interval, so reverse calls may be interleaved
//! or repeated without a mutable, process-global stack of forward steps.

#![allow(unsafe_code)]

mod g1_plant;

use g1_plant::{
    DIFF, INPUT, Interval, OBSERVATION, OUTPUT, Result, Rule, STATE,
    checkpoint::{Checkpoint, ReverseLaunch, TICK_WORDS},
};
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUfunction, CUstream, CudaBufferGraph, CudaDriver};
use std::{
    ffi::{CStr, c_char, c_void},
    panic::{AssertUnwindSafe, catch_unwind},
    path::PathBuf,
    ptr, slice,
    sync::mpsc::{self, Receiver, SyncSender},
    thread::{self, JoinHandle},
};

const TICKS: usize = 4;
// Bound the opaque storage offered to the caller before a CUDA context
// exists. Reject any module with an incompatible layout before capture.
const CHECKPOINT: usize = TICKS * TICK_WORDS;

#[unsafe(no_mangle)]
pub extern "C" fn rumoca_tracking_checkpoint_words() -> usize {
    CHECKPOINT
}

fn binding(interval: &Interval<'_>, slot: Ptr) -> Result<Checkpoint> {
    Ok(Checkpoint {
        slot,
        input: interval.frames[0].x,
        output: interval.frames.last().ok_or("empty interval")?.z,
        observation: interval.observation,
        status: interval.status,
    })
}

#[derive(Clone, Copy, Debug)]
#[repr(C)]
pub struct Region {
    address: Ptr,
    bytes: usize,
}

impl Region {
    fn end(self) -> Result<Ptr> {
        self.address
            .checked_add(self.bytes as u64)
            .ok_or_else(|| "overflowing device region".into())
    }

    fn overlaps(self, other: Self) -> Result<bool> {
        Ok(self.address < other.end()? && other.address < self.end()?)
    }

    fn check_output(self, previous: &[Self]) -> Result<()> {
        for &other in previous {
            if self.overlaps(other)? {
                return Err("aliased tracking output".into());
            }
        }
        Ok(())
    }
}

#[derive(Clone, Copy)]
enum Direction {
    Forward,
    Reverse,
    Replay,
}

impl Direction {
    fn check(self, buffers: &[Region; 5], worlds: usize) -> Result<()> {
        let (inputs, widths) = match self {
            Self::Forward => (1, [INPUT, OUTPUT, OBSERVATION, 1, CHECKPOINT]),
            Self::Reverse | Self::Replay => (4, [INPUT, CHECKPOINT, STATE, OBSERVATION, DIFF]),
        };
        for (index, (&region, width)) in buffers.iter().zip(widths).enumerate() {
            if region.address == 0
                || !region
                    .address
                    .is_multiple_of(if width == CHECKPOINT { 16 } else { 4 })
                || worlds.checked_mul(width * 4) != Some(region.bytes)
            {
                return Err(format!("invalid tracking region {index}").into());
            }
            region.end()?;
            if index >= inputs {
                region.check_output(&buffers[..index])?;
            }
        }
        Ok(())
    }
}

struct Request {
    stream: usize,
    ports: [Region; 5],
    direction: Direction,
    reply: SyncSender<()>,
}

struct Graphs<'i, 'd> {
    forward: CudaBufferGraph<'i>,
    reverse: CudaBufferGraph<'i>,
    interval: &'i Interval<'d>,
    saved: Ptr,
    bind: CUfunction,
    rule: Rule,
}

impl<'i, 'd> Graphs<'i, 'd> {
    fn build(interval: &'i Interval<'d>, rule: Rule, saved: Ptr, bind: CUfunction) -> Result<Self> {
        let ports = binding(interval, saved)?;
        let mut forward = Vec::new();
        interval.append_step(&mut forward, rule, false, Some(ports))?;
        let mut reverse = Vec::new();
        interval.append_pullback(&mut reverse, rule, Some(ports))?;
        let driver = interval.pool.driver();
        let Checkpoint {
            input: initial,
            output,
            observation: motion,
            ..
        } = ports;
        let motion = motion.ok_or("missing motion boundary")?;
        let forward = interval.with_stages(&forward, |stages| {
            // SAFETY: each placeholder is a distinct whole allocation in the
            // checked interval. The observation reads the rebound final state.
            Ok(unsafe { driver.build_buffer_graph(stages, &[initial, output, motion.value])? })
        })?;
        let reverse = interval.with_stages(&reverse, |stages| {
            let ports = [
                initial,
                interval.seed,
                motion.cotangent,
                interval.frames[0].gradient,
            ];
            // SAFETY: only the caller's inputs and final gradient change.
            // Tail gradients and the combined seed remain private to the graph.
            Ok(unsafe { driver.build_buffer_graph(stages, &ports)? })
        })?;
        Ok(Self {
            forward,
            reverse,
            interval,
            saved,
            bind,
            rule,
        })
    }

    unsafe fn bind(&self, stream: CUstream, region: Region) -> Result<()> {
        let mut slot = self.saved;
        let mut address = region.address;
        // SAFETY: the kernel takes two device addresses. The stream fence
        // orders writes to the slot. The caller owns the target until all
        // consumers on that stream have completed.
        unsafe {
            self.interval.pool.driver().enqueue_kernel(
                self.bind,
                [1; 3],
                [1; 3],
                stream,
                &mut [
                    ptr::from_mut(&mut slot).cast(),
                    ptr::from_mut(&mut address).cast(),
                ],
                "bind interval checkpoint",
            )?;
        }
        Ok(())
    }

    unsafe fn copy(&self, stream: CUstream, local: Ptr, region: Region, out: bool) -> Result<()> {
        let (dst, src) = if out {
            (region.address, local)
        } else {
            (local, region.address)
        };
        // SAFETY: the caller has checked the exact per-world sizes against
        // the cubin layout. Interval allocations are private to the worker.
        unsafe {
            self.interval
                .pool
                .driver()
                .copy_external_async(dst, src, region.bytes, stream)?;
        }
        Ok(())
    }

    // The numerical probe owns a complete, fixed set of inputs and
    // cotangents. Time the resident graphs there only, outside training.
    unsafe fn replay(&self, stream: CUstream, checkpoint: Region) -> Result<()> {
        let mut ops = Vec::new();
        let m = self.interval;
        m.append_step(&mut ops, self.rule, false, None)?;
        let step = m.capture(&ops)?;
        m.append_pullback(&mut ops, self.rule, None)?;
        let full = m.capture(&ops)?;
        ops.clear();
        m.append_step(&mut ops, self.rule, false, Some(binding(m, self.saved)?))?;
        let record = m.capture(&ops)?;
        ops.clear();
        m.append_pullback(&mut ops, self.rule, Some(binding(m, self.saved)?))?;
        let reverse = m.capture(&ops)?;
        let mut timer = m.pool.driver().graph_timer()?;
        let mut scratch = g1_plant::Pool::new(m.pool.driver(), m.pool.worlds());
        let private = Region {
            address: scratch.bytes(checkpoint.bytes)?,
            bytes: checkpoint.bytes,
        };
        let mut samples = [[0_u128; 19]; 4];
        // SAFETY: All launches use the checked, live submission stream,
        // including a private writable checkpoint. Full replay runs last, leaving
        // the result independent of any retained intermediate or gradient.
        unsafe {
            self.bind(stream, private)?;
            for round in 0..22 {
                for (values, graph) in samples.iter_mut().zip([&step, &record, &reverse, &full]) {
                    let elapsed = timer.measure(graph, stream)?;
                    if round >= 3 {
                        values[round - 3] = elapsed.as_nanos();
                    }
                }
            }
        }
        for (label, mut durations) in [
            "step",
            "record",
            "checkpoint pullback",
            "recomputed pullback",
        ]
        .into_iter()
        .zip(samples)
        {
            durations.sort_unstable();
            eprintln!(
                "tracking probe {label} median {} ns",
                durations[durations.len() / 2]
            );
        }
        Ok(())
    }

    unsafe fn enqueue(&mut self, req: &Request, stream: CUstream) -> Result<()> {
        let m = self.interval;
        let [x, a, b, c, d] = req.ports;
        // SAFETY: Direction::check verified all sizes, alignments and output
        // disjointness. The caller retains the regions through stream completion.
        unsafe {
            match req.direction {
                Direction::Forward => {
                    self.bind(stream, d)?;
                    self.forward
                        .enqueue(stream, &[x.address, a.address, b.address])?;
                    // The accumulated status must survive the caller's output buffer.
                    self.copy(stream, m.status, c, true)?;
                }
                Direction::Reverse => {
                    self.bind(stream, a)?;
                    self.reverse
                        .enqueue(stream, &[x.address, b.address, c.address, d.address])?;
                }
                Direction::Replay => {
                    let o = m.observation.as_ref().ok_or("no motion boundary")?;
                    self.copy(stream, m.frames[0].x, x, false)?;
                    self.copy(stream, m.seed, b, false)?;
                    self.copy(stream, o.cotangent, c, false)?;
                    self.replay(stream, a)?;
                    self.copy(stream, m.frames[0].gradient, d, true)?;
                }
            }
        }
        Ok(())
    }
}

struct Setup {
    module: PathBuf,
    worlds: usize,
    rule: Rule,
}

fn serve(
    setup: Setup,
    driver: &CudaDriver,
    requests: impl Iterator<Item = Request>,
) -> Result<[u64; 2]> {
    let module = driver.load_cubin(&setup.module)?;
    let mut interval = Interval::new(driver, module, setup.worlds, TICKS)?;
    interval.bind_checkpoint_layout(ReverseLaunch::new(None, 0)?)?;
    let saved = interval.pool.bytes(size_of::<Ptr>())?;
    interval.with_motion()?;
    let mut status = vec![0; 4 * setup.worlds];
    driver.copy_bytes_h2d(interval.status, &status)?;
    let bind = driver.get_function(module, "G1Split_bind")?;
    let mut graphs = Graphs::build(&interval, setup.rule, saved, bind)?;
    let mut sequence = driver.external_sequence()?;
    let mut counts = [0u64; 2];
    for req in requests {
        req.direction.check(&req.ports, setup.worlds)?;
        // SAFETY: the submitter waits for acknowledgement. Sequence fences
        // any reuse of the private scratch by a different runtime stream.
        unsafe {
            sequence.submit::<Box<dyn std::error::Error>>(req.stream as *mut _, |stream| {
                graphs.enqueue(&req, stream)
            })?;
        }
        counts[usize::from(!matches!(req.direction, Direction::Forward))] += 1;
        req.reply.send(())?;
    }
    sequence.finish()?;
    driver.copy_bytes_d2h(&mut status, interval.status)?;
    check_status(&status)?;
    Ok(counts)
}

fn check_status(status: &[u8]) -> Result<()> {
    let mut failures = std::collections::BTreeMap::new();
    for (world, &raw) in status.as_chunks::<4>().0.iter().enumerate() {
        let stage = u32::from_le_bytes(raw);
        if stage != 0 {
            let entry = failures.entry(stage).or_insert((0_usize, world));
            entry.0 += 1;
        }
    }
    if failures.is_empty() {
        Ok(())
    } else {
        Err(format!("tracking failures by stage (count, first world) {failures:?}").into())
    }
}

fn run(setup: Setup, queue: Receiver<Request>) -> Result<[u64; 2]> {
    let Ok(first) = queue.recv() else {
        return Ok([0, 0]);
    };
    // SAFETY: the owner of the first stream is waiting for the worker and
    // retains the CUDA context until the worker is joined.
    unsafe {
        CudaDriver::with_external_context(first.stream as *mut _, |driver| {
            serve(setup, driver, std::iter::once(first).chain(queue))
        })
    }
}

pub struct Session {
    sender: SyncSender<Request>,
    worker: JoinHandle<std::result::Result<[u64; 2], String>>,
}

fn boundary<T>(failure: T, operation: impl FnOnce() -> Result<T>) -> T {
    match catch_unwind(AssertUnwindSafe(operation)) {
        Ok(Ok(result)) => return result,
        Ok(Err(e)) => eprintln!("tracking error: {e}"),
        Err(_) => eprintln!("tracking worker panic"),
    }
    failure
}

/// Open a four-tick interval, deferring context discovery to the first submission.
///
/// # Safety
/// The path must be live, NUL terminated and point at a trusted G1 cubin.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_tracking_open(
    path: *const c_char,
    worlds: usize,
    mode: u32,
) -> *mut Session {
    boundary(ptr::null_mut(), || {
        if path.is_null() || !(1..=1 << 20).contains(&worlds) {
            return Err("invalid deployment".into());
        }
        let rule = match mode {
            0 => Rule::Exact,
            1 => Rule::Walking,
            _ => return Err("unknown contact law".into()),
        };
        // SAFETY: copy the name before returning to the caller.
        let module = unsafe { CStr::from_ptr(path) }.to_str()?.into();
        let setup = Setup {
            module,
            worlds,
            rule,
        };
        let (sender, queue) = mpsc::sync_channel(0);
        let worker = thread::Builder::new()
            .name("tracking-step".into())
            .spawn(move || run(setup, queue).map_err(|e| e.to_string()))?;
        Ok(Box::into_raw(Box::new(Session { sender, worker })))
    })
}

/// Enqueue one control interval or pullback.
///
/// # Safety
/// The handle is live. The slice contains five valid device buffers retained
/// through completion on the supplied stream. Outputs are writable and disjoint.
/// Reverse input two must be the matching unchanged forward checkpoint.
/// All streams belong to one CUDA context which stays live through close.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_tracking_submit(
    session: *const Session,
    stream: *mut c_void,
    reverse: u32,
    regions: *const Region,
    count: usize,
) -> i32 {
    boundary(-1, || {
        if session.is_null() || stream.is_null() || regions.is_null() || count != 5 {
            return Err("invalid tracking arguments".into());
        }
        let direction = match reverse {
            0 => Direction::Forward,
            1 => Direction::Reverse,
            2 => Direction::Replay,
            _ => return Err("invalid direction".into()),
        };
        // SAFETY: descriptors are copied into the request, and the session
        // remains live until all submissions have returned.
        let (session, ports) =
            unsafe { (&*session, slice::from_raw_parts(regions, count).try_into()?) };
        let (reply, ack) = mpsc::sync_channel(0);
        session
            .sender
            .send(Request {
                stream: stream as usize,
                ports,
                direction,
                reply,
            })
            .map_err(|_| "worker stopped")?;
        ack.recv()
            .map_err(|_| "failed to enqueue tracking, close for details")?;
        Ok(0)
    })
}

/// Check all submissions and return the two call counts.
///
/// # Safety
/// Close once after all submitters have returned. The second pointer must
/// be aligned and writable for two u64 counts.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rumoca_tracking_close(session: *mut Session, counts: *mut u64) -> i32 {
    boundary(-1, || {
        if session.is_null() || counts.is_null() {
            return Err("missing tracking handle".into());
        }
        // SAFETY: the caller transfers exclusive ownership back here.
        let session = unsafe { Box::from_raw(session) };
        drop(session.sender);
        let values = session
            .worker
            .join()
            .map_err(|_| "tracking thread panicked")??;
        // SAFETY: output words are owned by the caller.
        unsafe { slice::from_raw_parts_mut(counts, 2) }.copy_from_slice(&values);
        Ok(0)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn checkpoint_must_be_aligned_sized_and_independent() -> Result<()> {
        let mut address = 4096;
        let mut forward = [INPUT, OUTPUT, OBSERVATION, 1, CHECKPOINT].map(|width| {
            let region = Region {
                address,
                bytes: width * 8,
            };
            address += 65536;
            region
        });
        Direction::Forward.check(&forward, 2)?;
        let saved = forward[4];
        forward[4].bytes -= 4;
        assert!(Direction::Forward.check(&forward, 2).is_err());
        forward[4] = saved;
        forward[4].address += 4;
        assert!(Direction::Forward.check(&forward, 2).is_err());
        forward[4].address = forward[0].address;
        assert!(Direction::Forward.check(&forward, 2).is_err());
        Ok(())
    }

    #[test]
    fn retain_the_rare_failure_among_secondary_errors() -> Result<()> {
        check_status(&[0; 16])?;
        let rows = [6u32, 0, 14, 6].map(u32::to_le_bytes);
        let error = check_status(rows.as_flattened()).unwrap_err().to_string();
        assert!(error.contains("6: (2, 0)") && error.contains("14: (1, 2)"));
        Ok(())
    }

    #[test]
    fn validate_ports_before_upload() -> Result<()> {
        let mut ports = [INPUT, CHECKPOINT, STATE, OBSERVATION, DIFF].map(|width| Region {
            address: 4096,
            bytes: 8 * width,
        });
        ports[4].address = 65536;
        Direction::Reverse.check(&ports, 2)?;
        assert!(Direction::Forward.check(&ports, 2).is_err());
        ports[4].address = 8192;
        assert!(Direction::Reverse.check(&ports, 2).is_err());
        ports[4].address = u64::MAX - 3;
        assert!(Direction::Reverse.check(&ports, 2).is_err());
        Ok(())
    }
}
