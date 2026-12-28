// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Keep the borrowed CUDA context and its graph on a dedicated thread.
//! The calling runtime can dispatch callbacks on different worker threads.

use super::{
    Result,
    blas::Blas,
    network::Network,
    ports::{REGIONS, Region, Workspace},
    storage::Schedule,
    train,
};
use rumoca_exec_cuda::CudaDriver;
use std::{
    path::PathBuf,
    sync::mpsc::{self, Receiver, SyncSender},
    thread::{self, JoinHandle},
};

struct Setup {
    cubin: PathBuf,
    blas: PathBuf,
    net: Network,
    rows: u32,
    plan: Schedule,
}

impl Setup {
    fn parse(cubin: PathBuf, blas: PathBuf, shape: &[u32]) -> Result<Self> {
        let &[rows, batch, steps, encoder, ref layers @ ..] = shape else {
            return Err("missing actor dimensions".into());
        };
        let Some((enc, dec)) = layers.split_at_checked(encoder as usize) else {
            return Err("missing decoder widths".into());
        };
        if steps == 0 || steps > 1024 || batch.checked_mul(steps).is_none() {
            return Err("invalid update count or draw shape".into());
        }
        let net = Network::new(enc, dec)?;
        net.check(batch, rows)?;
        let plan = Schedule {
            batch,
            steps,
            full_adjoint: false,
            recompute: true,
        };
        Ok(Self {
            cubin,
            blas,
            net,
            rows,
            plan,
        })
    }
}

struct Request {
    stream: usize,
    regions: [Region; REGIONS],
    reply: SyncSender<()>,
}

fn run(setup: Setup, queue: Receiver<Request>) -> Result<usize> {
    let Ok(first) = queue.recv() else {
        return Ok(0);
    };
    // SAFETY: the first caller waits for enqueue. The runtime retains
    // the context until it closes this session. No handles cross threads.
    unsafe {
        CudaDriver::with_external_context(first.stream as *mut _, |driver| {
            serve(&setup, driver, std::iter::once(first).chain(queue))
        })
    }
}

fn serve(
    setup: &Setup,
    driver: &CudaDriver,
    requests: impl Iterator<Item = Request>,
) -> Result<usize> {
    let module = driver.load_cubin(&setup.cubin)?;
    let blas = Blas::open(driver, &setup.blas, true)?;
    let memory = Workspace::new(driver, &setup.net, setup.rows, setup.plan)?;
    let graph = train::build(
        driver,
        module,
        &blas,
        &setup.net,
        &memory.store,
        setup.plan.steps,
    )?;
    let mut sequence = driver.external_sequence()?;
    let mut count = 0;
    for request in requests {
        memory.validate(&request.regions)?;
        // SAFETY: each runtime buffer is handed off under the stream
        // contract. Sequence fences workspace reuse across stream changes.
        unsafe {
            sequence.submit::<Box<dyn std::error::Error>>(request.stream as *mut _, |stream| {
                memory.enqueue(driver, &graph, stream, &request.regions)
            })?;
        }
        request.reply.send(())?;
        count += 1;
    }
    sequence.finish()?;
    let mut flags = [0; 4];
    driver.copy_bytes_d2h(&mut flags, memory.store.state + 20)?;
    if u32::from_ne_bytes(flags) != 0 {
        return Err(format!("actor operator flags {:?}", u32::from_ne_bytes(flags)).into());
    }
    Ok(count)
}

pub struct Session {
    channel: SyncSender<Request>,
    worker: JoinHandle<std::result::Result<usize, String>>,
}

impl Session {
    pub(super) fn new(cubin: PathBuf, blas: PathBuf, shape: &[u32]) -> Result<Self> {
        let setup = Setup::parse(cubin, blas, shape)?;
        let (channel, queue) = mpsc::sync_channel(0);
        let worker = thread::Builder::new()
            .name("actor-update".into())
            .spawn(move || run(setup, queue).map_err(|e| e.to_string()))?;
        Ok(Self { channel, worker })
    }

    pub(super) fn enqueue(&self, stream: usize, regions: [Region; REGIONS]) -> Result<()> {
        let (reply, done) = mpsc::sync_channel(0);
        let request = Request {
            stream,
            regions,
            reply,
        };
        self.channel
            .send(request)
            .map_err(|_| "regression worker stopped")?;
        done.recv()
            .map_err(|_| "failed to enqueue regression, close for details")?;
        Ok(())
    }

    pub(super) fn finish(self) -> Result<usize> {
        drop(self.channel);
        Ok(self
            .worker
            .join()
            .map_err(|_| "regression worker panicked")??)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reject_incomplete_shape_before_opening_cuda() {
        for shape in [
            &[][..],
            &[1, 1, 1, 50, 8, 4, 16, 5],
            &[1, 1, 1, 2, 8, 4, 3, 5],
            &[1, 1, 0, 2, 8, 4, 16, 5],
            &[1, u32::MAX, 2, 2, 8, 4, 16, 5],
        ] {
            assert!(Setup::parse(PathBuf::new(), PathBuf::new(), shape).is_err());
        }
    }

    #[test]
    fn unused_worker_closes_without_a_context() -> Result<()> {
        let session = Session::new(PathBuf::new(), PathBuf::new(), &[4, 2, 1, 2, 8, 4, 16, 5])?;
        assert_eq!(session.finish()?, 0);
        Ok(())
    }
}
