// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Borrow the external trainer's CUDA context for one persistent optimizer.
//! The graph sees stable addresses even when RSL-RL replaces a tensor.

mod ports;
use ports::Transfers;
pub(crate) use ports::{PORTS, Region};

use super::super::{Checks, INPUTS, Libraries, MAX_LIVE_WORLDS, Pass, linear::WORKSPACE};
use super::{
    BATCHES, Batch, Blas, Buffer, CudaDriver, Gather, Layout, MINIBATCHES, Network, Result,
    Reverse, STEPS, batch_graph,
};
use std::{
    path::PathBuf,
    sync::mpsc::{self, Receiver, SyncSender},
    thread::{self, JoinHandle},
};

pub(crate) struct Setup {
    pub(crate) build: PathBuf,
    pub(crate) blas: PathBuf,
    pub(crate) stream: usize,
    pub(crate) shape: [u32; 5],
    pub(crate) rate: f64,
}

impl Setup {
    fn layout(&self) -> Result<Layout> {
        let [worlds, actor, critic, actions, step] = self.shape;
        if self.stream <= 2
            || !(1..=MAX_LIVE_WORLDS).contains(&worlds)
            || !step.is_multiple_of(BATCHES as u32)
            || !(1e-5..=1e-2).contains(&self.rate)
        {
            return Err("invalid PPO stream, batch size, optimizer step or learning rate".into());
        }
        Layout::new(actor, critic, actions)
    }
}

struct Request {
    tensors: Vec<Region>,
    result: SyncSender<[f64; 4]>,
}

pub(crate) struct Session {
    sender: SyncSender<Request>,
    worker: JoinHandle<std::result::Result<(), String>>,
}

impl Session {
    /// # Safety
    /// The caller retains this stream and context until closing the session.
    /// Both the operator modules and the BLAS library must be trusted code.
    pub(crate) unsafe fn open(setup: Setup) -> Result<Self> {
        let layout = setup.layout()?;
        let (sender, queue) = mpsc::sync_channel(0);
        let (ready, started) = mpsc::sync_channel(0);
        let worker = thread::Builder::new()
            .name("mjlab-update".into())
            .spawn(move || {
                // SAFETY: the runtime keeps the stream alive through join. No
                // driver or borrowed graph handle escapes the worker's scope.
                unsafe {
                    CudaDriver::with_external_context(setup.stream as *mut _, |driver| {
                        serve(driver, setup, layout, ready, queue)
                    })
                }
                .map_err(|e| e.to_string())
            })?;
        let session = Self { sender, worker };
        if started.recv().is_err() {
            session.close()?;
            return Err("PPO worker failed to initialize".into());
        }
        Ok(session)
    }

    /// # Safety
    /// Device ranges are valid on the borrowed stream through this call.
    /// Inputs are initialized, with a complete zero-based permutation.
    pub(crate) unsafe fn step(&self, tensors: &[Region]) -> Result<[f64; 4]> {
        if tensors.len() != PORTS {
            return Err("incomplete PPO update".into());
        }
        let (result, receiver) = mpsc::sync_channel(0);
        self.sender
            .send(Request {
                tensors: tensors.to_vec(),
                result,
            })
            .map_err(|_| "PPO worker stopped")?;
        Ok(receiver
            .recv()
            .map_err(|_| "PPO update failed, close for details")?)
    }

    pub(crate) fn close(self) -> Result<()> {
        drop(self.sender);
        self.worker.join().map_err(|_| "PPO worker panicked")??;
        Ok(())
    }
}

fn inputs<'d>(driver: &'d CudaDriver, count: u32, layout: Layout) -> Result<Vec<Buffer<'d>>> {
    let a = layout.actions;
    // Permutation, actor, actions, old mean, scale, log probability,
    // value, normalized advantage, return and privileged critic input.
    [1, layout.actor, a, a, a, 1, 1, 1, 1, layout.critic]
        .map(|n| Buffer::matrix(driver, count, n))
        .into_iter()
        .collect()
}

fn network<'d>(
    driver: &'d CudaDriver,
    rev: &Reverse,
    rows: u32,
    features: u32,
    outputs: u32,
) -> Result<Network<'d>> {
    let mut widths = INPUTS;
    widths[0] = features;
    let pass = Pass::with_inputs(driver, rows, widths, outputs)?;
    let scale = (outputs > 1)
        .then(|| Buffer::matrix(driver, 1, outputs))
        .transpose()?;
    Network::training(pass, scale, rev, Checks::default())
}

fn serve(
    driver: &CudaDriver,
    setup: Setup,
    layout: Layout,
    ready: SyncSender<()>,
    queue: Receiver<Request>,
) -> Result<()> {
    let [worlds, _, _, _, mut step] = setup.shape;
    let count = worlds * STEPS as u32;
    let rows = count / MINIBATCHES as u32;
    let [gradient, schedule, _] = layout.modules(driver, &setup.build)?;
    let (a, c) = layout.operators(driver, &setup.build)?;
    let c = c.ok_or("separate critic operators required")?;
    let libraries = Libraries::open(&setup.blas)?;
    let scratch = Buffer::matrix(driver, 1, (WORKSPACE / 4).try_into()?)?;
    let blas = Blas::new(&libraries, scratch.data)?;
    let rev = Reverse::new(driver, gradient)?;
    let actor = network(driver, &rev, rows, layout.actor, layout.actions)?;
    let critic = network(driver, &rev, rows, layout.critic, 1)?;
    let batch = Batch::new(driver, gradient, schedule, rows, layout.actions)?;
    let storage = inputs(driver, count, layout)?;
    let source = Gather {
        kernel: driver.get_function(gradient, "mlp_gather_split")?,
        rows,
        layout,
        inputs: std::array::from_fn(|i| &storage[i]),
        privileged: storage.last(),
    };
    let transfers = Transfers::new(&storage, &actor, &critic)?;
    let graph = batch_graph([&a, &c], &blas, &rev, &source, &batch, &actor, &critic)?;
    driver.copy_h2d(batch.rate.data, &[setup.rate])?;
    driver.copy_bytes_h2d(batch.steps.data, &step.to_le_bytes())?;
    driver.synchronize()?;
    let mut sequence = driver.external_sequence()?;
    ready.send(())?;
    for request in queue {
        transfers.validate(&request.tensors)?;
        step = step
            .checked_add(BATCHES as u32)
            .ok_or("PPO optimizer step overflow")?;
        // SAFETY: private graph addresses remain allocated on this worker.
        // The submitting runtime waits for completion and retains every
        // tensor until the ordered transfer back to the original stream.
        unsafe {
            sequence.submit::<Box<dyn std::error::Error>>(setup.stream as *mut _, |stream| {
                transfers.read(driver, stream, &request.tensors)?;
                for _ in 0..BATCHES {
                    graph.enqueue(stream)?;
                }
                transfers.write(driver, stream, &request.tensors)
            })?;
        }
        sequence.finish()?;
        request.result.send(batch.metrics(step)?)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_complete_updates_and_supported_layouts_can_resume() -> Result<()> {
        let mut setup = Setup {
            build: PathBuf::new(),
            blas: PathBuf::new(),
            stream: 3,
            shape: [6144, 65, 80, 15, 20],
            rate: 0.001,
        };
        assert_eq!(setup.layout()?, Layout::split("65 80 15")?);
        setup.shape[4] = 19;
        assert!(setup.layout().is_err());
        setup.shape[4] = 0;
        setup.shape[0] = MAX_LIVE_WORLDS + 1;
        assert!(setup.layout().is_err());
        Ok(())
    }
}
