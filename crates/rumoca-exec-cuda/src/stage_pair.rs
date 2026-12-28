// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Two ordered device regions sharing a typed exchange. Each tick's state
//! becomes the following tick's input without a host transfer.

mod residency;

use crate::{
    CUdeviceptr, CUfunction, CUmodule, CudaDriver, CudaError, CudaGraph, CudaGraphStage,
    CudaKernelArgument as Arg, CudaKernelStage,
};

#[derive(Clone, Copy)]
pub struct CudaStagePair {
    functions: [CUfunction; 2],
    bytes: u32,
    bins: u32,
    threads: [u32; 2],
    workers: [u32; 2],
    reservations: [residency::Reservation; 2],
}

pub struct StagePairBuffers<'a> {
    pub inputs: &'a [CUdeviceptr],
    pub exchange: CUdeviceptr,
    pub status: CUdeviceptr,
    /// One target per tick. Two allocations can alternate when earlier states
    /// are no longer needed.
    pub states: &'a [CUdeviceptr],
}

fn invalid(message: &str) -> CudaError {
    CudaError::InvalidInput {
        operation: "stage pair",
        message: message.into(),
    }
}

fn bytes_per_batch(worlds: u32, bytes: u32) -> Result<usize, CudaError> {
    if worlds == 0 || bytes == 0 {
        return Err(invalid("empty batch or exchange"));
    }
    (worlds as usize)
        .checked_mul(bytes as usize)
        .ok_or_else(|| invalid("batch size overflow"))
}

fn stage_layout(threads: u32, workers: u32) -> Result<(u32, u32), CudaError> {
    if !(32..=1024).contains(&threads) || !threads.is_multiple_of(32) {
        return Err(invalid("invalid block width"));
    }
    if workers != 1 && !(workers == 32 && threads == 32) {
        return Err(invalid(
            "one scalar per thread or one cooperative warp per block required",
        ));
    }
    Ok((threads, workers))
}

impl CudaDriver {
    /// Look up the generated entries and the stride of their common record.
    pub fn bind_stage_pair(
        &self,
        module: CUmodule,
        model: &str,
    ) -> Result<CudaStagePair, CudaError> {
        self.bind_entries(module, module, model)
    }

    /// Bind two whole-program compilations of the same generated pair. Require
    /// an identical source fingerprint and exchange ABI before any submission.
    pub fn bind_stage_pair_modules(
        &self,
        producer: CUmodule,
        consumer: CUmodule,
        model: &str,
    ) -> Result<CudaStagePair, CudaError> {
        let source = |module| -> Result<_, CudaError> {
            let (ptr, n) = self.module_global(module, &format!("{model}_pair_source"))?;
            let mut bytes = [0; 66];
            if ptr == 0 || n != bytes.len() {
                return Err(invalid("invalid pair fingerprint size"));
            }
            self.copy_bytes_d2h(&mut bytes, ptr)?;
            if bytes[0] != b'h' || bytes[65] != 0 || !bytes[1..65].iter().all(u8::is_ascii_hexdigit)
            {
                return Err(invalid("invalid pair fingerprint"));
            }
            Ok(bytes)
        };
        if source(producer)? != source(consumer)? {
            return Err(invalid("pair entries have different source fingerprints"));
        }
        for field in [
            "exchange_bytes",
            "producer_threads",
            "consumer_threads",
            "producer_workers",
            "consumer_workers",
            "producer_max_blocks_per_sm",
            "consumer_max_blocks_per_sm",
            "buckets",
        ] {
            let name = format!("{model}_{field}");
            if self.optional_global_u32(producer, &name)?
                != self.optional_global_u32(consumer, &name)?
            {
                return Err(invalid("inconsistent pair exchange or launch descriptors"));
            }
        }
        self.bind_entries(producer, consumer, model)
    }

    fn bind_entries(
        &self,
        module: CUmodule,
        second: CUmodule,
        model: &str,
    ) -> Result<CudaStagePair, CudaError> {
        let descriptor = format!("{model}_exchange_bytes");
        let bytes = self
            .optional_global_u32(module, &descriptor)?
            .ok_or(CudaError::MissingSymbol(descriptor))?;
        let producer = self.get_function(module, &format!("{model}_producer"))?;
        let consumer = self.get_function(second, &format!("{model}_consumer"))?;
        let bins = self
            .optional_global_u32(module, &format!("{model}_buckets"))?
            .unwrap_or(0);
        let layout = |name: &str, kernel| {
            let read = |suffix: &str| {
                self.optional_global_u32(module, &format!("{model}_{name}_{suffix}"))
            };
            let (threads, workers) = stage_layout(
                read("threads")?.unwrap_or(32),
                read("workers")?.unwrap_or(1),
            )?;
            let cap = read("max_blocks_per_sm")?.unwrap_or(0);
            let reservation = residency::Reservation::bind(self, kernel, threads, cap)?
                .ok_or_else(|| invalid(&format!("{name} cannot enforce {cap} blocks per SM")))?;
            Ok::<_, CudaError>((threads, workers, reservation))
        };
        let (first, left, a) = layout("producer", producer)?;
        let (second, right, b) = layout("consumer", consumer)?;
        Ok(CudaStagePair {
            bins,
            threads: [first, second],
            workers: [left, right],
            reservations: [a, b],
            functions: [producer, consumer],
            bytes,
        })
    }
}

impl StagePairBuffers<'_> {
    fn tick_arguments(&self, worlds: u32) -> Result<Vec<Vec<Arg>>, CudaError> {
        if self.inputs.is_empty()
            || self.states.is_empty()
            || self.exchange == 0
            || self.status == 0
            || self.inputs.contains(&0)
            || self.states.contains(&0)
        {
            return Err(invalid("expected inputs, states, status, and exchange"));
        }
        let mut previous = 0;
        let mut ticks = Vec::with_capacity(self.states.len());
        for &output in self.states {
            if previous == output {
                return Err(invalid("successive state buffers alias"));
            }
            let mut args: Vec<_> = self.inputs.iter().copied().map(Arg::Address).collect();
            args.extend([
                Arg::Address(output),
                Arg::Address(self.status),
                Arg::Unsigned(worlds),
                Arg::Address(previous),
                Arg::Address(self.exchange),
            ]);
            ticks.push(args);
            previous = output;
        }
        Ok(ticks)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct OrderStorage {
    /// Bytes for private records, then one list per bin.
    start: usize,
    /// Separate histograms permit a single zero fill before the first tick.
    stride: usize,
    total: usize,
}

impl OrderStorage {
    fn new(worlds: u32, record: u32, bins: u32, ticks: usize) -> Result<Self, CudaError> {
        let bytes = bytes_per_batch(worlds, record)?;
        if ticks == 0 || !matches!(bins, 0 | 2..=256) || !record.is_multiple_of(4) {
            return Err(invalid("invalid histogram layout"));
        }
        let stride = bins as usize * 4;
        let size = || invalid("histogram overflow");
        let start = bytes
            .checked_add(stride.checked_mul(worlds as usize).ok_or_else(size)?)
            .ok_or_else(size)?;
        let total = start
            .checked_add(stride.checked_mul(ticks).ok_or_else(size)?)
            .ok_or_else(size)?;
        Ok(Self {
            start,
            stride,
            total,
        })
    }
    fn bind(
        self,
        base: CUdeviceptr,
        ticks: &mut [Vec<Arg>],
    ) -> Result<Option<CudaGraphStage<'static>>, CudaError> {
        if self.stride == 0 {
            return Ok(None);
        }
        base.checked_add(self.total as u64)
            .ok_or_else(|| invalid("device address overflow"))?;
        let counts = base + self.start as u64;
        for (tick, arguments) in ticks.iter_mut().enumerate() {
            arguments.push(Arg::Address(counts + (tick * self.stride) as u64));
        }
        Ok(Some(CudaGraphStage::Fill {
            destination: counts,
            byte: 0,
            bytes: self.total - self.start,
            predecessors: &[],
        }))
    }
}

impl CudaStagePair {
    pub fn exchange_bytes(self, worlds: u32, ticks: usize) -> Result<usize, CudaError> {
        Ok(OrderStorage::new(worlds, self.bytes, self.bins, ticks)?.total)
    }

    pub fn block_threads(self) -> [u32; 2] {
        self.threads
    }

    pub fn workers_per_world(self) -> [u32; 2] {
        self.workers
    }

    fn blocks(self, entry: usize, worlds: u32) -> u32 {
        worlds.div_ceil(self.threads[entry] / self.workers[entry])
    }

    /// Extra shared bytes in each launch after checking actual grid demand.
    pub fn dynamic_shared_bytes(self, worlds: u32) -> [u32; 2] {
        std::array::from_fn(|i| self.reservations[i].for_grid(self.blocks(i, worlds)))
    }

    pub fn record_bytes(self) -> u32 {
        self.bytes
    }

    pub fn bucket_count(self) -> u32 {
        self.bins
    }

    pub fn functions(self) -> [CUfunction; 2] {
        self.functions
    }

    fn kernel<'a>(
        self,
        entry: usize,
        worlds: u32,
        arguments: &'a [Arg],
        predecessors: &'a [usize],
    ) -> CudaKernelStage<'a> {
        let width = self.threads[entry];
        CudaKernelStage {
            function: self.functions[entry],
            grid: [self.blocks(entry, worlds), 1, 1],
            block: [width, 1, 1],
            shared_bytes: self.dynamic_shared_bytes(worlds)[entry],
            arguments,
            predecessors,
        }
    }

    /// Measure the two entries separately in tick order with stream events.
    /// Each producer measurement includes the histogram reset when ordered.
    /// The complete graph is the source of end-to-end timings.
    ///
    /// # Safety
    /// All preconditions of [Self::build] apply. The caller must also have
    /// completed any earlier use of the buffers. This function synchronizes
    /// the default stream after each stage.
    pub unsafe fn profile(
        self,
        driver: &CudaDriver,
        worlds: u32,
        buffers: &StagePairBuffers<'_>,
        rounds: usize,
    ) -> Result<Vec<Vec<[std::time::Duration; 2]>>, CudaError> {
        if rounds == 0 {
            return Err(invalid("expected at least one measurement"));
        }
        let mut ticks = buffers.tick_arguments(worlds)?;
        let order = OrderStorage::new(worlds, self.bytes, self.bins, ticks.len())?;
        let clear = order.bind(buffers.exchange, &mut ticks)?;
        let mut entries = Vec::with_capacity(ticks.len());
        for (tick, args) in ticks.iter().enumerate() {
            let mut producer = Vec::with_capacity(2);
            if let Some(CudaGraphStage::Fill {
                destination, byte, ..
            }) = &clear
            {
                producer.push(CudaGraphStage::Fill {
                    destination: *destination + (tick * order.stride) as u64,
                    byte: *byte,
                    bytes: order.stride,
                    predecessors: &[],
                });
            }
            let after_clear = if producer.is_empty() {
                &[][..]
            } else {
                &[0][..]
            };
            producer.push(CudaGraphStage::Kernel(self.kernel(
                0,
                worlds,
                args,
                after_clear,
            )));
            let consumer = CudaGraphStage::Kernel(self.kernel(1, worlds, args, &[]));
            // SAFETY: the argument layout is identical to build, and the
            // event after each entry completes before the next submission.
            entries.push(unsafe {
                (
                    driver.build_graph(&producer)?,
                    driver.build_graph(&[consumer])?,
                )
            });
        }
        let mut timer = driver.graph_timer()?;
        let stream = crate::CUstream::null();
        let mut samples = Vec::with_capacity(rounds);
        for _ in 0..rounds {
            let mut record = Vec::with_capacity(entries.len());
            for (producer, consumer) in &entries {
                // SAFETY: stage completion is synchronous and the buffers
                // stay live through the final event.
                record.push(unsafe {
                    [
                        timer.measure(producer, stream)?,
                        timer.measure(consumer, stream)?,
                    ]
                });
            }
            samples.push(record);
        }
        Ok(samples)
    }

    /// Execute an independent pair per tick with a barrier between the two
    /// stages and between ticks. Replays start with the original inputs.
    ///
    /// # Safety
    /// Both entries must be the matched generated pair. All addresses must
    /// belong to this driver's context and stay live until the last replay
    /// completes. Input and state allocations must have the generated layout.
    /// Reserve exchange_bytes(worlds, states.len()) and one i32 status per world.
    /// Writable ranges must be disjoint except for state reuse after the last read.
    pub unsafe fn build<'a>(
        self,
        driver: &'a CudaDriver,
        worlds: u32,
        buffers: &StagePairBuffers<'_>,
    ) -> Result<CudaGraph<'a>, CudaError> {
        let mut ticks = buffers.tick_arguments(worlds)?;
        let order = OrderStorage::new(worlds, self.bytes, self.bins, ticks.len())?;
        let clear = order.bind(buffers.exchange, &mut ticks)?;
        let count = ticks
            .len()
            .checked_mul(2)
            .and_then(|n| n.checked_add(1))
            .ok_or_else(|| invalid("too many ticks"))?;
        let indices: Vec<_> = (0..count).collect();
        let mut stages = Vec::with_capacity(count);
        stages.extend(clear);
        for arguments in &ticks {
            for entry in 0..2 {
                let i = stages.len();
                stages.push(CudaGraphStage::Kernel(self.kernel(
                    entry,
                    worlds,
                    arguments,
                    &indices[i.saturating_sub(1)..i],
                )));
            }
        }
        // SAFETY: graph arguments are copied into the graph. Every write
        // precedes its consumer, including the initial histogram clear.
        unsafe { driver.build_graph(&stages) }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_stage_maps_a_partial_batch_to_complete_worker_groups() {
        for (width, workers, blocks) in [(32, 32, 129), (32, 1, 5), (128, 1, 2)] {
            let (t, w) = stage_layout(width, workers).unwrap();
            assert_eq!(129u32.div_ceil(t / w), blocks);
        }
        for (t, w) in [(0, 1), (64, 32), (48, 1), (32, 16), (32, 0), (2048, 1)] {
            assert!(stage_layout(t, w).is_err());
        }
    }

    #[test]
    fn first_tick_reads_external_inputs_then_uses_the_previous_slot() {
        let buffers = StagePairBuffers {
            inputs: &[101, 102],
            states: &[11, 12, 11],
            status: 31,
            exchange: 32,
        };
        let calls = buffers.tick_arguments(10).unwrap();
        for (args, (dest, src)) in calls.iter().zip([(11, 0), (12, 11), (11, 12)]) {
            assert!(
                matches!(args[..],[Arg::Address(101),Arg::Address(102),Arg::Address(x),Arg::Address(31),
                Arg::Unsigned(10),Arg::Address(y),Arg::Address(32)] if x==dest && y==src)
            );
        }
    }

    #[test]
    fn histogram_addresses_follow_all_queues_and_do_not_overlap() {
        let order = OrderStorage::new(5, 16, 3, 4).unwrap();
        assert_eq!(
            order,
            OrderStorage {
                start: 140,
                stride: 12,
                total: 188
            }
        );
        let mut ticks = vec![vec![]; 4];
        let clear = order.bind(1000, &mut ticks).unwrap().unwrap();
        assert!(matches!(
            clear,
            CudaGraphStage::Fill {
                destination: 1140,
                bytes: 48,
                byte: 0,
                ..
            }
        ));
        for (call, ptr) in ticks.iter().zip([1140, 1152, 1164, 1176]) {
            assert!(matches!(call.as_slice(),[Arg::Address(value)] if *value==ptr));
        }
        assert!(order.bind(u64::MAX - 48, &mut ticks).is_err());
        assert_eq!(OrderStorage::new(5, 16, 0, 4).unwrap().total, 80);
        for bins in [1, 257, u32::MAX] {
            assert!(OrderStorage::new(5, 16, bins, 4).is_err());
        }
        assert!(OrderStorage::new(1, 16, 64, usize::MAX).is_err());
    }

    #[test]
    fn requires_independent_state_buffers_and_space() {
        for states in [&[][..], &[11, 11], &[0]] {
            let buffers = StagePairBuffers {
                inputs: &[31],
                states,
                status: 12,
                exchange: 14,
            };
            assert!(buffers.tick_arguments(10).is_err());
        }
        assert_eq!(bytes_per_batch(10, 16).unwrap(), 160);
        assert!(bytes_per_batch(0, 16).is_err());
        assert!(bytes_per_batch(1, 0).is_err());
    }
}
