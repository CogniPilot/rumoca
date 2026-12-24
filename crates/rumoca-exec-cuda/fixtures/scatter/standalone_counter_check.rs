// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay deterministic Modelica counters and their pinned CUDA schedule.

#[path = "standalone_counter_check/integer_buffers.rs"]
mod integer_buffers;
mod standalone_cuda_check;

use standalone_cuda_check::{Device, Handle, Stream, check, dot_path};
use std::{ffi::CString, io, ptr};

#[repr(C)]
struct RadixBuffers {
    keys: [*mut i64; 2],
    payloads: [*mut i32; 2],
    count: u32,
    selector: u32,
}

#[derive(Clone, Copy)]
#[repr(C)]
struct CounterState {
    destination: i32,
    sum: i32,
}

#[repr(C)]
struct CounterBuffers {
    keys: *const i64,
    indices: *const i32,
    values: *const i32,
    bases: *const i32,
    states: *mut CounterState,
    inclusive: *mut CounterState,
    prefixes: *mut i32,
    totals: *mut i32,
    counter_count: i32,
    record_count: i32,
}

unsafe extern "C" {
    fn rumoca_sort_indices(
        temp: Handle,
        bytes: *mut usize,
        buffers: *mut RadixBuffers,
        stream: Handle,
    ) -> i32;
    fn rumoca_counter_index(indices: *mut i32, count: i32, stream: Handle) -> i32;
    fn rumoca_counter_prepare(buffers: *const CounterBuffers, stream: Handle) -> i32;
    fn rumoca_counter_scan(
        temp: Handle,
        bytes: *mut usize,
        buffers: *const CounterBuffers,
        stream: Handle,
    ) -> i32;
    fn rumoca_counter_publish(buffers: *const CounterBuffers, stream: Handle) -> i32;
    fn rumoca_counter_writeback(
        keys: *const i64,
        count: i32,
        totals: *const i32,
        counters: *mut i32,
        counter_count: i32,
        stream: Handle,
    ) -> i32;
    fn rumoca_counter_validate(
        expected: *const i32,
        observed: *const i32,
        count: i32,
        error: *mut i32,
        debug: i32,
        stream: Handle,
    ) -> i32;
    fn rumoca_counter_reference_records() -> usize;
    fn rumoca_counter_reference_destinations() -> usize;
    fn rumoca_counter_reference_workspace() -> usize;
    fn rumoca_counter_reference_enqueue(
        keys: *const i64,
        values: *const i64,
        order: *const i64,
        bases: *const i64,
        output: *mut i64,
        workspace: *mut u8,
        stream: Handle,
    ) -> i32;
}

fn upload<T: Copy>(data: &[T]) -> io::Result<Device<T>> {
    let device = Device::new(data.len())?;
    device.upload(data)?;
    Ok(device)
}

fn expect<T: Copy + PartialEq + std::fmt::Debug>(
    device: &Device<T>,
    expected: &[T],
    stage: &str,
) -> io::Result<()> {
    let mut result = expected.to_vec();
    device.download(&mut result)?;
    if let Some(index) = result
        .iter()
        .zip(expected)
        .position(|(actual, expected)| actual != expected)
    {
        return Err(io::Error::other(format!(
            "{stage} index {index}: expected {:?}, observed {:?}",
            expected[index], result[index]
        )));
    }
    Ok(())
}

struct Fixture {
    keys: Vec<i64>,
    values: Vec<i32>,
    bases: Vec<i32>,
    order: Vec<usize>,
    prefixes: Vec<i32>,
    totals: Vec<i32>,
}

impl Fixture {
    fn new(records: usize, destinations: usize) -> Self {
        let mut keys: Vec<_> = (0..records)
            .map(|i| {
                let destination = ((i * 11) % (destinations + 5)) as i64 - 2;
                (destination << 32) | (i % 2) as i64
            })
            .collect();
        keys[0] = i64::MIN;
        keys[1] = i64::MAX;
        let values: Vec<_> = (0..records).map(|i| (i % 7) as i32 - 2).collect();
        let bases: Vec<_> = (0..destinations).map(|i| 7 + i as i32 * 11).collect();
        let mut order: Vec<_> = (0..records).collect();
        order.sort_by_key(|&index| keys[index]);
        let mut prefixes = vec![-1; records];
        let mut totals = bases.clone();
        let mut previous = -1;
        let mut total = 0;
        for &index in &order {
            let destination = (keys[index] >> 32) as i32;
            if destination < 0 {
                continue;
            }
            if previous != destination {
                total = bases.get(destination as usize).copied().unwrap_or_default();
                previous = destination;
            }
            prefixes[index] = total;
            total += values[index];
            if let Some(published) = totals.get_mut(destination as usize) {
                *published = total;
            }
        }
        Self {
            keys,
            values,
            bases,
            order,
            prefixes,
            totals,
        }
    }

    fn check_modelica(&self, stream: &Stream) -> io::Result<()> {
        let widen = |input: &[i32]| input.iter().copied().map(i64::from).collect::<Vec<_>>();
        let keys = upload(&self.keys)?;
        let values = upload(&widen(&self.values))?;
        let order = upload(&self.order.iter().map(|&i| i as i64 + 1).collect::<Vec<_>>())?;
        let bases = upload(&widen(&self.bases))?;
        let expected = [widen(&self.prefixes), widen(&self.totals)].concat();
        let output = Device::new(expected.len())?;
        let workspace = Device::new(unsafe { rumoca_counter_reference_workspace() })?;
        check(
            unsafe {
                rumoca_counter_reference_enqueue(
                    keys.ptr(),
                    values.ptr(),
                    order.ptr(),
                    bases.ptr(),
                    output.ptr(),
                    workspace.ptr(),
                    stream.handle(),
                )
            },
            "enqueue Modelica counter equations",
        )?;
        stream.synchronize()?;
        expect(&output, &expected, "Modelica counter reference")
    }

    fn check_native(&self, stream: &Stream, dot: Option<&CString>) -> io::Result<()> {
        let record_count = i32::try_from(self.keys.len()).map_err(io::Error::other)?;
        let counter_count = i32::try_from(self.bases.len()).map_err(io::Error::other)?;
        let key_buffers = [upload(&self.keys)?, Device::new(self.keys.len())?];
        let index_buffers = [Device::new(self.keys.len())?, Device::new(self.keys.len())?];
        let values = upload(&self.values)?;
        let bases = upload(&self.bases)?;
        let states = Device::new(self.keys.len())?;
        let inclusive = Device::new(self.keys.len())?;
        let prefixes = upload(&vec![-1; self.keys.len()])?;
        let totals = upload(&self.bases)?;
        let counts = upload(&self.bases)?;
        let expected = upload(&self.totals)?;
        let status = upload(&[0])?;
        // Write each destination once, including invalid endpoints that must be ignored.
        let writeback_keys: Vec<_> = (-1..=counter_count).map(|i| i64::from(i) << 32).collect();
        let writeback = upload(&writeback_keys)?;
        let mut radix = RadixBuffers {
            keys: key_buffers.each_ref().map(Device::ptr),
            payloads: index_buffers.each_ref().map(Device::ptr),
            count: record_count as u32,
            selector: 0,
        };
        let mut buffers = CounterBuffers {
            keys: key_buffers[0].ptr(),
            indices: index_buffers[0].ptr(),
            values: values.ptr(),
            bases: bases.ptr(),
            states: states.ptr(),
            inclusive: inclusive.ptr(),
            prefixes: prefixes.ptr(),
            totals: totals.ptr(),
            counter_count,
            record_count,
        };
        let (mut sort_bytes, mut scan_bytes) = (0, 0);
        check(
            unsafe {
                rumoca_sort_indices(
                    ptr::null_mut(),
                    &mut sort_bytes,
                    &mut radix,
                    stream.handle(),
                )
            },
            "query radix workspace",
        )?;
        check(
            unsafe {
                rumoca_counter_scan(ptr::null_mut(), &mut scan_bytes, &buffers, stream.handle())
            },
            "query counter scan workspace",
        )?;
        let sort = Device::<u8>::new(sort_bytes)?;
        let scan = Device::<u8>::new(scan_bytes)?;
        stream.replay(dot, |stream| {
            // SAFETY: All device buffers outlive the graph and its execution. Workspace
            // bytes are queried from the same operations before beginning capture.
            unsafe {
                check(
                    rumoca_counter_index(index_buffers[0].ptr(), record_count, stream),
                    "capture index initialization",
                )?;
                check(
                    rumoca_sort_indices(sort.ptr().cast(), &mut sort_bytes, &mut radix, stream),
                    "capture radix sort",
                )?;
                buffers.keys = radix.keys[radix.selector as usize];
                buffers.indices = radix.payloads[radix.selector as usize];
                check(
                    rumoca_counter_prepare(&buffers, stream),
                    "capture counter state preparation",
                )?;
                check(
                    rumoca_counter_scan(scan.ptr().cast(), &mut scan_bytes, &buffers, stream),
                    "capture counter scan",
                )?;
                check(
                    rumoca_counter_publish(&buffers, stream),
                    "capture prefix publication",
                )?;
                check(
                    rumoca_counter_writeback(
                        writeback.ptr(),
                        counter_count + 2,
                        totals.ptr(),
                        counts.ptr(),
                        counter_count,
                        stream,
                    ),
                    "capture counter writeback",
                )?;
                check(
                    rumoca_counter_validate(
                        expected.ptr(),
                        counts.ptr(),
                        counter_count,
                        status.ptr(),
                        0,
                        stream,
                    ),
                    "capture counter validation",
                )
            }
        })?;
        expect(&prefixes, &self.prefixes, "counter exclusive prefixes")?;
        expect(&totals, &self.totals, "counter totals")?;
        expect(&counts, &self.totals, "counter writeback")?;
        expect(&status, &[0], "equal replay status")?;
        self.check_divergence(&expected, &counts, &status, stream)
    }

    fn check_divergence(
        &self,
        expected: &Device<i32>,
        counts: &Device<i32>,
        status: &Device<i32>,
        stream: &Stream,
    ) -> io::Result<()> {
        let mut wrong = self.totals.clone();
        wrong[0] += 1;
        counts.upload(&wrong)?;
        let count = i32::try_from(wrong.len()).map_err(io::Error::other)?;
        check(
            unsafe {
                rumoca_counter_validate(
                    expected.ptr(),
                    counts.ptr(),
                    count,
                    status.ptr(),
                    1,
                    stream.handle(),
                )
            },
            "validate divergent replay",
        )?;
        stream.synchronize()?;
        expect(status, &[2], "divergent replay status")
    }
}

fn main() -> io::Result<()> {
    let dot = dot_path()?;
    let stream = Stream::new()?;
    let records = unsafe { rumoca_counter_reference_records() };
    let destinations = unsafe { rumoca_counter_reference_destinations() };
    let small = Fixture::new(records, destinations);
    small.check_modelica(&stream)?;
    small.check_native(&stream, None)?;
    println!("Modelica and CUDA counter replay matched for {records} records");
    let large = Fixture::new(65_539, 37);
    large.check_native(&stream, dot.as_ref())?;
    println!("CUDA graph counter replay matched for 65,539 records");
    integer_buffers::check_replay(&stream)
}
