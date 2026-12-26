// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay the generated scalar and component binned scatter graph.

mod standalone_cuda_check;
mod standalone_scatter_graph;
mod warp_reference;

use standalone_cuda_check::{Device, Handle, Stream, check, dot_path};
use standalone_scatter_graph::ScatterGraph;
use std::{
    ffi::{CString, OsStr},
    io,
    os::unix::ffi::OsStrExt,
    path::{Path, PathBuf},
    ptr,
};
use warp_reference::WarpReference;

#[repr(C)]
struct RadixBuffers {
    keys: [*mut i64; 2],
    payloads: [Handle; 2],
    count: u32,
    selector: u32,
}

#[repr(C)]
struct BinnedBuffers {
    keys: *mut i64,
    sorted_payload: Handle,
    component_values: *const f32,
    unique_dests: *mut i32,
    aggregates: *mut [f32; 6],
    num_runs: *mut i32,
    destination: *mut f32,
    record_count: i32,
    destination_count: i32,
    components: i32,
}

type Sort = unsafe extern "C" fn(Handle, *mut usize, *mut RadixBuffers, Handle) -> i32;

unsafe extern "C" {
    fn rumoca_sort_indices(
        temp: Handle,
        bytes: *mut usize,
        buffers: *mut RadixBuffers,
        stream: Handle,
    ) -> i32;
    fn rumoca_sort_values(
        temp: Handle,
        bytes: *mut usize,
        buffers: *mut RadixBuffers,
        stream: Handle,
    ) -> i32;
    fn rumoca_counter_index(indices: *mut i32, count: i32, stream: Handle) -> i32;
    fn rumoca_binned_reduce(
        temp: Handle,
        bytes: *mut usize,
        buffers: *const BinnedBuffers,
        component: i32,
        stream: Handle,
    ) -> i32;
    fn rumoca_binned_publish(buffers: *const BinnedBuffers, component: i32, stream: Handle) -> i32;
}

fn upload<T: Copy>(data: &[T]) -> io::Result<Device<T>> {
    let device = Device::new(data.len())?;
    device.upload(data)?;
    Ok(device)
}

struct Fixture {
    components: i32,
    keys: Vec<i64>,
    values: Vec<f32>,
    initial: Vec<f32>,
}

impl Fixture {
    fn exact(records: usize, destinations: usize, components: i32) -> Self {
        let width = components as usize;
        let scale =
            |destination: i64| f32::from_bits((95 + destination.rem_euclid(64) as u32) << 23);
        let mut keys = Vec::with_capacity(records);
        let mut values = Vec::with_capacity(records * width);
        for record in 0..records {
            let destination = ((record * 179) % (destinations + 5)) as i64 - 2;
            keys.push((destination << 32) | ((record % 5) as i64));
            for component in 0..width {
                let digit = ((record + component * 3) % 15) as i32 - 7;
                values.push(digit as f32 * scale(destination));
            }
        }
        let initial = (0..destinations)
            .flat_map(|row| {
                (0..width).map(move |component| (1 + component) as f32 * scale(row as i64))
            })
            .collect();
        Self {
            keys,
            values,
            initial,
            components,
        }
    }

    fn mixed(records: usize, destinations: usize, components: i32) -> Self {
        let mut fixture = Self::exact(records, destinations, components);
        for (index, value) in fixture.values.iter_mut().enumerate() {
            let bits = (index as u32).wrapping_mul(0x9e37_79b9);
            *value = match index % 379 {
                0 => f32::NAN,
                7 => f32::INFINITY,
                13 => f32::NEG_INFINITY,
                23 => -0.0,
                29 => f32::from_bits((bits & 0x8000_0000) | 1),
                _ => f32::from_bits(((bits >> 23) % 255) << 23 | (bits & 0x807f_ffff)),
            };
        }
        fixture
    }

    fn bin_boundaries() -> Self {
        let mut fixture = Self {
            components: 1,
            keys: Vec::new(),
            values: Vec::new(),
            initial: Vec::new(),
        };
        // Test every finite exponent, both signs and the subnormal split.
        // Cancellation exposes a low bin that would otherwise round away.
        for exponent in 0..255u32 {
            for sign in [0, 1 << 31] {
                for fraction in [0, 1, 131071, 131072, 131073, 0x3fffff, 0x7ffffe, 0x7fffff] {
                    let value = f32::from_bits(sign | (exponent << 23) | fraction);
                    for distance in [0, 13, 26, 39] {
                        let shifted = exponent.saturating_sub(distance);
                        let tail = f32::from_bits(sign | (shifted << 23) | fraction);
                        let key = (fixture.initial.len() as i64) << 32;
                        fixture.keys.extend([key, key | 1, key | 2]);
                        fixture.values.extend([value, tail, -value]);
                        fixture.initial.push(0.0);
                    }
                }
            }
        }
        fixture
    }

    fn verify_exact(&self, published: &[f32]) -> io::Result<()> {
        let width = self.components as usize;
        let mut sums = vec![0.0f64; self.initial.len()];
        for (&key, record) in self.keys.iter().zip(self.values.chunks_exact(width)) {
            let row = key >> 32;
            if row < 0 || row >= (self.initial.len() / width) as i64 {
                continue;
            }
            let start = row as usize * width;
            for (sum, &value) in sums[start..start + width].iter_mut().zip(record) {
                *sum += f64::from(value);
            }
        }
        for (index, ((&actual, &initial), sum)) in
            published.iter().zip(&self.initial).zip(sums).enumerate()
        {
            let expected = (sum as f32 + initial).to_bits();
            if actual.to_bits() != expected {
                return Err(io::Error::other(format!(
                    "destination {index} expected 0x{expected:08x}, got 0x{:08x}",
                    actual.to_bits()
                )));
            }
        }
        Ok(())
    }

    fn run(&self, stream: &Stream, dot: Option<&CString>) -> io::Result<Vec<f32>> {
        let records = self.keys.len();
        let keys = [upload(&self.keys)?, Device::new(records)?];
        // Float32 and signed indices both occupy one word. The selected C ABI
        // determines the payload type throughout a replay.
        let payload = [Device::<u32>::new(records)?, Device::new(records)?];
        let original = if self.components == 1 {
            payload[0].upload(&self.values.iter().map(|v| v.to_bits()).collect::<Vec<_>>())?;
            None
        } else {
            Some(upload(&self.values)?)
        };
        let destinations = upload(&self.initial)?;
        let unique_dests = Device::new(records)?;
        let aggregates = Device::new(records)?;
        let num_runs = Device::new(1)?;
        let mut radix = RadixBuffers {
            keys: keys.each_ref().map(Device::ptr),
            payloads: payload.each_ref().map(|buffer| buffer.ptr().cast()),
            count: u32::try_from(records).map_err(io::Error::other)?,
            selector: 0,
        };
        let mut binned = BinnedBuffers {
            keys: radix.keys[0],
            sorted_payload: radix.payloads[0],
            component_values: original
                .as_ref()
                .map_or(ptr::null(), |buffer| buffer.ptr().cast_const()),
            unique_dests: unique_dests.ptr(),
            aggregates: aggregates.ptr(),
            num_runs: num_runs.ptr(),
            destination: destinations.ptr(),
            record_count: i32::try_from(records).map_err(io::Error::other)?,
            destination_count: i32::try_from(self.initial.len() / self.components as usize)
                .map_err(io::Error::other)?,
            components: self.components,
        };
        let sort: Sort = if self.components == 1 {
            rumoca_sort_values
        } else {
            rumoca_sort_indices
        };
        capture(stream, dot, sort, &mut radix, &mut binned)?;
        let mut result = vec![0.0; self.initial.len()];
        destinations.download(&mut result)?;
        Ok(result)
    }
}

fn compare_bits(actual: &[f32], expected: &[f32]) -> io::Result<()> {
    assert_eq!(actual.len(), expected.len());
    if let Some(index) = actual
        .iter()
        .zip(expected)
        .position(|(actual, expected)| actual.to_bits() != expected.to_bits())
    {
        return Err(io::Error::other(format!(
            "Warp destination {index} expected 0x{:08x}, got 0x{:08x}",
            expected[index].to_bits(),
            actual[index].to_bits()
        )));
    }
    Ok(())
}

fn compare_rebound(
    deployment: &ScatterGraph,
    reference: &WarpReference,
    fixture: &Fixture,
    stream: &Stream,
    expected: &[f32],
) -> io::Result<()> {
    let substituted = reference.replay_configure(fixture, stream, None, |graph| {
        let counts = deployment.replace(&[graph])?;
        println!(
            "Rebound {} records with {} component(s): {counts:?}",
            fixture.keys.len(),
            fixture.components,
        );
        Ok(())
    })?;
    compare_bits(&substituted, expected)
}

fn capture(
    stream: &Stream,
    dot: Option<&CString>,
    sort: Sort,
    radix: &mut RadixBuffers,
    binned: &mut BinnedBuffers,
) -> io::Result<()> {
    let (mut sort_bytes, mut reduce_bytes) = (0, 0);
    // SAFETY: The query and captured operations use the same layouts. The
    // allocations backing radix and binned live until the graph completes.
    unsafe {
        check(
            sort(ptr::null_mut(), &mut sort_bytes, radix, stream.handle()),
            "query binned sort workspace",
        )?;
        check(
            rumoca_binned_reduce(
                ptr::null_mut(),
                &mut reduce_bytes,
                binned,
                0,
                stream.handle(),
            ),
            "query binned reduction workspace",
        )?;
    }
    let sort_storage = Device::<u8>::new(sort_bytes)?;
    let reduce_storage = Device::<u8>::new(reduce_bytes)?;
    stream.replay(dot, |stream| unsafe {
        if binned.components > 1 {
            check(
                rumoca_counter_index(radix.payloads[0].cast(), binned.record_count, stream),
                "capture binned record indexing",
            )?;
        }
        check(
            sort(sort_storage.ptr().cast(), &mut sort_bytes, radix, stream),
            "capture binned sort",
        )?;
        let selected = radix.selector as usize;
        binned.keys = radix.keys[selected];
        binned.sorted_payload = radix.payloads[selected];
        for component in 0..binned.components {
            check(
                rumoca_binned_reduce(
                    reduce_storage.ptr().cast(),
                    &mut reduce_bytes,
                    binned,
                    component,
                    stream,
                ),
                "capture binned reduction",
            )?;
            check(
                rumoca_binned_publish(binned, component, stream),
                "capture binned publication",
            )?;
        }
        Ok(())
    })
}

fn main() -> io::Result<()> {
    let dot = dot_path()?;
    let reference_dot = dot
        .as_ref()
        .map(|dot| {
            let path = Path::new(OsStr::from_bytes(dot.as_bytes()));
            CString::new(
                path.with_file_name("binned_reference_graph.dot")
                    .as_os_str()
                    .as_bytes(),
            )
        })
        .transpose()?;
    let stream = Stream::new()?;
    let reference = std::env::args_os()
        .nth(2)
        .map(|path| WarpReference::load(&path))
        .transpose()?;
    let paths: Vec<_> = std::env::args_os().skip(3).map(PathBuf::from).collect();
    let deployment = match paths.as_slice() {
        [] => None,
        [radix, counter, reduce, publish, readelf] => Some(ScatterGraph::load(
            &[radix, counter, reduce, publish],
            readelf,
        )?),
        _ => {
            return Err(io::Error::other(
                "expected radix, counter, reduce, publish and readelf paths",
            ));
        }
    };
    let mut compared = 0;
    for records in [16, 65_539] {
        for components in [1, 3, 6] {
            let fixture = Fixture::exact(records, 500, components);
            let path = dot
                .as_ref()
                .filter(|_| records == 65_539 && components == 6);
            let actual = fixture.run(&stream, path)?;
            fixture.verify_exact(&actual)?;
            if let Some(reference) = &reference {
                let reference_path = reference_dot.as_ref().filter(|_| path.is_some());
                let expected = reference.replay(&fixture, &stream, reference_path)?;
                compare_bits(&actual, &expected)?;
                if records == 16
                    && let Some(deployment) = &deployment
                {
                    compare_rebound(deployment, reference, &fixture, &stream, &expected)?;
                }
                compared += expected.len();
            }
            println!("Matched {records} binned records with {components} component(s)");
        }
    }
    if let Some(reference) = &reference {
        for components in [1, 3, 6] {
            let fixture = Fixture::mixed(8192, 500, components);
            let actual = fixture.run(&stream, None)?;
            let expected = reference.replay(&fixture, &stream, None)?;
            compare_bits(&actual, &expected)?;
            if let Some(deployment) = &deployment {
                compare_rebound(deployment, reference, &fixture, &stream, &expected)?;
            }
            compared += expected.len();
        }
        let boundaries = Fixture::bin_boundaries();
        let actual = boundaries.run(&stream, None)?;
        let expected = reference.replay(&boundaries, &stream, None)?;
        compare_bits(&actual, &expected)?;
        compared += expected.len();
        println!("Matched {compared} Binary32 destinations bitwise against native Warp 1.20.1");
    }
    Ok(())
}
