// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay the generated radix deployment and its Modelica reference without Warp.

mod standalone_cuda_check;

use standalone_cuda_check::{Device, Handle, Stream, check, dot_path};
use std::{
    ffi::{CString, c_int},
    io, ptr,
};

type Sort = unsafe extern "C" fn(Handle, *mut usize, *mut Buffers, Handle) -> c_int;

#[repr(C)]
struct Buffers {
    keys: [*mut i64; 2],
    payloads: [Handle; 2],
    count: u32,
    selector: u32,
}

unsafe extern "C" {
    fn rumoca_sort_indices(
        temp: Handle,
        bytes: *mut usize,
        buffers: *mut Buffers,
        stream: Handle,
    ) -> c_int;
    fn rumoca_sort_values(
        temp: Handle,
        bytes: *mut usize,
        buffers: *mut Buffers,
        stream: Handle,
    ) -> c_int;
    fn rumoca_radix_reference_count() -> usize;
    fn rumoca_radix_reference_workspace() -> usize;
    fn rumoca_radix_reference_enqueue(
        keys: *const i64,
        order: *mut i64,
        workspace: *mut u8,
        stream: Handle,
    ) -> c_int;
}

fn check_modelica(keys: &[i64], expected: &[usize], stream: &Stream) -> io::Result<()> {
    let input = Device::new(keys.len())?;
    let output = Device::new(keys.len())?;
    let workspace = Device::new(unsafe { rumoca_radix_reference_workspace() })?;
    input.upload(keys)?;
    check(
        unsafe {
            rumoca_radix_reference_enqueue(
                input.ptr(),
                output.ptr(),
                workspace.ptr(),
                stream.handle(),
            )
        },
        "Modelica permutation",
    )?;
    stream.synchronize()?;
    let mut order = vec![0; keys.len()];
    output.download(&mut order)?;
    let expected = expected.iter().map(|index| (*index + 1) as i64);
    if order.into_iter().ne(expected) {
        return Err(io::Error::other("Modelica stable permutation differs"));
    }
    Ok(())
}

fn replay_graph(
    sort: Sort,
    buffers: &mut Buffers,
    stream: &Stream,
    dot: Option<&CString>,
) -> io::Result<()> {
    let mut bytes = 0;
    check(
        unsafe { sort(ptr::null_mut(), &mut bytes, buffers, stream.handle()) },
        "sort workspace query",
    )?;
    let workspace = Device::<u8>::new(bytes)?;
    stream.replay(dot, |stream| {
        check(
            unsafe { sort(workspace.ptr().cast(), &mut bytes, buffers, stream) },
            "capture radix sort",
        )
    })
}

fn check_sort(
    keys: &[i64],
    payload: &[u32],
    order: &[usize],
    sort: Sort,
    stream: &Stream,
    dot: Option<&CString>,
) -> io::Result<()> {
    let key_buffers = [Device::new(keys.len())?, Device::new(keys.len())?];
    let value_buffers = [Device::new(payload.len())?, Device::new(payload.len())?];
    key_buffers[0].upload(keys)?;
    value_buffers[0].upload(payload)?;
    let mut buffers = Buffers {
        keys: [key_buffers[0].ptr(), key_buffers[1].ptr()],
        payloads: [value_buffers[0].ptr().cast(), value_buffers[1].ptr().cast()],
        count: u32::try_from(keys.len()).map_err(io::Error::other)?,
        selector: 0,
    };
    replay_graph(sort, &mut buffers, stream, dot)?;
    let current = buffers.selector as usize;
    let mut sorted = vec![0; keys.len()];
    let mut values = vec![0; payload.len()];
    key_buffers[current].download(&mut sorted)?;
    value_buffers[current].download(&mut values)?;
    if order
        .iter()
        .enumerate()
        .any(|(row, &pos)| sorted[row] != keys[pos] || values[row] != payload[pos])
    {
        return Err(io::Error::other(
            "CUDA graph changed key order or record payload",
        ));
    }
    Ok(())
}

fn key_fixture(count: usize) -> Vec<i64> {
    let mut keys: Vec<_> = (0..count)
        .map(|i| {
            let group = ((i * 917) % 257) as i64 - 129;
            if i % 2 == 0 {
                group * 4_294_967_296 + (i % 3) as i64
            } else {
                group
            }
        })
        .collect();
    keys[0] = i64::MIN;
    keys[count - 1] = i64::MIN;
    keys[1] = i64::MAX;
    keys[count - 2] = i64::MAX;
    keys
}

fn main() -> io::Result<()> {
    let dot = dot_path()?;
    let reference_count = unsafe { rumoca_radix_reference_count() };
    assert!(reference_count >= 4);
    let stream = Stream::new()?;
    for count in [reference_count, 65_539] {
        let keys = key_fixture(count);
        let mut order: Vec<_> = (0..count).collect();
        order.sort_by_key(|&i| keys[i]);
        if count == reference_count {
            check_modelica(&keys, &order, &stream)?;
        }
        let indices: Vec<_> = (0..count as u32).collect();
        let words: Vec<_> = indices.iter().map(|i| 0x7f80_0000 + i).collect();
        check_sort(
            &keys,
            &indices,
            &order,
            rumoca_sort_indices,
            &stream,
            dot.as_ref().filter(|_| count > reference_count),
        )?;
        check_sort(&keys, &words, &order, rumoca_sort_values, &stream, None)?;
        println!("Matched {count} stable signed keys with both payload types");
    }
    Ok(())
}
