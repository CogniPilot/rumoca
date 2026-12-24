// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{expect, upload};
use crate::standalone_cuda_check::{Device, Handle, Stream, check};
use std::{io, ptr};

unsafe extern "C" {
    fn rumoca_fill_i32(output: *mut i32, value: i32, count: usize, stream: Handle) -> i32;
    fn rumoca_fill_i64(output: *mut i64, value: i64, count: usize, stream: Handle) -> i32;
    fn rumoca_scan_i32(
        temp: Handle,
        bytes: *mut usize,
        input: *const i32,
        output: *mut i32,
        count: i32,
        input_stride: i32,
        output_stride: i32,
        inclusive: i32,
        stream: Handle,
    ) -> i32;
}

pub(super) fn check_replay(stream: &Stream) -> io::Result<()> {
    check_fills(stream)?;
    for count in [17, 32_781] {
        for inclusive in [false, true] {
            check_strided(count, inclusive, stream)?;
        }
    }
    println!(
        "Matched aligned 32-bit and 64-bit fills and strided inclusive and exclusive Integer scans"
    );
    Ok(())
}

fn check_fills(stream: &Stream) -> io::Result<()> {
    let count = 1025;
    let value32 = i32::MIN + 3;
    let value64 = i64::MIN + 5;
    let words = upload(&vec![0_i32; count + 2])?;
    let wide = upload(&vec![0_i64; count + 2])?;
    stream.replay(None, |stream| {
        // SAFETY: The allocations include both guard elements and outlive the CUDA graph.
        unsafe {
            check(
                rumoca_fill_i32(words.ptr().wrapping_add(1), value32, count, stream),
                "capture Integer32 fill",
            )?;
            check(
                rumoca_fill_i64(wide.ptr().wrapping_add(1), value64, count, stream),
                "capture Integer64 fill",
            )
        }
    })?;
    let mut expected32 = vec![value32; count + 2];
    let mut expected64 = vec![value64; count + 2];
    expected32[0] = 0;
    expected32[count + 1] = 0;
    expected64[0] = 0;
    expected64[count + 1] = 0;
    expect(&words, &expected32, "Integer32 fill and guards")?;
    expect(&wide, &expected64, "Integer64 fill and guards")
}

fn check_strided(count: i32, inclusive: bool, stream: &Stream) -> io::Result<()> {
    const IN_STRIDE: i32 = 4;
    const OUT_STRIDE: i32 = 3;
    const UNTOUCHED: i32 = -876;
    let input: Vec<_> = (0..count * IN_STRIDE).map(|index| index % 17 - 8).collect();
    let initial = vec![UNTOUCHED; (count * OUT_STRIDE) as usize];
    let source = upload(&input)?;
    let target = upload(&initial)?;
    let mut bytes = 0;
    let scan = |workspace, bytes: &mut usize, component: usize, stream| {
        // SAFETY: Each projected component fits the corresponding strided allocation.
        unsafe {
            rumoca_scan_i32(
                workspace,
                bytes,
                source.ptr().wrapping_add(component),
                target.ptr().wrapping_add(component),
                count,
                IN_STRIDE,
                OUT_STRIDE,
                i32::from(inclusive),
                stream,
            )
        }
    };
    check(
        scan(ptr::null_mut(), &mut bytes, 0, stream.handle()),
        "query strided scan workspace",
    )?;
    let workspace = Device::<u8>::new(bytes)?;
    stream.replay(None, |stream| {
        for component in 0..2 {
            check(
                scan(workspace.ptr().cast(), &mut bytes, component, stream),
                "capture strided Integer scan",
            )?;
        }
        Ok(())
    })?;
    let mut expected = initial;
    let mut sums = [0; 2];
    for (source, target) in input
        .chunks_exact(IN_STRIDE as usize)
        .zip(expected.chunks_exact_mut(OUT_STRIDE as usize))
    {
        for (component, sum) in sums.iter_mut().enumerate() {
            let before = *sum;
            *sum += source[component];
            target[component] = if inclusive { *sum } else { before };
        }
    }
    expect(&target, &expected, "strided scan and untouched component")
}
