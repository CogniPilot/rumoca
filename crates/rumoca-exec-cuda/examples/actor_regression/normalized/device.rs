// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Use two trusted fit.cubins built by `cargo xtask verify cuda-action-targets`
//! with `--stage regression` and matching Modelica operators. The reference
//! only needs the original saved-slope and input replay entries.
//! Run with both environment variables set using
//! `cargo test -p rumoca-exec-cuda --example g1_adjoint normalized_kernels_match_original_bits -- --ignored`.

use super::{A, BLOCK, Pool, Ptr, Result, U, channel_chains};
use crate::g1_sensitivity::cycle::verify_layout;
use rumoca_exec_cuda::{CUmodule, CUstream, CudaDriver};
use std::{env, path::Path};

const STATE: usize = 24;

fn load(driver: &CudaDriver, variable: &str) -> Result<CUmodule> {
    let path =
        env::var_os(variable).ok_or_else(|| format!("set {variable} to a trusted fit.cubin"))?;
    let module = driver.load_cubin(Path::new(&path))?;
    verify_layout(driver, module, "rmc_policy_layout", &[7, 2, STATE])?;
    Ok(module)
}

// Include cancellation, negative zero and large finite mixed-sign channels.
fn bits(index: u32, salt: u32) -> u16 {
    let a = index.wrapping_mul(0xbad48515).wrapping_add(salt);
    let word = (a ^ (a >> 19)).wrapping_mul(0x81d38eb3);
    let b = (word ^ (word >> 11)) as u16;
    (b & 0x807f) | ((122 + ((b >> 8) & 7)) << 7)
}

fn sample(row: u32, col: u32, width: u32) -> u16 {
    let bias = bits(col, 95);
    let value = bits(row * width + col, 15);
    match row % 37 {
        0 => bias ^ 0x8000,
        1 => 0,
        2 => 0x8000,
        3 => [0x3f80, 0xbf80, 0x3f81, 0xbf81][col as usize % 4],
        4 => [0x4d7f, 0xcd7f][col as usize % 2],
        _ => value,
    }
}

fn bf16(data: impl Iterator<Item = u16>) -> Vec<u8> {
    data.flat_map(u16::to_le_bytes).collect()
}

struct Kernels<'a> {
    driver: &'a CudaDriver,
    module: CUmodule,
    state: Ptr,
}
impl Kernels<'_> {
    fn launch(&self, name: &'static str, blocks: u32, data: &[Ptr], shape: &[u32]) -> Result<()> {
        let mut args: Vec<_> = data
            .iter()
            .copied()
            .map(A)
            .chain(shape.iter().copied().map(U))
            .collect();
        if name != "fit_pick" {
            args.push(A(self.state));
        }
        let f = self.driver.get_function(self.module, name)?;
        // SAFETY: fit kernels take device addresses, shape words, then status.
        // Their checked buffers and loaded module live through synchronization.
        unsafe {
            self.driver.enqueue_arguments(
                f,
                [blocks, 1, 1],
                [BLOCK, 1, 1],
                CUstream::null(),
                &args,
                name,
            )?;
        }
        self.driver.synchronize()?;
        Ok(())
    }
}

type Snapshot = Vec<(&'static str, Vec<u8>)>;

fn run(
    driver: &CudaDriver,
    module: CUmodule,
    rows: u32,
    width: u32,
    products: bool,
    sentinel: u8,
) -> Result<Snapshot> {
    let n = width * rows;
    let stride = width + 11;
    let chains =
        channel_chains(rows, width, rows.div_ceil(32).min(128)).ok_or("unsupported chain shape")?;
    let mut pool = Pool::new(driver, rows as usize);
    let mut input = |data: Vec<u8>| -> Result<Ptr> {
        let p = pool.bytes(data.len())?;
        driver.copy_bytes_h2d(p, &data)?;
        Ok(p)
    };
    let state = input(vec![0; STATE])?;
    let product = input(bf16((0..n).map(|i| sample(i / width, i % width, width))))?;
    let seed = input(bf16((0..stride * rows).map(|i| bits(i, 41))))?;
    let bias = input(
        (0..3 * width)
            .flat_map(|i| (u32::from(bits(i, 95)) << 16).to_le_bytes())
            .collect(),
    )?;
    let ids = input(
        (0..rows)
            .flat_map(|i| ((i * 193 + 7) % rows).to_le_bytes())
            .collect(),
    )?;
    let mut output = |size: u32| input(vec![sentinel; size as usize]);
    let (pick, next, slope, z, stats) = (
        output(2 * n)?,
        output(2 * n)?,
        output(4 * n)?,
        output(4 * n)?,
        output(12 * rows)?,
    );
    let (packed, partial, replay) = (output(2 * n)?, output(12 * width * chains)?, output(2 * n)?);
    let k = Kernels {
        driver,
        module,
        state,
    };
    k.launch(
        "fit_pick",
        n.div_ceil(BLOCK),
        &[product, ids, pick],
        &[rows, width],
    )?;
    let forward = [product, bias, next, slope, z, stats];
    k.launch("fit_hidden", rows, &forward, &[width])?;
    let shape = [rows, width, stride];
    let (fresh, saved) = if products {
        let (fresh, saved) = (output(2 * n)?, output(12 * rows)?);
        let record = [product, bias, fresh, product, saved, 0];
        k.launch("fit_hidden_record", rows, &record, &[1, width])?;
        let pull = [seed, product, saved, bias, packed, partial];
        k.launch("fit_hidden_product_chains", chains, &pull, &shape)?;
        (fresh, saved)
    } else {
        let pull = [seed, slope, z, stats, bias, packed, partial];
        k.launch("fit_hidden_chains", chains, &pull, &shape)?;
        (next, stats)
    };
    let input_pull = [seed, product, stats, bias, replay, 0];
    k.launch("fit_hidden_replay", rows, &input_pull, &[1, width, stride])?;
    let mut status = [0; STATE];
    driver.copy_bytes_d2h(&mut status, state)?;
    assert_eq!(status, [0; STATE], "fit status at {rows}x{width}");
    let mut out = vec![("status", status.to_vec())];
    for (name, p, size) in [
        ("pick", pick, 2 * n),
        ("forward", next, 2 * n),
        ("slope", slope, 4 * n),
        ("z", z, 4 * n),
        ("moments", stats, 12 * rows),
        ("record", fresh, 2 * n),
        ("saved", saved, 12 * rows),
        ("packed", packed, 2 * n),
        ("partials", partial, 12 * width * chains),
        ("replay", replay, 2 * n),
    ] {
        let mut data = vec![0; size as usize];
        driver.copy_bytes_d2h(&mut data, p)?;
        out.push((name, data));
    }
    Ok(out)
}

#[test]
#[ignore = "requires CUDA and RUMOCA_FIT_REFERENCE and RUMOCA_FIT_CANDIDATE cubins"]
fn normalized_kernels_match_original_bits() -> Result<()> {
    let driver = CudaDriver::new()?;
    driver.in_context(|| {
        let reference = load(&driver, "RUMOCA_FIT_REFERENCE")?;
        let candidate = load(&driver, "RUMOCA_FIT_CANDIDATE")?;
        if !driver.has_function(candidate, "fit_hidden_product_chains")? {
            return Err("candidate module lacks normalized product replay".into());
        }
        let widths = [
            1, 17, 127, 128, 129, 255, 256, 257, 511, 512, 513, 786, 918, 957, 1023, 1024, 1025,
            2047, 2048,
        ];
        let boundary = [(24, 128), (24, 256), (4096, 128), (4096, 256)];
        let mut bytes = 0;
        for (rows, width) in widths.into_iter().map(|w| (517, w)).chain(boundary) {
            bytes += compare(&driver, reference, candidate, rows, width)?;
        }
        println!(
            "{} shapes, {bytes} exact bytes",
            widths.len() + boundary.len()
        );
        Ok(())
    })
}

fn compare(
    driver: &CudaDriver,
    reference: CUmodule,
    candidate: CUmodule,
    rows: u32,
    width: u32,
) -> Result<usize> {
    let expected = run(driver, reference, rows, width, false, 0x55)?;
    for products in [false, true] {
        // Opposite poison bytes catch incomplete writes even when both paths
        // would otherwise happen to read identical device memory.
        let actual = run(driver, candidate, rows, width, products, 0xaa)?;
        assert_eq!(expected.len(), actual.len());
        for ((name, want), (key, got)) in expected.iter().zip(actual) {
            assert_eq!(*name, key);
            assert_eq!(want.len(), got.len());
            let diff = want.iter().zip(got).position(|(&a, b)| a != b);
            assert_eq!(
                diff, None,
                "shape {rows}x{width} replay={products} {name}, first differing byte"
            );
        }
    }
    Ok(2 * expected.iter().map(|(_, v)| v.len()).sum::<usize>())
}
