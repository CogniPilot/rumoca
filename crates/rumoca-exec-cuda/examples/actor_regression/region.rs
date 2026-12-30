// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Restrict an input cotangent to whole rows of the transposed weight matrix.
//! Keep K unchanged, enforce a single FP32 reduction and check both widths
//! against the default full product before recording a reusable choice.

use super::{
    Ptr, Result,
    blas::{Blas, Matrix, Storage, geometry::Geometry},
    graph::Plan,
    lt::{Api, Choice, Options},
};
use rumoca_exec_cuda::{
    CUstream, CudaDriver, CudaGraph, CudaGraphSection,
    CudaKernelArgument::{Address as A, Unsigned as U},
};
use std::{ops::Range, path::Path, time::Duration};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct SliceId {
    pub version: usize,
    pub width: u32,
    pub config: [u32; 9],
}

impl SliceId {
    pub(crate) fn validate(self, full: u32, live: Range<u32>) -> Result<Self> {
        let widths = windows(full, live)?;
        if !widths.iter().any(|w| w.width == self.width)
            || !Api::supported(self.version)
            || self.config[2] > 1
            || self.config[3] != 0
            || self.config[7..].iter().any(|&v| v > u16::MAX.into())
        {
            return Err("invalid input slice plan".into());
        }
        Ok(self)
    }
}

pub(crate) struct Search {
    api: Api,
    fixed: Option<SliceId>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Window {
    first: u32,
    width: u32,
}

fn windows(full: u32, live: Range<u32>) -> Result<Vec<Window>> {
    if live.is_empty() || live.end > full {
        return Err("empty or out-of-bounds input cotangent".into());
    }
    // Preserve the packed BF16 row alignment up to 16 bytes. Try the
    // shortest covering tile and the suffix ending at the last input.
    let quantum = 2 << full.trailing_zeros().min(3);
    let mut windows = Vec::new();
    for length in [live.end - live.start, full - live.start] {
        let width = full - (full - length) / quantum * quantum;
        let first = live.start.min(full - width);
        let window = Window { first, width };
        if width < full && !windows.contains(&window) {
            windows.push(window);
        }
    }
    Ok(windows)
}

impl Window {
    fn product(self, full: [Matrix; 3]) -> Result<[Matrix; 3]> {
        let [x, w, y] = full;
        let shape = Geometry::check(full)?;
        if shape.transpose_a
            || !shape.transpose_b
            || !shape.k.is_multiple_of(2)
            || full.iter().any(|m| m.storage != Storage::Bfloat)
            || self.width == 0
            || self.width >= shape.n
            || self.first > shape.n - self.width
        {
            return Err("expected a BF16 input pullback with a proper column subset".into());
        }
        let data = w.data + 2 * u64::from(self.first) * u64::from(w.cols);
        let weights = Matrix::new(data, self.width, w.cols).transpose();
        let out = Matrix::new(y.data, y.rows, self.width);
        let short = [x, weights, out];
        Geometry::check(short)?;
        Ok(short)
    }
}

// Compare all algorithm fields except output tile and pipeline stages.
// Both descriptors must independently admit the very same explicit choice.
fn compatible(base: [u32; 9], candidate: [u32; 9]) -> bool {
    base[2] <= 1
        && base[3] == 0
        && base
            .into_iter()
            .zip(candidate)
            .enumerate()
            .all(|(i, (a, b))| matches!(i, 1 | 6) || a == b)
}

pub(crate) struct Bound<'a> {
    pub id: SliceId,
    pub input_bar: Ptr,
    ordinal: usize,
    product: [Matrix; 3],
    options: Options<'a>,
    choice: Choice,
}

impl Bound<'_> {
    pub(crate) fn capture<'d>(self, p: &Plan<'d>, blas: &Blas) -> Result<CudaGraph<'d>> {
        p.capture_with(blas, |ordinal, stream| {
            if ordinal != self.ordinal {
                return Ok(false);
            }
            // SAFETY: this is a strict submatrix of the original product.
            // The learner owns its inputs, outputs and serial workspace
            // through the last replay. Search retains the library.
            unsafe {
                self.options
                    .launch(stream, self.product, self.choice, blas.scratch)?;
            }
            Ok(true)
        })
    }
}

impl Search {
    pub(crate) fn request(
        path: &Path,
        fixed: Option<SliceId>,
        enabled: bool,
        rows: u32,
        inputs: u32,
    ) -> Result<Option<Self>> {
        if fixed.is_none() && !enabled {
            return Ok(None);
        }
        // Reuse the product slab for a scratch copy of the input matrix.
        // A smaller batch cannot guarantee enough space without a new allocation.
        if rows < inputs {
            if fixed.is_some() {
                return Err("input slice plan exceeds the batch workspace".into());
            }
            eprintln!(
                "Using the full input pullback at {rows} worlds (verification needs {inputs} rows)"
            );
            return Ok(None);
        }
        // Resolve Lt through the same trusted cuBLAS library and its dependencies.
        let api = Api::open(path).map_err(|e| {
            format!(
                "checked input slice requires cuBLASLt through {} ({e})",
                path.display()
            )
        })?;
        if fixed.is_some_and(|id| id.version != api.version) {
            return Err("input slice plan requires the recorded cuBLASLt version".into());
        }
        Ok(Some(Self { api, fixed }))
    }

    /// Called immediately after emitting the complete input product, while
    /// all pass buffers are fresh. The temporary holds either a synthetic
    /// weight matrix during planning or the restored output stride at runtime.
    pub(super) fn bind(
        &self,
        p: &mut Plan<'_>,
        blas: &Blas,
        temporary: Ptr,
        live: Range<u32>,
    ) -> Result<Bound<'_>> {
        let &(full, 1) = p.products().last().ok_or("missing input product")? else {
            return Err("grouped pullback cannot be restricted".into());
        };
        let [x, w, y] = full;
        let test = [
            x,
            Matrix {
                data: temporary,
                ..w
            },
            y,
        ];
        if Geometry::check(test)? != Geometry::check(full)? {
            return Err("probe workspace changed GEMM alignment".into());
        }
        let ranges = windows(y.cols, live)?;
        ranges
            .first()
            .ok_or("no narrower aligned input window")?
            .product(test)?;
        let (window, choice) = self.select(p.driver, blas, test, &ranges)?;
        let product = window.product(full)?;
        let options = Options::new(&self.api, product)?;
        let width = window.width;
        // fit_slice right-aligns each packed row. Move the consumer's
        // origin so every live column keeps its original stride and index.
        let header = y.cols - width;
        let count = y
            .rows
            .checked_mul(width)
            .ok_or("input slice count overflow")?;
        p.map(
            "fit_slice",
            count,
            vec![A(y.data), A(temporary), U(count), U(width), U(header), U(0)],
        )?;
        Ok(Bound {
            id: SliceId {
                version: self.api.version,
                width,
                config: choice.config,
            },
            input_bar: temporary + 2 * u64::from(header - window.first),
            ordinal: p.products().len() - 1,
            product,
            options,
            choice,
        })
    }
}

fn generate(d: &CudaDriver, m: Matrix, seed: &mut u64, negative: bool) -> Result<()> {
    let k = m.cols as usize;
    let mut words = vec![[0u8; 2]; m.rows as usize * k];
    for (index, row) in words.chunks_exact_mut(k).enumerate() {
        for value in row.iter_mut() {
            *seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            let w = (*seed >> 32) as u16;
            *value = ((w & 0x807f) | ((119 + ((w >> 8) & 15)) << 7)).to_le_bytes();
        }
        // Challenge the FP32 summation order using half-cancelling row pairs
        // in the same matrix as ordinary rows spanning 16 exponent bins.
        if negative && index.is_multiple_of(2) {
            continue;
        }
        for i in 0..k / 2 {
            let v = u16::from_le_bytes(row[i]) ^ if negative { 0x8000 } else { 0 };
            row[i + k / 2] = v.to_le_bytes();
        }
    }
    d.copy_bytes_h2d(m.data, words.as_flattened())?;
    Ok(())
}

fn evaluate(
    d: &CudaDriver,
    b: &Blas,
    ms: [Matrix; 3],
    alg: Option<(&Options<'_>, Choice)>,
) -> Result<(Duration, Vec<u8>)> {
    Geometry::check(ms)?;
    // SAFETY: the caller provided independent matrices in fresh workspaces.
    // One graph owns the handle and the workspace until all samples complete.
    let graph = unsafe {
        d.build_graph_with_capture(&[CudaGraphSection::Capture], |_, s| match alg {
            None => {
                b.bind(s)?;
                b.grouped(ms, 1)
            }
            Some((opt, choice)) => opt.launch(s, ms, choice, b.scratch),
        })?
    };
    let mut timer = d.graph_timer()?;
    let mut samples = [Duration::ZERO; 5];
    for t in &mut samples {
        // SAFETY: the context and graph are live, with no concurrent work.
        *t = unsafe { timer.measure(&graph, CUstream::null())? };
    }
    samples.sort_unstable();
    let mut output = vec![0u8; 2 * ms[2].rows as usize * ms[2].cols as usize];
    d.copy_bytes_d2h(&mut output, ms[2].data)?;
    Ok((samples[2], output))
}

fn equal(full: &[u8], regional: &[u8], width: u32, start: u32, columns: u32) -> bool {
    let count = 2 * columns as usize;
    let row = 2 * width as usize;
    let first = 2 * start as usize;
    count > 0
        && row > 0
        && first + count <= row
        && full.len().is_multiple_of(row)
        && full.len() / row * count == regional.len()
        && full
            .chunks_exact(row)
            .zip(regional.chunks_exact(count))
            .all(|(a, b)| &a[first..first + count] == b)
}

impl Search {
    fn candidates(
        &self,
        full: [Matrix; 3],
        regions: &[Window],
        base: Choice,
    ) -> Result<Vec<(Window, Choice)>> {
        let mut trials = Vec::new();
        for &window in regions {
            if self.fixed.is_some_and(|id| id.width != window.width) {
                continue;
            }
            let options = Options::new(&self.api, window.product(full)?)?;
            let eligible = options
                .query(false)?
                .into_iter()
                .filter(|c| self.fixed.is_none_or(|id| id.config == c.config))
                .filter(|c| c.split() == 1 && compatible(base.config, c.config));
            trials.extend(eligible.take(3).map(|c| (window, c)));
        }
        Ok(trials)
    }

    fn select(
        &self,
        d: &CudaDriver,
        b: &Blas,
        full: [Matrix; 3],
        regions: &[Window],
    ) -> Result<(Window, Choice)> {
        let [x, w, y] = full;
        let reference = Options::new(&self.api, full)?;
        let base = reference
            .query(false)?
            .first()
            .copied()
            .ok_or("no unsplit full-width input algorithm")?;
        let mut seed = 0x12000655ff113377;
        generate(d, x, &mut seed, true)?;
        generate(d, w, &mut seed, false)?;
        let (control, expected) = evaluate(d, b, full, None)?;
        let mut best = Duration::MAX;
        let mut result = None;
        for (window, choice) in self.candidates(full, regions, base)? {
            let region = window.product(full)?;
            let options = Options::new(&self.api, region)?;
            let Some(original) = reference.admit(choice.algo, false)? else {
                continue;
            };
            let (elapsed, output) = evaluate(d, b, region, Some((&options, choice)))?;
            if elapsed >= best || !equal(&expected, &output, y.cols, window.first, window.width) {
                continue;
            }
            let (_, checked) = evaluate(d, b, full, Some((&reference, original)))?;
            if checked != expected {
                continue;
            }
            best = elapsed;
            result = Some((window, choice));
        }
        let (window, choice) =
            result.ok_or("no checked input slice matches the full product and schedule")?;
        eprintln!(
            "Checked input pullback {}x{} to {} columns, full {control:?}, selected {best:?}, cuBLASLt {}, {} to {}, tile {}, {} waves, {} workspace bytes",
            y.rows,
            y.cols,
            window.width,
            self.api.version,
            base.label(),
            choice.label(),
            choice.tile(),
            choice.waves,
            choice.workspace
        );
        Ok((window, choice))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn small_batches_use_the_full_input_without_loading_lt() -> Result<()> {
        let missing = Path::new("/nonexistent/checked-cublas.so");
        let id = SliceId {
            width: 54,
            version: 130000,
            config: [23, 20, 1, 0, 0, 0, 15, 0, 0],
        };
        assert!(Search::request(missing, None, false, 4096, 786)?.is_none());
        assert!(Search::request(missing, None, true, 785, 786)?.is_none());
        assert!(Search::request(missing, Some(id), false, 785, 786).is_err());
        assert!(Search::request(missing, None, true, 786, 786).is_err());
        Ok(())
    }

    #[test]
    fn compare_complete_rows_including_last_lanes() {
        let full = (0u8..30).collect::<Vec<_>>();
        let part = [2, 3, 4, 5, 12, 13, 14, 15, 22, 23, 24, 25];
        assert!(equal(&full, &part, 5, 1, 2));
        assert!(!equal(&full, &part[..8], 5, 1, 2));
        assert!(!equal(&full, &part, 5, 4, 2));
        assert!(!equal(&full, &part, 5, 1, 0));
        let mut bad = part;
        bad[11] ^= 1;
        assert!(!equal(&full, &bad, 5, 1, 2));
    }

    #[test]
    fn changing_a_reduction_or_algorithm_is_illegal() {
        let base = [23, 20, 1, 0, 0, 0, 15, 0, 0];
        for i in 0..9 {
            let mut other = base;
            other[i] += 1;
            assert_eq!(compatible(base, other), matches!(i, 1 | 6));
        }
        let split = [23, 20, 2, 2, 0, 0, 15, 0, 0];
        assert!(!compatible(split, split));
    }

    #[test]
    fn aligned_windows_preserve_the_live_columns_and_the_reduction() -> Result<()> {
        let fork = windows(786, 680..731)?;
        assert_eq!(
            fork,
            [
                Window {
                    first: 680,
                    width: 54
                },
                Window {
                    first: 680,
                    width: 106
                }
            ]
        );
        for (n, live) in [(786, 680..731), (513, 0..31), (512, 103..503), (96, 31..67)] {
            for window in windows(n, live.clone())? {
                let Window { first, width } = window;
                let full = [
                    Matrix::new(256, 4, 2048),
                    Matrix::new(65536, n, 2048).transpose(),
                    Matrix::new(1 << 24, 4, n),
                ];
                let [_, w, c] = window.product(full)?;
                assert_eq!((w.rows, w.cols, c.cols), (width, 2048, width));
                assert_eq!(w.data, 65536 + 4096 * u64::from(first));
                assert!(first <= live.start && live.end <= first + width);
                let mut mapped = vec![u32::MAX; 4 * n as usize];
                for i in 0..4 * width {
                    mapped[(i + (1 + i / width) * (n - width)) as usize] = i;
                }
                for i in 0..4 {
                    for j in live.clone() {
                        let k = i * n + (n - width - first) + j;
                        assert_eq!(mapped[k as usize], i * width + j - first);
                    }
                }
            }
        }
        assert!(windows(2, 1..1).is_err());
        assert!(windows(2, 1..3).is_err());
        assert!(windows(2, 0..2)?.is_empty());
        Ok(())
    }
}
