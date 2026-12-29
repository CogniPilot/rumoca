//! Time single-operation maps, sums and square products independently.
//! Allocations, input generation and verification are outside the timed loop.
use super::{Sample, sample};
use std::{
    hint::black_box,
    ops::{Add, AddAssign, Mul},
};

trait Scalar:
    Default + Copy + PartialEq + From<u16> + Add<Output = Self> + AddAssign + Mul<Output = Self>
{
    const BITS: u32;
}
impl Scalar for f32 {
    const BITS: u32 = 32;
}
impl Scalar for f64 {
    const BITS: u32 = 64;
}

fn elementwise<T: Scalar>(name: &str, input: &[T], op: impl Fn(T) -> T) -> Sample {
    let mut output = vec![T::default(); input.len()];
    let mut result = sample(name, size_of_val(input), 1, input.len(), || {
        for (x, y) in black_box(input).iter().zip(&mut output) {
            *y = op(*x);
        }
        black_box(&output);
    });
    result.precision = T::BITS;
    result
}

fn chain(mut x: f32, a: f32, b: f32, depth: usize) -> f32 {
    for _ in 0..depth {
        x = a * x + b;
    }
    x
}

/// The typed Rust target emits the binary64 owner only. Time a genuine
/// binary32 affine map with the experiment's coefficients and input sequence.
pub(super) fn arithmetic32(n: usize, depth: usize) -> Sample {
    use super::super::identification::map;
    let xs: Vec<f32> = map::inputs(n).into_iter().map(|x| x as f32).collect();
    let mut row = elementwise("map", &xs, |x| {
        chain(x, map::SCALE as f32, map::OFFSET as f32, depth)
    });
    row.depth = depth;
    row
}

fn ordered<T: Scalar>(input: &[T]) -> T {
    input.iter().copied().fold(T::default(), T::add)
}

/// A separate implementation for explicitly reassociable reductions only.
/// Each lane has a fixed order, followed by a fixed binary tree.
fn tree<T: Scalar>(input: &[T]) -> T {
    let (chunks, tail) = input.as_chunks::<8>();
    let mut lanes = [T::default(); 8];
    for chunk in chunks {
        for (y, x) in lanes.iter_mut().zip(chunk) {
            *y += *x;
        }
    }
    for width in [4, 2, 1] {
        for index in 0..width {
            lanes[index] += lanes[index + width];
        }
    }
    lanes[0] + ordered(tail)
}

fn reduction<T: Scalar>(name: &str, input: &[T], op: impl Fn(&[T]) -> T) -> Sample {
    let mut result = sample(name, size_of_val(input), 1, input.len(), || {
        black_box(op(black_box(input)));
    });
    result.precision = T::BITS;
    result
}

// Measure both outcomes of a runtime guard with an integer equality in
// one arm. Retain the slower measured arm without assuming a branch ratio.
fn guarded_integer_equal<T: Scalar>(n: usize) -> Sample {
    let arm = |taken: bool| {
        let flag = T::from(u16::from(taken));
        let inputs: Vec<_> = (0..n)
            .map(|i| (flag, (i % 5) as i64, T::from((i % 2) as u16)))
            .collect();
        let mut output = vec![T::default(); n];
        let literal = black_box(1i64);
        let mut row = sample(
            "guarded_integer_equal",
            size_of_val(inputs.as_slice()),
            1,
            n,
            || {
                for (&(guard, value, fallback), result) in
                    black_box(inputs.as_slice()).iter().zip(&mut output)
                {
                    *result = if guard == T::default() {
                        fallback
                    } else {
                        T::from(u16::from(value == literal))
                    };
                }
                black_box(&output);
            },
        );
        row.precision = T::BITS;
        row
    };
    let mut high = arm(true);
    let low = arm(false);
    high.ns = high.ns.max(low.ns);
    high.p95_ns = high.p95_ns.max(low.p95_ns);
    high.windows = high.windows.min(low.windows);
    high
}

// Monomorphize the intrinsic operations at both IEEE widths. A function-pointer
// call per scalar would measure dispatch and block vectorization of the maps.
macro_rules! maps {
    ($rows:expr, $width:ty, $size:expr) => {{
        let inputs: Vec<$width> = (0..$size).map(|i| (1 + i % 251) as $width / 256.).collect();
        let xs = inputs.as_slice();
        let mid = black_box(0.5 as $width);
        let mask: Vec<$width> = inputs
            .iter()
            .map(|&x| if x < mid { 1. } else { 0. })
            .collect();
        let a = black_box(0.9999 as $width);
        let b = black_box(0.0002 as $width);
        $rows.extend([
            elementwise("add", xs, |x| x + b),
            elementwise("min", xs, |x| x.min(mid)),
            elementwise("max", xs, |x| x.max(mid)),
            elementwise("abs", xs, <$width>::abs),
            elementwise("compare", xs, |x| if x < mid { 1. } else { 0. }),
            guarded_integer_equal::<$width>($size),
            elementwise("not", &mask, |x| if x == 0. { 1. } else { 0. }),
            elementwise("select", &mask, |x| if x != 0. { a } else { b }),
            elementwise("multiply", xs, |x| x * a),
            elementwise("divide", xs, |x| x / a),
            elementwise("sqrt", xs, <$width>::sqrt),
            elementwise("sin", xs, <$width>::sin),
            elementwise("exp", xs, <$width>::exp),
            elementwise("fma", xs, |x| x.mul_add(a, b)),
            reduction("sum", xs, ordered),
            reduction("reduce", xs, tree),
        ]);
    }};
}

fn multiply<T: Scalar>(a: &[T], b: &[T], c: &mut [T], n: usize, tile: usize) {
    c.fill(T::default());
    let width = if tile == 0 { n } else { tile };
    for (aa, cc) in a.chunks_exact(n * width).zip(c.chunks_exact_mut(n * width)) {
        for start in (0..n).step_by(width) {
            for (k, bb) in b.chunks_exact(n * width).enumerate() {
                for (left, row) in aa.chunks_exact(n).zip(cc.chunks_exact_mut(n)) {
                    let dst = &mut row[start..start + width];
                    let block = &left[k * width..(k + 1) * width];
                    for (x, r) in block.iter().zip(bb.chunks_exact(n)) {
                        for (y, right) in dst.iter_mut().zip(&r[start..start + width]) {
                            *y += *x * *right;
                        }
                    }
                }
            }
        }
    }
}

fn matrix<T: Scalar>(n: usize, tile: usize) -> Sample {
    // Dyadic, bounded integer inputs make the product exact at both widths.
    let a: Vec<T> = (0..n * n)
        .map(|i| T::from(((i * 31 + 7) % 11) as u16))
        .collect();
    let b: Vec<T> = (0..n * n)
        .map(|i| T::from(((i * 7 + 3) % 17) as u16))
        .collect();
    let mut c = vec![T::default(); n * n];
    let mut row = sample("matmul", 3 * size_of_val(&a[..]), 1, n * n * n, || {
        multiply(black_box(&a), black_box(&b), &mut c, n, tile);
        black_box(&c);
    });
    row.side = n;
    row.tile = tile;
    row.precision = T::BITS;
    row
}

pub(super) fn append(rows: &mut Vec<Sample>) {
    for n in [1, 4, 16, 64, 256, 4096, 65536] {
        maps!(rows, f32, n);
        maps!(rows, f64, n);
    }
    for n in [2, 4, 8, 16, 32, 64, 128] {
        for tile in [0, 8, 16].into_iter().filter(|&tile| tile < n) {
            rows.push(matrix::<f32>(n, tile));
            rows.push(matrix::<f64>(n, tile));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn binary32_map_matches_the_generated_probe_on_dyadic_inputs() {
        for depth in [1, 8, 32, 128] {
            for i in 0..256 {
                let x = f64::from(i) / 256.;
                let reference =
                    super::super::super::identification::probe(x, 0.5, 0.25, depth as f64).unwrap();
                assert_eq!(chain(x as f32, 0.5, 0.25, depth), reference as f32);
            }
        }
    }

    #[test]
    fn fixed_order_is_distinct_from_a_reassociated_sum() {
        let cancellation = [1e16, 1., -1e16, 0., 0., 0., 0., 0., 2.];
        assert_eq!(ordered(&cancellation), 2.);
        assert_eq!(tree(&cancellation), 3.);
        let exact: Vec<f32> = (1..=129).map(|i| (i % 251) as f32 / 256.).collect();
        for n in 1..=exact.len() {
            assert_eq!(ordered(&exact[..n]), tree(&exact[..n]));
        }
    }

    #[test]
    fn blocked_and_plain_products_preserve_every_dot_product() {
        let n = 32;
        let a: Vec<_> = (0..n * n).map(|i| (i % 37) as f32).collect();
        let b: Vec<_> = (0..n * n).map(|i| (i % 29) as f32).collect();
        let mut c = vec![0.; n * n];
        for tile in [0, 8, 16] {
            multiply(&a, &b, &mut c, n, tile);
            for i in 0..n {
                for j in 0..n {
                    let dot: f32 = (0..n).map(|k| a[i * n + k] * b[k * n + j]).sum();
                    assert_eq!(c[i * n + j], dot);
                }
            }
        }
    }

    #[test]
    fn windows_keep_median_and_tail_in_units_of_one_mac() {
        let row = matrix::<f64>(8, 0);
        assert_eq!((row.precision, row.side, row.tile), (64, 8, 0));
        assert_eq!(row.bytes, 3 * 8 * 8 * 8);
        assert_eq!(row.accesses, 8 * 8 * 8);
        assert!(row.ns > 0. && row.p95_ns >= row.ns && row.windows > 0);
    }
}
