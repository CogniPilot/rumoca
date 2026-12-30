// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Model the two CTA reductions in normalized_ports.cuh.jinja. Keep ordered
//! expression trees, including signs of zero via each explicit padding add.

use std::ops::Add;
#[derive(Clone, Debug, PartialEq)]
enum Expr {
    Zero,
    Input(usize),
    Pair(Box<Self>, Box<Self>),
}
impl Add for Expr {
    type Output = Self;
    fn add(self, rhs: Self) -> Self {
        match (self, rhs) {
            (Expr::Zero, Expr::Zero) => Expr::Zero,
            (l, r) => Expr::Pair(Box::new(l), Box::new(r)),
        }
    }
}
fn tree(mut values: Vec<Expr>) -> Expr {
    assert!(values.len().is_power_of_two());
    while values.len() > 1 {
        let split = values.len() / 2;
        values = values[..split]
            .iter()
            .cloned()
            .zip(values[split..].iter().cloned())
            .map(|(x, y)| x + y)
            .collect();
    }
    values.pop().unwrap()
}
fn original(width: usize) -> Expr {
    let warps: Vec<_> = (0..32)
        .map(|w| {
            tree(
                (0..32)
                    .map(|i| {
                        let t = i + 32 * w;
                        if t < width {
                            Expr::Zero + Expr::Input(t)
                        } else {
                            Expr::Zero
                        }
                    })
                    .collect(),
            )
        })
        .collect();
    tree(warps)
}

fn pair(lane: usize, warp: usize) -> Expr {
    let col = |k: usize| ((lane & 16) << 1) + (lane & 15) + (k >> 1) * 64 + (k & 1) * 16;
    (Expr::Zero + Expr::Input(col(2 * warp))) + (Expr::Zero + Expr::Input(col(2 * warp + 1)))
}
fn half(width: usize, base: usize) -> Expr {
    let count = width / 32;
    let groups = (0..count / 2).map(|g| {
        let mut partial = tree((base..base + 16).map(|l| pair(l, g)).collect());
        let mut d = 16;
        while d >= count {
            partial = partial + Expr::Zero;
            d /= 2;
        }
        partial
    });
    tree(groups.collect())
}
#[test]
fn warp_fold_preserves_each_ordered_addition() {
    for width in [128, 256] {
        assert_eq!(original(width), half(width, 0) + half(width, 16));
    }
}
#[test]
fn warp_fold_owns_each_row_or_chain_once() {
    for chains in [1, 2, 4, 8, 16, 509, 1024, 4096] {
        let mut seen = vec![0; chains];
        for chain in (0..chains).flat_map(|block| (0..8).map(move |warp| block * 8 + warp)) {
            if let Some(v) = seen.get_mut(chain) {
                *v += 1;
            }
        }
        assert!(seen.iter().all(|&n| n == 1));
    }
}
fn gather(width: usize, rows: usize) {
    let mut seen = vec![0; rows * width];
    for block in 0..((width * rows).div_ceil(256)) {
        if block >= rows {
            continue;
        }
        for t in 0..256 {
            for j in (t..width).step_by(256) {
                let id = block * width + j;
                assert_eq!((block, j), (id / width, id % width));
                seen[id] += 1;
            }
        }
    }
    assert!(seen.iter().all(|&n| n == 1));
}

#[test]
fn gather_owns_each_outgoing_element_once() {
    for width in [256, 257, 786, 918, 957, 1024, 2048] {
        for rows in [1, 3, 15, 128, 513] {
            gather(width, rows)
        }
    }
}

fn shuffle_pair(mut lanes: Vec<[Expr; 2]>) -> [Expr; 2] {
    assert_eq!(lanes.len(), 32);
    for distance in [16, 8, 4, 2, 1] {
        let (left, right) = lanes.split_at_mut(distance);
        for (a, b) in left.iter_mut().zip(right) {
            *a = std::array::from_fn(|field| a[field].clone() + b[field].clone());
        }
    }
    lanes.swap_remove(0)
}

#[test]
fn paired_warp_reduction_keeps_each_tree_and_outer_zero_padding() {
    for warps in 1..=32 {
        let threads = 32 * warps;
        let lanes: Vec<_> = (0..threads)
            .map(|i| [Expr::Input(i), Expr::Input(threads + i)])
            .collect();
        let mut partials: Vec<_> = lanes
            .chunks_exact(32)
            .map(|warp| shuffle_pair(warp.to_vec()))
            .collect();
        partials.resize(32, [Expr::Zero, Expr::Zero]);
        let joined = shuffle_pair(partials);
        for (field, value) in joined.into_iter().enumerate() {
            let mut first: Vec<_> = lanes
                .chunks_exact(32)
                .map(|warp| tree(warp.iter().map(|pair| pair[field].clone()).collect()))
                .collect();
            first.resize(32, Expr::Zero);
            assert_eq!(value, tree(first));
        }
    }
}

#[test]
fn static_columns_keep_exact_thread_order_with_partial_width_fallback() {
    for width in [
        1usize, 17, 127, 128, 129, 255, 256, 257, 511, 512, 513, 786, 918, 957, 1024, 2048, 2080,
    ] {
        for block in (32..=1024).step_by(32) {
            let known = block == 256 && [128, 256, 512, 1024, 2048].contains(&width);
            let full = known && width.is_multiple_of(256);
            for t in 0..block {
                let saved = (0..width.div_ceil(block))
                    .map(|k| k * block + t)
                    .filter(|&j| full || j < width);
                assert!(saved.eq((t..width).step_by(block)));
            }
        }
    }
}

#[test]
fn channel_failures_can_be_joined_after_the_loop() {
    for original in 0u8..16 {
        for failures in 0u8..=255 {
            let flag = |failed: bool| u8::from(failed) << 1;
            let direct = (0..8).fold(original, |word, i| word | flag(failures & (1 << i) != 0));
            let deferred = original | flag(failures != 0);
            assert_eq!(direct, deferred);
        }
    }
}
