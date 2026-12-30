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
