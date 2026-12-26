// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Hold out entire footprint sizes, including every layout and repetition.

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Split {
    Train,
    Validate,
    Test,
}

pub(crate) fn split(n: usize) -> Split {
    let base = n.next_power_of_two();
    if n * 4 == base * 3 {
        Split::Validate
    } else if n * 8 == base * 7 {
        Split::Test
    } else {
        Split::Train
    }
}

pub(crate) fn mix<T>(cases: &mut [T], mut seed: u64) {
    for i in (1..cases.len()).rev() {
        seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
        cases.swap(i, (seed >> 32) as usize % (i + 1));
    }
}

fn sizes(min: usize, max: usize) -> Vec<usize> {
    let mut values = Vec::new();
    for power in min..max {
        let base = 1usize << power;
        for factor in 4..8 {
            let n = base * factor / 4;
            if values.last() != Some(&n) {
                values.push(n);
            }
        }
    }
    values.push(1 << max);
    values
}

pub(crate) fn walks(workers: usize) -> Vec<usize> {
    let mut cells = sizes(10, 27);
    cells.retain(|n| n * workers <= (384 << 20));
    mix(&mut cells, 117);
    cells
}

pub(crate) fn transfers() -> Vec<usize> {
    let mut bytes = sizes(3, 26);
    mix(&mut bytes, 317);
    bytes
}

pub(crate) fn maps() -> Vec<(usize, usize)> {
    let mut cells = Vec::new();
    for points in sizes(0, 19) {
        for depth in [1, 4, 8, 16, 32, 64, 128] {
            cells.push((points, depth));
        }
    }
    mix(&mut cells, 0x13d7);
    cells
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn disjoint_geometric_splits() {
        let data = sizes(0, 20);
        assert!(data.windows(2).all(|x| x[0] < x[1]));
        for i in 3..20 {
            let n = 1 << i;
            assert_eq!(split(n), Split::Train);
            assert_eq!(split(n * 5 / 4), Split::Train);
            assert_eq!(split(n * 3 / 2), Split::Validate);
            assert_eq!(split(n * 7 / 4), Split::Test);
        }
    }
}
