//! Reaching definitions at a structured Wasm control-flow edge.
#[derive(Clone, Default, PartialEq, Eq)]
pub(super) struct State {
    bits: Vec<u64>,
    pub(super) live: bool,
}

impl State {
    pub(super) fn entry(words: usize) -> Self {
        Self {
            bits: vec![0; words],
            live: true,
        }
    }

    pub(super) fn merge(&mut self, other: &Self) {
        if !other.live {
            return;
        }
        if !self.live {
            *self = other.clone();
            return;
        }
        for (mine, theirs) in self.bits.iter_mut().zip(&other.bits) {
            *mine |= theirs;
        }
    }

    pub(super) fn set(&mut self, bit: usize) {
        self.bits[bit / 64] |= 1 << (bit % 64);
    }

    pub(super) fn clear_range(&mut self, range: (usize, usize)) {
        for (index, mask) in word_masks(range) {
            self.bits[index] &= !mask;
        }
    }

    pub(super) fn reaching(&self, range: (usize, usize)) -> impl Iterator<Item = usize> {
        word_masks(range).flat_map(|(index, mask)| live_bits(index, self.bits[index] & mask))
    }
}

fn live_bits(word: usize, mut live: u64) -> impl Iterator<Item = usize> {
    std::iter::from_fn(move || {
        if live == 0 {
            return None;
        }
        let bit = live.trailing_zeros() as usize;
        live &= live - 1;
        Some(word * 64 + bit)
    })
}

// Definitions for a cell occupy consecutive bits. Large generated functions
// reuse a cell many times, but typically only one definition reaches a use.
fn word_masks((low, high): (usize, usize)) -> impl Iterator<Item = (usize, u64)> {
    (low / 64..high.div_ceil(64)).map(move |word| {
        let base = word * 64;
        let left = u64::MAX << low.saturating_sub(base);
        let right = u64::MAX >> (base + 64).saturating_sub(high);
        (word, left & right)
    })
}

#[cfg(test)]
mod tests {
    use super::State;

    #[test]
    fn adjacent_cells_remain_independent_across_word_boundaries() {
        let mut entry = State::entry(3);
        let bits: Vec<_> = (0..192).filter(|i| i % 5 != 0).collect();
        for &bit in &bits {
            entry.set(bit);
        }
        for low in 0..=192 {
            for high in low..=192 {
                let mut state = entry.clone();
                assert!(
                    state
                        .reaching((low, high))
                        .eq(bits.iter().copied().filter(|i| (low..high).contains(i)))
                );
                state.clear_range((low, high));
                assert!(
                    state
                        .reaching((0, 192))
                        .eq(bits.iter().copied().filter(|i| !(low..high).contains(i)))
                );
            }
        }
    }
}
