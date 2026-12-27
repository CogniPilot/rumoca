//! Orientation order for exact whole-variable aliases.

use super::{HashMap, HashSet};
use std::collections::BTreeSet;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Target {
    Left,
    Right,
}

#[derive(Clone, Copy, Eq, Ord, PartialEq, PartialOrd)]
enum Priority {
    OneClaimed,
    NeitherClaimed,
}

/// The original selection scans the remaining rows in slot order, preferring
/// an already oriented edge to the start of a new component. Removing a row
/// moves the final row into its slot. Only that slot and rows incident to the
/// new claim can change priority. Incidence always uses the original row id.
pub(super) struct AliasOrder {
    rows: Vec<(usize, (u32, u32))>,
    positions: Vec<usize>,
    incident: HashMap<u32, Vec<usize>>,
    claimed: HashSet<u32>,
    available: BTreeSet<(Priority, usize)>,
}

impl AliasOrder {
    pub(super) fn new(
        claimed: impl Iterator<Item = u32>,
        aliases: impl Iterator<Item = (u32, u32)>,
    ) -> Self {
        let rows: Vec<_> = aliases.enumerate().collect();
        let mut order = Self {
            positions: (0..rows.len()).collect(),
            rows,
            incident: HashMap::default(),
            claimed: claimed.collect(),
            available: BTreeSet::new(),
        };
        for slot in 0..order.rows.len() {
            let (id, (left, right)) = order.rows[slot];
            for endpoint in [left, right] {
                order.incident.entry(endpoint).or_default().push(id);
            }
            order.classify(slot);
        }
        order
    }

    fn clear(&mut self, slot: usize) {
        self.available.remove(&(Priority::OneClaimed, slot));
        self.available.remove(&(Priority::NeitherClaimed, slot));
    }

    fn classify(&mut self, slot: usize) {
        let (_, (left, right)) = self.rows[slot];
        let priority = match (self.claimed.contains(&left), self.claimed.contains(&right)) {
            (true, true) => return,
            (false, false) => Priority::NeitherClaimed,
            _ => Priority::OneClaimed,
        };
        self.available.insert((priority, slot));
    }

    fn claim(&mut self, variable: u32) {
        self.claimed.insert(variable);
        for id in self.incident.remove(&variable).unwrap_or_default() {
            let slot = self.positions[id];
            if slot < self.rows.len() {
                self.clear(slot);
                self.classify(slot);
            }
        }
    }
}

impl Iterator for AliasOrder {
    type Item = (usize, Target);

    fn next(&mut self) -> Option<Self::Item> {
        let (_, slot) = self.available.pop_first()?;
        let (id, (left, right)) = self.rows.swap_remove(slot);
        let last = self.rows.len();
        self.positions[id] = last;
        if slot < last {
            self.clear(last);
            self.positions[self.rows[slot].0] = slot;
            self.classify(slot);
        }
        if self.claimed.contains(&left) {
            self.claim(right);
            Some((id, Target::Right))
        } else {
            self.claim(left);
            Some((id, Target::Left))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn scanned(claimed: &HashSet<u32>, rows: &[(u32, u32)]) -> Vec<(usize, Target)> {
        let mut claimed = claimed.clone();
        let mut rows: Vec<_> = rows.iter().copied().enumerate().collect();
        let mut order = Vec::new();
        loop {
            let one = rows
                .iter()
                .position(|(_, (a, b))| claimed.contains(a) != claimed.contains(b));
            let next = one.or_else(|| {
                rows.iter()
                    .position(|(_, (a, b))| !claimed.contains(a) && !claimed.contains(b))
            });
            let Some(slot) = next else { return order };
            let (id, (a, b)) = rows.swap_remove(slot);
            let (variable, target) = if claimed.contains(&a) {
                (b, Target::Right)
            } else {
                (a, Target::Left)
            };
            assert!(claimed.insert(variable));
            order.push((id, target));
        }
    }

    fn alias_list(mut code: u32) -> [(u32, u32); 4] {
        std::array::from_fn(|_| {
            let pair = (code % 3, (code / 3) % 3);
            code /= 9;
            pair
        })
    }

    #[test]
    fn indexed_selection_matches_the_source_order_scan_for_every_small_alias_list() {
        // Every ordered four-edge list on three vertices, including repeated
        // and reflexive edges, with all subsets of preclaimed definitions.
        for mask in 0..8 {
            let claimed: HashSet<_> = (0..3).filter(|i| mask & (1 << i) != 0).collect();
            for code in 0..9_u32.pow(4) {
                let rows = alias_list(code);
                let actual: Vec<_> =
                    AliasOrder::new(claimed.iter().copied(), rows.into_iter()).collect();
                assert_eq!(actual, scanned(&claimed, &rows), "{mask} {rows:?}");
            }
        }
    }
}
