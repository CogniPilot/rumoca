//! Index lists that follow a population, held as runs.
//!
//! An index list over a structured family (the given initial states of
//! `x[1..N]`, the position/velocity pairs of a population) is a few runs of
//! consecutive indices however large N is. [`Runs`] is both the wire form and
//! the in-memory form: it is never expanded, so reading a model allocates only
//! what its file holds, whatever extent the runs claim. Consumers iterate.
//! Bounds and uniqueness are checked against the model's state extent by the
//! owner of that extent ([`Runs::check_within`], [`Runs::check_disjoint`]),
//! which needs no memory proportional to the list.
//!
//! Order is kept exactly: a run ends wherever the next entry isn't the
//! previous one plus one in every member.

use serde::{Deserialize, Deserializer, Serialize, Serializer, de, ser::SerializeSeq};

/// `N` index lists advancing together by one. A run is its first entry and a
/// count; N = 1 is an index list, N = 2 a list of index pairs.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Runs<const N: usize> {
    runs: Vec<([usize; N], usize)>,
    len: usize,
}

/// A list of indices, as runs.
pub type IndexRuns = Runs<1>;
/// A list of index pairs whose members both advance by one, as runs.
pub type PairRuns = Runs<2>;

/// Why a run list was refused.
#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
enum RunsError {
    #[error("an index run is empty")]
    Empty,
    #[error("an index run overflows")]
    Overflow,
}

/// An index in a run exceeds the supplied state extent.
#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
#[error("index {index} is past the extent {bound}")]
pub struct OutOfBounds {
    pub index: usize,
    pub bound: usize,
}

/// Two index intervals share at least one index.
#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
#[error("two index runs overlap")]
pub struct Overlap;

impl<const N: usize> Runs<N> {
    /// Runs of `list`, in order.
    pub fn from_entries(list: impl IntoIterator<Item = [usize; N]>) -> Self {
        let mut runs = Self::default();
        for entry in list {
            runs.push(entry);
        }
        runs
    }

    fn push(&mut self, entry: [usize; N]) {
        self.len += 1;
        if let Some((first, count)) = self.runs.last_mut()
            && (0..N).all(|member| first[member].checked_add(*count) == Some(entry[member]))
        {
            *count += 1;
            return;
        }
        self.runs.push((entry, 1));
    }

    /// One run as read from the wire: nonempty, every member's end
    /// representable, and the list's total still countable.
    fn push_run(&mut self, first: [usize; N], count: usize) -> Result<(), RunsError> {
        if count == 0 {
            return Err(RunsError::Empty);
        }
        if first
            .iter()
            .any(|start| start.checked_add(count - 1).is_none())
        {
            return Err(RunsError::Overflow);
        }
        self.len = self.len.checked_add(count).ok_or(RunsError::Overflow)?;
        self.runs.push((first, count));
        Ok(())
    }

    /// Entries in the list.
    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// The entries, in order.
    pub fn iter(&self) -> impl Iterator<Item = [usize; N]> + '_ {
        self.runs.iter().flat_map(|&(first, count)| {
            (0..count).map(move |offset| first.map(|start| start + offset))
        })
    }

    /// Every index of every member is below `bound`; otherwise the last index
    /// of the first run that reaches past it.
    pub fn check_within(&self, bound: usize) -> Result<(), OutOfBounds> {
        // Construction proved every last index representable.
        let past = self
            .runs
            .iter()
            .flat_map(|(first, count)| first.iter().map(move |start| start + (count - 1)))
            .find(|&last| last >= bound);
        match past {
            None => Ok(()),
            Some(index) => Err(OutOfBounds { index, bound }),
        }
    }

    /// No index appears twice, within a member or across members. Sorts the
    /// runs' intervals: memory and time follow the run count, not the list.
    /// The sorted intervals answer membership by binary search.
    pub fn check_disjoint(&self) -> Result<DisjointRuns, Overlap> {
        let mut intervals: Vec<(usize, usize)> = self
            .runs
            .iter()
            .flat_map(|(first, count)| first.iter().map(move |&start| (start, start + (count - 1))))
            .collect();
        intervals.sort_unstable();
        match intervals.windows(2).all(|pair| pair[0].1 < pair[1].0) {
            true => Ok(DisjointRuns { intervals }),
            false => Err(Overlap),
        }
    }
}

/// The checked, sorted intervals of a run list that holds no index twice.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DisjointRuns {
    intervals: Vec<(usize, usize)>,
}

impl DisjointRuns {
    /// Whether `index` is in the list.
    pub fn contains(&self, index: usize) -> bool {
        let after = self.intervals.partition_point(|&(start, _)| start <= index);
        after > 0 && index <= self.intervals[after - 1].1
    }
}

/// A run on the wire: its first entry's N members, then its count.
impl<const N: usize> Serialize for Runs<N> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut seq = serializer.serialize_seq(Some(self.runs.len()))?;
        for (first, count) in &self.runs {
            let mut run = first.to_vec();
            run.push(*count);
            seq.serialize_element(&run)?;
        }
        seq.end()
    }
}

impl<'de, const N: usize> Deserialize<'de> for Runs<N> {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let wire = Vec::<Vec<usize>>::deserialize(deserializer)?;
        let mut runs = Self {
            runs: Vec::with_capacity(wire.len()),
            len: 0,
        };
        for run in wire {
            let [first @ .., count] = run.as_slice() else {
                return Err(de::Error::custom("an index run has no count"));
            };
            let first: [usize; N] = first
                .try_into()
                .map_err(|_| de::Error::custom("an index run has the wrong width"))?;
            runs.push_run(first, *count).map_err(de::Error::custom)?;
        }
        Ok(runs)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn runs_keep_order_and_stay_compact_on_the_wire() {
        let list = IndexRuns::from_entries([0, 1, 2, 3, 7, 8, 5, 6, 9].map(|i| [i]));
        let wire = serde_json::to_string(&list).unwrap();
        assert_eq!(wire, "[[0,4],[7,2],[5,2],[9,1]]");
        let read: IndexRuns = serde_json::from_str(&wire).unwrap();
        assert_eq!(read, list);
        assert_eq!(
            read.iter().map(|[i]| i).collect::<Vec<_>>(),
            [0, 1, 2, 3, 7, 8, 5, 6, 9]
        );
        assert_eq!(read.len(), 9);
        let population = IndexRuns::from_entries((10..10_010).map(|i| [i]));
        assert_eq!(serde_json::to_string(&population).unwrap(), "[[10,10000]]");

        let pairs = PairRuns::from_entries([[0, 3], [1, 4], [2, 5], [9, 7]]);
        let wire = serde_json::to_string(&pairs).unwrap();
        assert_eq!(wire, "[[0,3,3],[9,7,1]]");
        let read: PairRuns = serde_json::from_str(&wire).unwrap();
        assert_eq!(
            read.iter().collect::<Vec<_>>(),
            [[0, 3], [1, 4], [2, 5], [9, 7]]
        );
    }

    #[test]
    fn malformed_runs_are_refused_on_read() {
        let too_far = format!("[[{},2]]", usize::MAX);
        for wire in ["[[3,0]]", "[[3]]", "[[1,2,3]]", too_far.as_str()] {
            assert!(serde_json::from_str::<IndexRuns>(wire).is_err(), "{wire}");
        }
        assert!(serde_json::from_str::<PairRuns>("[[0,1,0]]").is_err());
        assert!(serde_json::from_str::<PairRuns>("[[0,1]]").is_err());
    }

    #[test]
    fn last_representable_index_round_trips_but_cannot_fit_a_state_extent() {
        let runs = IndexRuns::from_entries([[usize::MAX - 1], [usize::MAX]]);
        let wire = serde_json::to_string(&runs).unwrap();
        assert_eq!(serde_json::from_str::<IndexRuns>(&wire).unwrap(), runs);
        assert_eq!(
            runs.check_within(usize::MAX),
            Err(OutOfBounds {
                index: usize::MAX,
                bound: usize::MAX,
            })
        );
        assert!(runs.check_disjoint().unwrap().contains(usize::MAX));
    }

    /// A run claiming far more entries than any model holds is read in
    /// memory that follows the file, never expanded, and refused by the
    /// extent check. On a 32-bit target the claim doesn't fit a usize and is
    /// refused on read already.
    #[test]
    fn an_oversized_claim_is_never_expanded_and_is_refused_at_the_extent() {
        let claim: u64 = u64::MAX / 4;
        let wire = format!("[[0,{claim}],[{claim},{claim}]]");
        match serde_json::from_str::<IndexRuns>(&wire) {
            Ok(runs) => {
                assert_eq!(runs.runs.len(), 2);
                assert_eq!(runs.runs.capacity(), 2);
                assert!(matches!(
                    runs.check_within(1 << 20),
                    Err(OutOfBounds { bound, .. }) if bound == 1 << 20
                ));
            }
            Err(_) => assert!(usize::try_from(claim).is_err()),
        }
    }

    #[test]
    fn extent_and_overlap_are_checked_per_run() {
        let list = IndexRuns::from_entries([2, 3, 4, 0].map(|i| [i]));
        assert_eq!(list.check_within(5), Ok(()));
        assert_eq!(
            list.check_within(4),
            Err(OutOfBounds { index: 4, bound: 4 })
        );
        let lookup = list.check_disjoint().unwrap();
        assert!(lookup.contains(3) && lookup.contains(0) && lookup.contains(4));
        assert!(!lookup.contains(1) && !lookup.contains(5));
        let twice = IndexRuns::from_entries([2, 3, 4, 3].map(|i| [i]));
        assert_eq!(twice.check_disjoint(), Err(Overlap));
        // Across members: a position that is also a velocity.
        let crossed = PairRuns::from_entries([[0, 2], [1, 3], [2, 4]]);
        assert_eq!(crossed.check_disjoint(), Err(Overlap));
        let clean = PairRuns::from_entries([[0, 2], [1, 3]]);
        assert!(clean.check_disjoint().is_ok());
    }
}
