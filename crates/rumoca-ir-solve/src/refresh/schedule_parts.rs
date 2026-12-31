//! The parts several ordered assignment schedules have in common
//! (SPEC_0043 §6a): every distinct run of segments is issued once, so an
//! executor prepares it once however many schedules hold it.

use std::collections::HashMap;

use super::{
    ContinuousRefreshConstructionError, ContinuousRefreshOwners, ExactRefreshAssignmentSchedule,
};
use crate::linear_op::OperationIdentity;
use crate::{ComputeBlock, SharedValueSegment};

/// One run of consecutive segments. Wherever a schedule holds one of them it
/// holds the whole run, in this order.
#[derive(Clone, Debug)]
pub struct SchedulePart {
    segments: Vec<SharedValueSegment>,
}

impl SchedulePart {
    /// The segments of the run, in execution order.
    #[must_use]
    pub fn segments(&self) -> &[SharedValueSegment] {
        &self.segments
    }
}

/// Ordered assignment schedules as sequences of parts. Running a schedule's
/// parts in order runs exactly its shared-value segments in order.
#[derive(Clone, Debug)]
pub struct ScheduleParts {
    parts: Vec<SchedulePart>,
    schedules: Vec<Vec<usize>>,
}

impl ScheduleParts {
    /// Every distinct part, in the order the schedules first run it.
    #[must_use]
    pub fn parts(&self) -> &[SchedulePart] {
        &self.parts
    }

    /// The parts each schedule runs, in order, as indices into
    /// [`Self::parts`]; one entry per schedule, in the order they were given.
    #[must_use]
    pub fn schedules(&self) -> &[Vec<usize>] {
        &self.schedules
    }

    /// Cut `schedules`, each an ordered list of segments, exactly where they
    /// differ: two neighbouring segments share a part when every occurrence
    /// of either has the other beside it.
    fn cut<'a>(schedules: impl Iterator<Item = &'a [SharedValueSegment]>) -> Self {
        let mut segments = SegmentTable::default();
        let schedules = schedules
            .map(|schedule| {
                schedule
                    .iter()
                    .map(|segment| segments.intern(segment))
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>();
        let links = Links::of(&schedules, segments.distinct.len());
        let mut parts = PartTable::default();
        let schedules = schedules
            .iter()
            .map(|schedule| {
                schedule
                    .chunk_by(|&left, &right| links.inseparable(left, right))
                    .map(|run| parts.intern(run))
                    .collect()
            })
            .collect();
        let parts = parts
            .runs
            .iter()
            .map(|run| SchedulePart {
                segments: run
                    .iter()
                    .map(|&segment| segments.distinct[segment].clone())
                    .collect(),
            })
            .collect();
        Self { parts, schedules }
    }
}

/// In one source/owner pair the ordered program IDs completely determine
/// the inputs to `shared_segments`. Keep the first occurrence for the proof
/// and replay every occurrence through segment identity and neighbour checks.
fn distinct_schedules(
    schedules: &[ExactRefreshAssignmentSchedule],
) -> (Vec<&ExactRefreshAssignmentSchedule>, Vec<usize>) {
    let mut first = HashMap::new();
    let mut unique = Vec::new();
    let mut order = Vec::with_capacity(schedules.len());
    for schedule in schedules {
        let index = first.entry(schedule.program_ids()).or_insert_with(|| {
            unique.push(schedule);
            unique.len() - 1
        });
        order.push(*index);
    }
    (unique, order)
}

impl ContinuousRefreshOwners {
    /// The shared-value segments of `schedules` as parts, each distinct part
    /// issued once.
    pub fn schedule_parts(
        &self,
        source: &ComputeBlock,
        schedules: &[ExactRefreshAssignmentSchedule],
    ) -> Result<ScheduleParts, ContinuousRefreshConstructionError> {
        let (unique, order) = distinct_schedules(schedules);
        let checked = unique
            .into_iter()
            .map(|schedule| schedule.shared_segments(source, self))
            .collect::<Result<Vec<_>, _>>()?;
        Ok(ScheduleParts::cut(
            order.into_iter().map(|i| checked[i].segments().segments()),
        ))
    }
}

/// The segment on one side of every occurrence of a segment, where `None`
/// is the end of the schedule.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Neighbour {
    Unseen,
    Always(Option<usize>),
    Differs,
}

impl Neighbour {
    fn meet(&mut self, neighbour: Option<usize>) {
        *self = match *self {
            Self::Unseen => Self::Always(neighbour),
            Self::Always(known) if known == neighbour => Self::Always(known),
            Self::Always(_) | Self::Differs => Self::Differs,
        };
    }
}

/// What stands before and after every occurrence of each segment.
struct Links {
    before: Vec<Neighbour>,
    after: Vec<Neighbour>,
}

impl Links {
    fn of(schedules: &[Vec<usize>], segments: usize) -> Self {
        let mut before = vec![Neighbour::Unseen; segments];
        let mut after = before.clone();
        for schedule in schedules {
            for (position, &segment) in schedule.iter().enumerate() {
                before[segment].meet(position.checked_sub(1).map(|previous| schedule[previous]));
                after[segment].meet(schedule.get(position + 1).copied());
            }
        }
        Self { before, after }
    }

    /// Whether every occurrence of either segment has the other beside it.
    fn inseparable(&self, left: usize, right: usize) -> bool {
        self.after[left] == Neighbour::Always(Some(right))
            && self.before[right] == Neighbour::Always(Some(left))
    }
}

/// Distinct runs. Inside a run each segment decides the next one and is
/// decided by it, and a run begins where that fails, so its first segment
/// names the whole run.
#[derive(Default)]
struct PartTable {
    runs: Vec<Vec<usize>>,
    index: HashMap<usize, usize>,
}

impl PartTable {
    fn intern(&mut self, run: &[usize]) -> usize {
        *self.index.entry(run[0]).or_insert_with(|| {
            self.runs.push(run.to_vec());
            self.runs.len() - 1
        })
    }
}

/// Distinct segments: the same operations, by [`OperationIdentity`], storing
/// into the same slots. A segment without an identity is never shared.
#[derive(Default)]
struct SegmentTable<'a> {
    distinct: Vec<&'a SharedValueSegment>,
    index: HashMap<(OperationIdentity, Vec<usize>), usize>,
}

impl<'a> SegmentTable<'a> {
    fn intern(&mut self, segment: &'a SharedValueSegment) -> usize {
        let fresh = self.distinct.len();
        let index = match OperationIdentity::new(segment.ops()) {
            Some(identity) => *self
                .index
                .entry((identity, segment.targets().to_vec()))
                .or_insert(fresh),
            None => fresh,
        };
        if index == fresh {
            self.distinct.push(segment);
        }
        index
    }
}

#[cfg(test)]
mod tests;
