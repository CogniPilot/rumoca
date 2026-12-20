//! Forwarding a pass's own writes into an aggregate it cannot recompute.
//!
//! A fold pass has no value for its carry (`folded`), so an aggregate it
//! updates in place has none either, even where the pass wrote it itself. A
//! projection of exactly the place the pass last wrote is the written value,
//! whatever the aggregate held: `project(update(A, v, at), at) = v`. The
//! forward sweep gives the projection that value, so a pass that writes a row
//! of a carried matrix and reads it back (`n[i, :] := n[i, :] / ‖n[i, :]‖`)
//! keeps a value for the read, and the pullbacks after it need no carry.
//! Adjoints are untouched: the projection and the update still pull back
//! through the aggregate.
//!
//! Two places are the same only when they are equal at run time by
//! construction: each coordinate is the same register, or a load of the same
//! slot with no store to it in between. Only the last write to an aggregate
//! is kept, since a write at other coordinates in between could alias it at
//! run time.

use super::*;

/// Where an index register's value comes from, so that two loads of one slot
/// compare equal.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Coordinate {
    Register(usize),
    Slot { slot: usize, generation: u32 },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Axis {
    Index(Coordinate),
    Span {
        origin: u32,
        extent: u32,
    },
    /// A runtime start is the same place only at the same coordinate.
    Window {
        start: Coordinate,
        extent: u32,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Place {
    Element(Vec<Coordinate>),
    View(Vec<Axis>),
}

#[derive(Clone, Debug)]
struct Write {
    place: Place,
    value: SolveRegisterId,
}

/// What one sweep knows of the writes into its unavailable aggregates.
#[derive(Default)]
pub(super) struct Writes {
    /// Index registers that are loads of a slot.
    coordinates: HashMap<usize, Coordinate>,
    /// Stores so far to each slot.
    generations: HashMap<usize, u32>,
    /// An unavailable aggregate register's last write.
    aggregates: HashMap<usize, Write>,
    /// The last write of the unavailable aggregate a slot holds.
    slots: HashMap<usize, Write>,
}

impl Writes {
    fn coordinate(&self, register: SolveRegisterId) -> Coordinate {
        self.coordinates
            .get(&register.index())
            .copied()
            .unwrap_or(Coordinate::Register(register.index()))
    }

    fn element(&self, indices: &[SolveRegisterId]) -> Place {
        Place::Element(
            indices
                .iter()
                .map(|&index| self.coordinate(index))
                .collect(),
        )
    }

    fn view(&self, axes: &[SolveTensorViewAxis]) -> Place {
        Place::View(
            axes.iter()
                .map(|axis| match *axis {
                    SolveTensorViewAxis::Index(index) => Axis::Index(self.coordinate(index)),
                    SolveTensorViewAxis::Span { origin, extent } => Axis::Span { origin, extent },
                    SolveTensorViewAxis::Window { start, extent } => Axis::Window {
                        start: self.coordinate(start),
                        extent,
                    },
                })
                .collect(),
        )
    }
}

impl ReverseBuilder<'_, '_> {
    /// Notes what forwarding needs from `operation`. Called before the
    /// operation is replayed or skipped.
    pub(super) fn observe_writes(&mut self, operation: &SolveOperation) {
        match operation {
            SolveOperation::Load { destination, slot } => {
                let slot = slot.index();
                let generation = self.writes.generations.get(&slot).copied().unwrap_or(0);
                self.writes
                    .coordinates
                    .insert(destination.index(), Coordinate::Slot { slot, generation });
                if self.slot_unavailable[slot]
                    && let Some(write) = self.writes.slots.get(&slot).cloned()
                {
                    self.writes.aggregates.insert(destination.index(), write);
                }
            }
            SolveOperation::Store { slot, source } => {
                let slot = slot.index();
                *self.writes.generations.entry(slot).or_insert(0) += 1;
                let write = if self.unavailable[source.index()] {
                    self.writes.aggregates.get(&source.index()).cloned()
                } else {
                    None
                };
                match write {
                    Some(write) => self.writes.slots.insert(slot, write),
                    None => self.writes.slots.remove(&slot),
                };
            }
            SolveOperation::UpdateElement {
                destination,
                aggregate,
                value,
                indices,
            } => {
                let place = self.writes.element(indices);
                self.record_write(*destination, *aggregate, *value, place);
            }
            SolveOperation::UpdateView {
                destination,
                aggregate,
                value,
                axes,
            } => {
                let place = self.writes.view(axes);
                self.record_write(*destination, *aggregate, *value, place);
            }
            _ => {}
        }
    }

    fn record_write(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        place: Place,
    ) {
        if self.unavailable[aggregate.index()] && !self.unavailable[value.index()] {
            self.writes
                .aggregates
                .insert(destination.index(), Write { place, value });
        }
    }

    /// Gives a projection of the place its unavailable aggregate was last
    /// written at the written value. Returns whether it did; the projection
    /// is then not replayed.
    pub(super) fn forwards(&mut self, operation: &SolveOperation) -> bool {
        let (destination, aggregate, place) = match operation {
            SolveOperation::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            } => (*destination, *aggregate, self.writes.element(indices)),
            SolveOperation::ProjectView {
                destination,
                aggregate,
                axes,
            } => (*destination, *aggregate, self.writes.view(axes)),
            _ => return false,
        };
        if !self.unavailable[aggregate.index()] {
            return false;
        }
        let Some(write) = self.writes.aggregates.get(&aggregate.index()) else {
            return false;
        };
        let types = self.primal.register_types();
        if write.place != place || types.get(destination.index()) != types.get(write.value.index())
        {
            return false;
        }
        let Some(value) = self.values[write.value.index()] else {
            return false;
        };
        self.values[destination.index()] = Some(value);
        true
    }
}
