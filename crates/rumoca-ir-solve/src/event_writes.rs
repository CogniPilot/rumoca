//! Which storage the events of a Solve problem can write.

use std::collections::BTreeSet;

use crate::{ComputeNode, ScalarSlot, SolveProblem};

/// The storage events may write, over-approximated by what each event owner
/// names as a target.
///
/// A consumer asking "can an event change what this program reads" intersects
/// `parameters` with the program's reads and refuses on `solver_y` or `opaque`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct EventWrites {
    /// An event writes a solver coordinate (a state reset or algebraic update).
    pub solver_y: bool,
    /// Parameter storage indices an event writes: discrete values, relation and
    /// condition memory, `pre` copies, and clock activation lanes.
    pub parameters: BTreeSet<usize>,
    /// An event owner whose targets are not enumerated here (an aggregate
    /// transaction or a structured update) exists, so no bound is claimed.
    pub opaque: bool,
}

impl EventWrites {
    fn write(&mut self, slot: ScalarSlot, count: usize) {
        match slot {
            ScalarSlot::Y { .. } => self.solver_y = true,
            ScalarSlot::P { index, .. } => self.parameters.extend(index..index + count),
            ScalarSlot::Time | ScalarSlot::Constant(_) => {}
        }
    }
}

#[derive(Clone, Copy)]
enum EventWriteScope {
    Full,
    /// Every owner, with the `pre` copies held: what one event pass writes.
    FullWithFixedPre,
    AfterClock,
    AfterClockWithFixedPre,
}

/// Every storage index some event owner of `problem` writes.
#[must_use]
pub fn event_writes(problem: &SolveProblem) -> EventWrites {
    clock_activation_writes(
        problem,
        equation_event_writes(problem, EventWriteScope::Full),
    )
}

fn clock_activation_writes(problem: &SolveProblem, mut writes: EventWrites) -> EventWrites {
    writes
        .parameters
        .extend(&problem.clocks.activation_parameter_indices);
    writes
}

fn equation_event_writes(problem: &SolveProblem, scope: EventWriteScope) -> EventWrites {
    let mut writes = other_event_writes(problem, scope);
    for &slot in &problem.discrete.update_targets {
        writes.write(slot, 1);
    }
    writes
}

fn other_event_writes(problem: &SolveProblem, scope: EventWriteScope) -> EventWrites {
    let discrete = &problem.discrete;
    let events = &problem.events;
    let mut writes = EventWrites {
        opaque: !discrete.event_transactions.is_empty() || !discrete.structured_updates.is_empty(),
        ..EventWrites::default()
    };
    let scalar_targets = discrete
        .runtime_assignment_targets
        .iter()
        .chain(&discrete.post_commit_assignment_targets)
        .chain(events.root_relation_memory_targets.iter().flatten());
    for slot in scalar_targets {
        writes.write(*slot, 1);
    }
    for owner in &discrete.guarded_assignments {
        let full = matches!(
            scope,
            EventWriteScope::Full | EventWriteScope::FullWithFixedPre
        );
        if !full && !owner.clock_owners().is_empty() {
            continue;
        }
        for range in owner.target_ranges() {
            writes.write(range.base(), range.count());
        }
    }
    writes
        .parameters
        .extend(&events.condition_memory_parameter_indices);
    if !matches!(
        scope,
        EventWriteScope::AfterClockWithFixedPre | EventWriteScope::FullWithFixedPre
    ) {
        writes.parameters.extend(
            problem
                .solve_layout
                .pre_param_bindings
                .iter()
                .map(|binding| binding.dest_p_index),
        );
    }
    writes
}

impl SolveProblem {
    /// All parameter cells writable by the model itself. An adapter can
    /// track changes to the other cells at its external write boundaries.
    /// Alternate charts keep the exact-coordinate fallback.
    pub(crate) fn parameter_epoch_writes(&self) -> Option<BTreeSet<usize>> {
        self.resolve_parameter_writes(
            event_writes(self),
            &self.discrete.clock_partition_intermediate_targets,
            self.initialization.update_targets(),
        )
    }

    /// An executor observing every admitted binding commit independently only
    /// needs to exclude other writers to those same slots.
    pub(crate) fn parameter_epoch_nonbinding_writes(&self) -> Option<BTreeSet<usize>> {
        self.resolve_parameter_writes(
            event_writes(self),
            &self.discrete.clock_partition_intermediate_targets,
            &[],
        )
    }

    /// Storage written independently of the ordinary discrete equations and
    /// their clock refreshes. A seed proof checks the omitted equations itself.
    pub(crate) fn writes_outside_discrete_rows(&self) -> Option<BTreeSet<usize>> {
        let mut writes = other_event_writes(self, EventWriteScope::Full);
        writes
            .parameters
            .extend(&self.clocks.activation_parameter_indices);
        self.resolve_parameter_writes(writes, &[], self.initialization.update_targets())
    }

    fn resolve_parameter_writes(
        &self,
        mut writes: EventWrites,
        clock_targets: &[ScalarSlot],
        binding_targets: &[ScalarSlot],
    ) -> Option<BTreeSet<usize>> {
        if !self.continuous.reduced_chart_set.is_empty() {
            return None;
        }
        let discrete = &self.discrete;
        for transaction in &discrete.event_transactions {
            for target in transaction.targets() {
                writes.write(target.base(), target.value_type().scalar_count() as usize);
            }
        }
        for update in &discrete.structured_updates {
            let ScalarSlot::P { index, .. } = update.target.base else {
                continue;
            };
            let domain = match discrete.structured_rhs.nodes.get(update.node_index)? {
                ComputeNode::Map { domain, .. } | ComputeNode::AffineStencil { domain, .. } => {
                    domain
                }
                _ => return None,
            };
            let span = update.target.map.output_span(domain).ok()?;
            let start = index.checked_add(span.start)?;
            let end = index.checked_add(span.end)?;
            if end > self.layout.p_scalars() {
                return None;
            }
            writes.parameters.extend(start..end);
        }
        writes.opaque = false;
        Some(self.event_iteration_parameters_with_targets(writes, clock_targets, binding_targets))
    }

    /// Derive the roots with relation memory whose side is fixed for a whole
    /// event pass, in root order, as lowering issues them in
    /// `SolveEventPartition::pass_fixed_relation_roots`: each reads no solver coordinate and no parameter
    /// an event pass can change with `pre` held. Its side changes only when
    /// `pre` advances, so it is no party to a relation cycle and the mode
    /// search leaves it out (SPEC_0044 ME-EVENT-008). Structured updates
    /// count by their checked scalar targets; an event transaction, or a
    /// structured update whose targets cannot be expanded, leaves no root
    /// fixed.
    #[must_use]
    pub fn derive_pass_fixed_relation_roots(&self) -> Vec<usize> {
        let mut writes = clock_activation_writes(
            self,
            equation_event_writes(self, EventWriteScope::FullWithFixedPre),
        );
        if !self.discrete.event_transactions.is_empty() {
            return Vec::new();
        }
        for update in 0..self.discrete.structured_updates.len() {
            let Ok(assignments) = self.discrete.structured_assignments(update) else {
                return Vec::new();
            };
            for (target, _) in assignments {
                writes.write(target, 1);
            }
        }
        writes.opaque = false;
        let varying = self.event_iteration_parameters_with_writes(writes);
        let events = &self.events;
        crate::certificate::root_outputs_reading_only_fixed_parameters(
            &events.root_conditions,
            |index| varying.contains(&index),
        )
        .into_iter()
        .enumerate()
        .filter(|&(root, fixed)| {
            fixed
                && events
                    .root_relation_memory_targets
                    .get(root)
                    .is_some_and(Option::is_some)
        })
        .map(|(root, _)| root)
        .collect()
    }

    /// Numeric P lanes that may change during an event iteration. The algebraic
    /// refresh can settle dirty parameter bindings as well as event-owned rows.
    /// An opaque owner requires comparing the full parameter storage.
    #[must_use]
    pub fn event_iteration_parameters(&self) -> BTreeSet<usize> {
        self.event_iteration_parameters_with_writes(event_writes(self))
    }

    /// Writes still possible after the C event executor completes its
    /// one-shot clock partition. A nested relation settle also holds pre.
    /// Repeated writers, binding targets, and opaque owners keep their
    /// ordinary conservative coverage.
    pub(crate) fn event_surface_parameters_after_clock(
        &self,
        fixed_pre: bool,
    ) -> Option<BTreeSet<usize>> {
        if !self.continuous.reduced_chart_set.is_empty() {
            return None;
        }
        let scope = if fixed_pre {
            EventWriteScope::AfterClockWithFixedPre
        } else {
            EventWriteScope::AfterClock
        };
        let writes = clock_activation_writes(self, equation_event_writes(self, scope));
        (!writes.opaque).then(|| self.event_iteration_parameters_with_writes(writes))
    }

    /// An active clock is held for the whole pass only if no equation,
    /// binding update, or other event memory can overwrite its lane.
    pub(crate) fn event_clock_lanes_are_exclusive(&self) -> bool {
        let written = self.event_iteration_parameters_with_writes(equation_event_writes(
            self,
            EventWriteScope::Full,
        ));
        self.clocks
            .activation_parameter_indices
            .iter()
            .all(|lane| !written.contains(lane))
    }

    fn event_iteration_parameters_with_writes(&self, writes: EventWrites) -> BTreeSet<usize> {
        self.event_iteration_parameters_with_targets(
            writes,
            &self.discrete.clock_partition_intermediate_targets,
            self.initialization.update_targets(),
        )
    }

    fn event_iteration_parameters_with_targets(
        &self,
        writes: EventWrites,
        clock_targets: &[ScalarSlot],
        binding_targets: &[ScalarSlot],
    ) -> BTreeSet<usize> {
        if writes.opaque {
            return (0..self.layout.p_scalars()).collect();
        }
        let mut indices = writes.parameters;
        let initialization = &self.initialization;
        indices.extend(
            binding_targets
                .iter()
                .chain(initialization.projection_unknowns())
                .chain(initialization.row_targets().iter().flatten())
                .chain(
                    initialization
                        .projection_plan()
                        .blocks
                        .iter()
                        .flat_map(|block| &block.unknowns),
                )
                .chain(clock_targets)
                .filter_map(|slot| match slot {
                    ScalarSlot::P { index, .. } => Some(*index),
                    _ => None,
                }),
        );
        let layout = &self.solve_layout;
        indices.extend(layout.relation_memory_parameter_indices.iter().copied());
        indices.extend(self.events.delays.value_parameter_indices.iter().copied());
        indices.extend(layout.initial_event_parameter_index);
        indices.extend(layout.terminal_event_parameter_index);
        indices.extend(layout.initial_homotopy_parameter_index);
        indices
    }
}
