//! Exact value materialization and its source-state dependency proof.

use std::sync::Arc;

use super::super::builtin_profiles::is_materializable_builtin;
use super::{
    DifferentiationFacts, FactSlots, FunctionCallContext, Visit, VisitMarks,
    has_invariant_subscripts, is_differentiable_binary, projected_element,
};
use rumoca_ir_dae as dae;

mod recording;
mod zero;

pub(in crate::dae_transform) use recording::FactRead;
use recording::{ProofReads, RecordingFacts};

/// The materialization witnesses of one immutable [`DifferentiationFacts`]
/// snapshot, shared by every root proved against it.
///
/// Every route the materialization walk follows from a coordinate is fixed by
/// the facts: an algebraic takes its auxiliary block, its component
/// definition, its zero pin, or its value definition, in that order. Once
/// exact zeros are discharged, every operand list is a conjunction. Whether a
/// value materializes, and from which states, depends on the facts alone, never
/// on the root that reached it. It fails exactly when its dependency closure is
/// cyclic or reaches a non-materializable leaf. Each algebraic value and state
/// derivative is proved once here and every later root reuses that witness, so
/// proving many roots over shared definition chains costs one walk of each
/// chain rather than one walk per root. The table borrows the facts it proves
/// against, so they cannot change while a witness is held.
///
/// Each witness also keeps what its proof read (see [`ProofReads`]): the fact
/// slots it consulted and the witnesses it reused.
pub(in crate::dae_transform) struct MaterializedAnchors<'facts> {
    facts: RecordingFacts<'facts>,
    witnesses: rustc_hash::FxHashMap<WitnessKey, Witness>,
    /// A zero test may still succeed through another factor after a cycle
    /// cut. Only the outer query can settle failures after the cut.
    after_zero_cut: Option<Vec<WitnessKey>>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum WitnessKey {
    Zero(u32),
    Algebraic(u32),
    Derivative(u32),
}

enum Witness {
    /// On the current proof path; reaching it again closes a cycle.
    InProgress,
    Failed(Box<ProofReads>),
    /// The sorted, deduplicated states the value materializes from.
    Proved(Box<[u32]>, Box<ProofReads>),
}

impl<'facts> MaterializedAnchors<'facts> {
    pub(in crate::dae_transform) fn new(facts: &'facts DifferentiationFacts) -> Self {
        Self {
            facts: RecordingFacts::new(facts),
            witnesses: rustc_hash::FxHashMap::default(),
            after_zero_cut: None,
        }
    }

    /// Leaves whose value is available without consulting a definition or a
    /// call frame. A state is available but still anchors the reconstruction.
    pub(in crate::dae_transform) fn direct_value(
        operation: &dae::ExpressionOperation<'_>,
        record_state: impl FnOnce(u32),
    ) -> bool {
        match *operation {
            dae::ExpressionOperation::Literal(_) | dae::ExpressionOperation::Range(_) => true,
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(state)) => {
                record_state(state.index());
                true
            }
            dae::ExpressionOperation::Coordinate(coordinate) => is_known(coordinate),
            _ => false,
        }
    }

    /// Both value and zero proofs follow the same selected operand. Only a
    /// conditional or an index can project the current expression here.
    fn selected_operand<'dae>(
        &self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        operation: dae::ExpressionOperation<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> Option<dae::ExprId<'dae>> {
        match operation {
            dae::ExpressionOperation::Conditional(_) => context.selected_branch(view, expression),
            dae::ExpressionOperation::Index { .. } => {
                projected_element(view, &self.facts, expression)
            }
            _ => None,
        }
    }

    /// The sorted, deduplicated states `expression` materializes from in
    /// `context`, or `None` when its value does not materialize.
    pub(in crate::dae_transform) fn state_anchors_in_context<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: u32,
        context: &FunctionCallContext<'dae>,
    ) -> Option<Vec<u32>> {
        let expression = view.expression_id(expression as usize)?;
        let mut states = Vec::new();
        if !can_materialize_holonomic_value_in_context(
            view,
            self,
            expression,
            &mut VisitMarks::default(),
            context,
            &mut states,
        ) {
            return None;
        }
        states.sort_unstable();
        states.dedup();
        Some(states)
    }

    pub(in crate::dae_transform) fn state_anchors(
        &mut self,
        view: dae::DaeView<'_>,
        expression: u32,
    ) -> Option<Vec<u32>> {
        self.state_anchors_in_context(view, expression, &FunctionCallContext::default())
    }

    /// [`Self::state_anchors_in_context`], with what the root's own walk read
    /// outside any witness and the witnesses it reached.
    pub(in crate::dae_transform) fn state_anchors_with_reads<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> (Option<Vec<u32>>, RootReads) {
        let mut states = Vec::new();
        self.facts.open();
        let materializable = can_materialize_holonomic_value_in_context(
            view,
            self,
            expression,
            &mut VisitMarks::default(),
            context,
            &mut states,
        );
        let reads = RootReads(Arc::new(self.facts.close()));
        if !materializable {
            return (None, reads);
        }
        states.sort_unstable();
        states.dedup();
        (Some(states), reads)
    }

    /// The witnesses, kept for a later pass over facts that differ from
    /// these only in the slots that pass names.
    pub(in crate::dae_transform) fn into_carried(self) -> CarriedWitnesses {
        CarriedWitnesses(self.witnesses)
    }

    /// A table over `facts` that keeps every carried witness whose proof read
    /// no slot `changed` names, directly or through a witness it reused.
    /// Proved and failed witnesses are dropped alike: a new auxiliary block
    /// masks its algebraic's definition, so a proof that read the definition
    /// can change its anchors or fail.
    ///
    /// Also returns which root walks over the old table still hold: see
    /// [`ResumedRoots::holds`].
    pub(in crate::dae_transform) fn resume<F: Fn(FactRead) -> bool>(
        facts: &'facts DifferentiationFacts,
        carried: CarriedWitnesses,
        changed: F,
    ) -> (Self, ResumedRoots<F>) {
        let mut witnesses = carried.0;
        let tainted = tainted_witnesses(&witnesses, &changed);
        witnesses.retain(|key, _| !tainted.contains(key));
        let table = Self {
            facts: RecordingFacts::new(facts),
            witnesses,
            after_zero_cut: None,
        };
        (table, ResumedRoots { tainted, changed })
    }

    pub(super) fn can_materialize_in_context<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        visited: &mut VisitMarks,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        can_materialize_holonomic_value_in_context(
            view,
            self,
            expression,
            visited,
            context,
            &mut Vec::new(),
        )
    }

    pub(in crate::dae_transform) fn can_materialize(
        &mut self,
        view: dae::DaeView<'_>,
        expression: u32,
    ) -> bool {
        self.state_anchors(view, expression).is_some()
    }

    /// Prove `key` once with `prove`, which walks from fresh expression marks
    /// so the witness records every state of the closure, then extend `states`
    /// with the recorded witness.
    fn witnessed(
        &mut self,
        key: WitnessKey,
        states: &mut Vec<u32>,
        prove: impl FnOnce(&mut Self, &mut VisitMarks, &mut Vec<u32>) -> bool,
    ) -> bool {
        self.facts.reused(key);
        match self.witnesses.get(&key) {
            Some(Witness::Proved(proved, _)) => {
                states.extend_from_slice(proved);
                return true;
            }
            Some(Witness::InProgress) if matches!(key, WitnessKey::Zero(_)) => {
                self.after_zero_cut.get_or_insert_default();
                return false;
            }
            Some(Witness::Failed(_) | Witness::InProgress) => return false,
            None => {}
        }
        #[cfg(test)]
        if !matches!(key, WitnessKey::Zero(_)) {
            WITNESS_PROOFS.with(|count| count.set(count.get() + 1));
        }
        self.witnesses.insert(key, Witness::InProgress);
        let mut proved = Vec::new();
        self.facts.open();
        let materializable = prove(self, &mut VisitMarks::default(), &mut proved);
        let reads = Box::new(self.facts.close());
        let witness = if materializable {
            proved.sort_unstable();
            proved.dedup();
            states.extend_from_slice(&proved);
            Witness::Proved(proved.into(), reads)
        } else {
            if let Some(provisional) = &mut self.after_zero_cut {
                provisional.push(key);
            }
            Witness::Failed(reads)
        };
        self.witnesses.insert(key, witness);
        materializable
    }
}

/// What one root walk read outside any witness, and the witnesses it reached.
#[derive(Clone)]
pub(in crate::dae_transform) struct RootReads(Arc<ProofReads>);

/// The dropped witnesses and changed slots of a resumed table.
pub(in crate::dae_transform) struct ResumedRoots<F> {
    tainted: rustc_hash::FxHashSet<WitnessKey>,
    changed: F,
}

impl<F: Fn(FactRead) -> bool> ResumedRoots<F> {
    /// Whether a root walk with `reads` over the old table gives the same
    /// answer over the resumed one: it read no changed slot itself and reused
    /// no dropped witness. Taint spreads to every reader of a dropped witness,
    /// so the root's own witnesses are the only ones to check.
    pub(in crate::dae_transform) fn holds(&self, reads: &RootReads) -> bool {
        !reads.0.facts.iter().any(|&read| (self.changed)(read))
            && !reads
                .0
                .witnesses
                .iter()
                .any(|key| self.tainted.contains(key))
    }
}

/// The witnesses of one facts pass, without the facts they borrowed.
pub(in crate::dae_transform) struct CarriedWitnesses(rustc_hash::FxHashMap<WitnessKey, Witness>);

/// Every witness whose reads reach a `changed` slot: those that read one
/// directly, then every witness that reused a tainted one. The reuse graph is
/// cyclic through in-progress cuts, so taint spreads along reversed edges with
/// a visited set rather than by recursion over a tree.
fn tainted_witnesses(
    witnesses: &rustc_hash::FxHashMap<WitnessKey, Witness>,
    changed: &impl Fn(FactRead) -> bool,
) -> rustc_hash::FxHashSet<WitnessKey> {
    let mut readers = rustc_hash::FxHashMap::<WitnessKey, Vec<WitnessKey>>::default();
    let mut tainted = rustc_hash::FxHashSet::default();
    let mut pending = Vec::new();
    for (&key, witness) in witnesses {
        let reads = match witness {
            Witness::Proved(_, reads) | Witness::Failed(reads) => reads,
            Witness::InProgress => unreachable!("a finished pass leaves no proof in progress"),
        };
        if reads.facts.iter().any(|&read| changed(read)) && tainted.insert(key) {
            pending.push(key);
        }
        for &reused in reads.witnesses.iter() {
            if !witnesses.contains_key(&reused) && tainted.insert(key) {
                pending.push(key);
            }
            readers.entry(reused).or_default().push(key);
        }
    }
    while let Some(key) = pending.pop() {
        for &reader in readers.get(&key).into_iter().flatten() {
            if tainted.insert(reader) {
                pending.push(reader);
            }
        }
    }
    tainted
}

#[cfg(test)]
thread_local! {
    static WITNESS_PROOFS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// How many coordinate witnesses this thread has proved.
#[cfg(test)]
pub(in crate::dae_transform) fn witness_proofs() -> usize {
    WITNESS_PROOFS.with(std::cell::Cell::get)
}

/// Whether the retained position-level residual can be reconstructed entirely
/// from exact state/invariant value anchors.
pub(super) fn can_materialize_holonomic_value<'dae>(
    view: dae::DaeView<'dae>,
    facts: &DifferentiationFacts,
    expression: dae::ExprId<'dae>,
    visited: &mut VisitMarks,
    context: &FunctionCallContext<'dae>,
) -> bool {
    MaterializedAnchors::new(facts).can_materialize_in_context(view, expression, visited, context)
}

fn can_materialize_holonomic_value_in_context<'dae>(
    view: dae::DaeView<'dae>,
    anchors: &mut MaterializedAnchors<'_>,
    expression: dae::ExprId<'dae>,
    visited: &mut VisitMarks,
    context: &FunctionCallContext<'dae>,
    states: &mut Vec<u32>,
) -> bool {
    let Some(node) = view.expression(expression) else {
        return false;
    };
    let operation = node.operation();
    if MaterializedAnchors::direct_value(&operation, |state| states.push(state)) {
        return true;
    }
    let scoped_context = context.scoped_to_expression(view, expression);
    let context = &scoped_context;
    if let Some(selected) = anchors.selected_operand(view, expression, operation, context) {
        return can_materialize_holonomic_value_in_context(
            view, anchors, selected, visited, context, states,
        );
    }
    // A value the differentiability walk reads as zero materializes as zero:
    // both checks of one holonomic proof read the expression through the same
    // predicate, so a product with a zero factor never asks for its other
    // factor's value (`i * 0` needs no anchor for `i`).
    if anchors.selected_is_zero(view, expression, operation, context) {
        return true;
    }
    let index = expression.index() as usize;
    if context.is_empty() {
        match visited[index] {
            Visit::Differentiable => return true,
            Visit::InProgress => return false,
            Visit::Pending => visited[index] = Visit::InProgress,
        }
    }
    let materializable = materialize_operation(view, anchors, operation, visited, context, states);
    if context.is_empty() {
        visited[index] = if materializable {
            Visit::Differentiable
        } else {
            Visit::Pending
        };
    }
    materializable
}

fn materialize_operation<'dae>(
    view: dae::DaeView<'dae>,
    anchors: &mut MaterializedAnchors<'_>,
    operation: dae::ExpressionOperation<'dae>,
    visited: &mut VisitMarks,
    context: &FunctionCallContext<'dae>,
    states: &mut Vec<u32>,
) -> bool {
    match operation {
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(parameter)) => {
            context
                .parameter_argument(parameter)
                .is_some_and(|argument| {
                    can_materialize_holonomic_value_in_context(
                        view, anchors, argument, visited, context, states,
                    )
                })
        }
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(algebraic)) => {
            if context.is_empty() {
                anchors.witnessed(
                    WitnessKey::Algebraic(algebraic.index()),
                    states,
                    |anchors, visited, states| {
                        materialize_algebraic(view, anchors, algebraic, visited, context, states)
                    },
                )
            } else {
                materialize_algebraic(view, anchors, algebraic, visited, context, states)
            }
        }
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Derivative(state)) => {
            if context.is_empty() {
                anchors.witnessed(
                    WitnessKey::Derivative(state.index()),
                    states,
                    |anchors, visited, states| {
                        materialize_derivative(view, anchors, state, visited, context, states)
                    },
                )
            } else {
                materialize_derivative(view, anchors, state, visited, context, states)
            }
        }
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
            operand,
        } => can_materialize_holonomic_value_in_context(
            view, anchors, operand, visited, context, states,
        ),
        dae::ExpressionOperation::Binary { operator, lhs, rhs }
            if is_differentiable_binary(operator) || operator == dae::BinaryOperator::Power =>
        {
            can_materialize_holonomic_value_in_context(view, anchors, lhs, visited, context, states)
                && can_materialize_holonomic_value_in_context(
                    view, anchors, rhs, visited, context, states,
                )
        }
        dae::ExpressionOperation::Array(elements)
        | dae::ExpressionOperation::Call {
            arguments: elements,
            ..
        } => elements.iter().all(|element| {
            can_materialize_holonomic_value_in_context(
                view, anchors, element, visited, context, states,
            )
        }),
        dae::ExpressionOperation::Conditional(operands) => {
            super::super::parameter_conditionals::has_parameter_guards(view, context, operands)
                && super::super::parameter_conditionals::values(operands).all(|value| {
                    can_materialize_holonomic_value_in_context(
                        view, anchors, value, visited, context, states,
                    )
                })
        }
        dae::ExpressionOperation::Field { base, field } => context
            .projected_field(view, base, field)
            .is_some_and(|(projected, nested)| {
                can_materialize_holonomic_value_in_context(
                    view, anchors, projected, visited, &nested, states,
                )
            }),
        dae::ExpressionOperation::Index { base, subscripts } => {
            has_invariant_subscripts(view, subscripts)
                && can_materialize_holonomic_value_in_context(
                    view, anchors, base, visited, context, states,
                )
        }
        dae::ExpressionOperation::Builtin { builtin, arguments }
            if is_materializable_builtin(builtin) =>
        {
            arguments.iter().all(|argument| {
                can_materialize_holonomic_value_in_context(
                    view, anchors, argument, visited, context, states,
                )
            })
        }
        _ => false,
    }
}

fn materialize_derivative<'dae>(
    view: dae::DaeView<'dae>,
    anchors: &mut MaterializedAnchors<'_>,
    state: dae::StateId<'dae>,
    visited: &mut VisitMarks,
    context: &FunctionCallContext<'dae>,
    states: &mut Vec<u32>,
) -> bool {
    anchors
        .facts
        .derivative_definition(state.index())
        .and_then(|definition| view.expression_id(definition.expression as usize))
        .is_some_and(|definition| {
            can_materialize_holonomic_value_in_context(
                view, anchors, definition, visited, context, states,
            )
        })
}

fn materialize_algebraic<'dae>(
    view: dae::DaeView<'dae>,
    anchors: &mut MaterializedAnchors<'_>,
    algebraic: dae::AlgebraicId<'dae>,
    visited: &mut VisitMarks,
    context: &FunctionCallContext<'dae>,
    states: &mut Vec<u32>,
) -> bool {
    let facts = anchors.facts.algebraic_slot(algebraic.index());
    if let Some(block) = facts.auxiliary_block() {
        states.extend_from_slice(&block.state_anchors);
        return true;
    }
    if let Some(definition) = facts.component_definition() {
        return definition.leaves().into_iter().all(|leaf| {
            can_materialize_holonomic_value_in_context(
                view,
                anchors,
                view.expression_id(leaf as usize).unwrap(),
                visited,
                context,
                states,
            )
        });
    }
    if facts.is_zero_pinned() {
        return true;
    }
    facts
        .value_definition(view, algebraic)
        .is_some_and(|(definition, _)| {
            can_materialize_holonomic_value_in_context(
                view, anchors, definition, visited, context, states,
            )
        })
}

/// A coordinate whose value the parameters, event stores, or environment give: no state
/// enters the materialized value through it.
const fn is_known(coordinate: dae::CoordinateView<'_>) -> bool {
    super::super::differentiation::held_between_events(coordinate)
        || matches!(
            coordinate,
            dae::CoordinateView::Time | dae::CoordinateView::Input(_)
        )
}
