//! Reuse complete source dependency witnesses during one immutable facts pass.

use std::collections::BTreeMap;

use rumoca_eval_dae::FunctionCallContext;
use rumoca_ir_dae as dae;

use super::super::super::constraints::{
    CarriedWitnesses, DifferentiationFacts, FactRead, MaterializedAnchors, RootReads,
};
use super::super::tensor_expression::SourceValue;

/// The materialization proofs of one block-derivation pass over immutable
/// facts: every root's anchors are kept per source value, and every algebraic
/// and derivative coordinate a root reaches is proved once through the shared
/// [`MaterializedAnchors`] witnesses.
pub(in crate::dae_transform::auxiliary_blocks) struct MaterializedSources<'dae, 'facts> {
    pub(in crate::dae_transform::auxiliary_blocks) view: dae::DaeView<'dae>,
    pub(in crate::dae_transform::auxiliary_blocks) facts: &'facts DifferentiationFacts,
    witnesses: MaterializedAnchors<'facts>,
    call_anchors: BTreeMap<SourceValue, Option<Box<[u32]>>>,
    /// Per expression ordinal, the anchors [`Self::value_anchors`] already
    /// returned in the model context, with what its root walk read. A resumed
    /// pass keeps these answers wherever those reads still hold.
    model_anchors: Vec<Option<Box<ModelAnchors>>>,
}

struct ModelAnchors {
    anchors: Option<Box<[u32]>>,
    reads: RootReads,
}

/// One pass's witnesses and model-context answers, for the next pass of the
/// same facts collection.
pub(in crate::dae_transform::auxiliary_blocks) struct CarriedSources {
    witnesses: CarriedWitnesses,
    model_anchors: Vec<Option<Box<ModelAnchors>>>,
}

impl<'dae, 'facts> MaterializedSources<'dae, 'facts> {
    pub(in crate::dae_transform::auxiliary_blocks) fn new(
        view: dae::DaeView<'dae>,
        facts: &'facts DifferentiationFacts,
    ) -> Self {
        let mut slots = Vec::new();
        slots.resize_with(view.expression_count(), || None);
        Self::with_witnesses(view, facts, MaterializedAnchors::new(facts), slots)
    }

    /// A pass over `facts` that keeps the witnesses an earlier pass proved
    /// and whose reads `changed` leaves untouched, and every model-context
    /// answer whose root walk read neither a changed slot nor a dropped
    /// witness. Answers in a function-call context are not carried.
    pub(in crate::dae_transform::auxiliary_blocks) fn resume(
        view: dae::DaeView<'dae>,
        facts: &'facts DifferentiationFacts,
        carried: CarriedSources,
        changed: impl Fn(FactRead) -> bool,
    ) -> Self {
        let (witnesses, roots) = MaterializedAnchors::resume(facts, carried.witnesses, changed);
        let mut model_anchors = carried.model_anchors;
        for slot in &mut model_anchors {
            slot.take_if(|entry| !roots.holds(&entry.reads));
        }
        Self::with_witnesses(view, facts, witnesses, model_anchors)
    }

    fn with_witnesses(
        view: dae::DaeView<'dae>,
        facts: &'facts DifferentiationFacts,
        witnesses: MaterializedAnchors<'facts>,
        model_anchors: Vec<Option<Box<ModelAnchors>>>,
    ) -> Self {
        Self {
            view,
            facts,
            witnesses,
            call_anchors: BTreeMap::new(),
            model_anchors,
        }
    }

    pub(in crate::dae_transform::auxiliary_blocks) fn into_carried(self) -> CarriedSources {
        CarriedSources {
            witnesses: self.witnesses.into_carried(),
            model_anchors: self.model_anchors,
        }
    }

    pub(super) fn expression_is_zero(
        &mut self,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        self.witnesses
            .expression_is_zero(self.view, expression, context)
    }

    pub(in crate::dae_transform::auxiliary_blocks) fn state_anchors(
        &mut self,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> Option<&[u32]> {
        let context = context.scoped_to_expression(self.view, expression);
        if context.is_empty() {
            return self.value_anchors(expression.index());
        }
        let key = SourceValue::new(expression, &context);
        self.call_anchors
            .entry(key)
            .or_insert_with(|| {
                self.witnesses
                    .state_anchors_in_context(self.view, expression.index(), &context)
                    .map(Vec::into_boxed_slice)
            })
            .as_deref()
    }

    /// The anchors of a model-level expression, by index.
    pub(in crate::dae_transform::auxiliary_blocks) fn value_anchors(
        &mut self,
        expression: u32,
    ) -> Option<&[u32]> {
        let index = expression as usize;
        let expression = self.view.expression_id(index)?;
        let entry = self.model_anchors[index].get_or_insert_with(|| {
            let (anchors, reads) = self.witnesses.state_anchors_with_reads(
                self.view,
                expression,
                &FunctionCallContext::default(),
            );
            Box::new(ModelAnchors {
                anchors: anchors.map(Vec::into_boxed_slice),
                reads,
            })
        });
        entry.anchors.as_deref()
    }

    pub(in crate::dae_transform::auxiliary_blocks) fn can_materialize(
        &mut self,
        expression: u32,
    ) -> bool {
        if let Some(id) = self.view.expression_id(expression as usize)
            && let Some(node) = self.view.expression(id)
            && MaterializedAnchors::direct_value(&node.operation(), |_| {})
        {
            return true;
        }
        self.value_anchors(expression).is_some()
    }
}

#[cfg(test)]
mod tests;
