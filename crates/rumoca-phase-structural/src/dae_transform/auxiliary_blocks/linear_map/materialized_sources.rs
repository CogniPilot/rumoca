//! Reuse complete source dependency witnesses during one immutable facts pass.

use std::collections::BTreeMap;
use std::sync::Arc;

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
    call_anchors: BTreeMap<SourceValue, Option<Arc<[u32]>>>,
    /// Per expression ordinal, the anchors [`Self::value_anchors`] already
    /// returned in the model context, with what its root walk read. A resumed
    /// pass keeps these answers wherever those reads still hold.
    model_anchors: Vec<Option<ModelAnchors>>,
}

#[derive(Clone)]
struct ModelAnchors {
    anchors: Option<Arc<[u32]>>,
    reads: RootReads,
}

/// One pass's witnesses and model-context answers, for the next pass of the
/// same facts collection.
pub(in crate::dae_transform::auxiliary_blocks) struct CarriedSources {
    witnesses: CarriedWitnesses,
    model_anchors: Vec<Option<ModelAnchors>>,
}

impl<'dae, 'facts> MaterializedSources<'dae, 'facts> {
    pub(in crate::dae_transform::auxiliary_blocks) fn new(
        view: dae::DaeView<'dae>,
        facts: &'facts DifferentiationFacts,
    ) -> Self {
        Self::with_witnesses(view, facts, MaterializedAnchors::new(facts))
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
        let mut sources = Self::with_witnesses(view, facts, witnesses);
        sources.model_anchors = carried
            .model_anchors
            .into_iter()
            .map(|entry| entry.filter(|entry| roots.holds(&entry.reads)))
            .collect();
        sources
    }

    fn with_witnesses(
        view: dae::DaeView<'dae>,
        facts: &'facts DifferentiationFacts,
        witnesses: MaterializedAnchors<'facts>,
    ) -> Self {
        Self {
            view,
            facts,
            witnesses,
            call_anchors: BTreeMap::new(),
            model_anchors: vec![None; view.expression_count()],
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
    ) -> Option<Arc<[u32]>> {
        let context = context.scoped_to_expression(self.view, expression);
        if context.is_empty() {
            return self.value_anchors(expression.index());
        }
        let key = SourceValue::new(expression, &context);
        if let Some(anchors) = self.call_anchors.get(&key) {
            return anchors.clone();
        }
        let anchors = self
            .witnesses
            .state_anchors_in_context(self.view, expression.index(), &context)
            .map(Arc::from);
        self.call_anchors.insert(key, anchors.clone());
        anchors
    }

    /// The anchors of a model-level expression, by index.
    pub(in crate::dae_transform::auxiliary_blocks) fn value_anchors(
        &mut self,
        expression: u32,
    ) -> Option<Arc<[u32]>> {
        let index = expression as usize;
        if let Some(Some(entry)) = self.model_anchors.get(index) {
            return entry.anchors.clone();
        }
        let expression = self.view.expression_id(index)?;
        let context = FunctionCallContext::default();
        let (anchors, reads) = self
            .witnesses
            .state_anchors_with_reads(self.view, expression, &context);
        let anchors: Option<Arc<[u32]>> = anchors.map(Arc::from);
        self.model_anchors[index] = Some(ModelAnchors {
            anchors: anchors.clone(),
            reads,
        });
        anchors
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
