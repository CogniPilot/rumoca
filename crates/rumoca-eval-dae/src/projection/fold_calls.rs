//! A root fold carry has one edge per scalar and activation, regardless of
//! the point reading it. A helper may read an entire matrix at every point
//! but take just one varying row from a second argument.
use std::sync::Arc;

use super::{Activation, FunctionParameterDependency as Dependency, Projection, dae};

const MIN_READS: usize = 64;

#[derive(Debug)]
pub(super) struct ProjectedCall {
    call: u32,
    activation: Activation,
    summary: Arc<[Dependency]>,
    remaining: Arc<[Dependency]>,
}

impl<'dae> Projection<'_, 'dae> {
    /// Only a successful walk in the current edge recording can omit edges.
    /// A fragment, a new source node or a changed Integer specialization
    /// starts with a different recording or a different summary.
    pub(super) fn remaining_reads(
        &self,
        call: dae::ExprId<'dae>,
        summary: &Arc<[Dependency]>,
    ) -> Option<Arc<[Dependency]>> {
        if summary.len() < MIN_READS || self.omitted.is_some() {
            return None;
        }
        if !matches!(
            self.function_frames.last(),
            Some(super::FunctionFrame::Summary { .. })
        ) {
            return None;
        }
        let graph = &self.function_summary_captures.last()?.folds;
        let proof = graph.projected_call()?;
        (proof.call == call.index()
            && self.activation == proof.activation
            && Arc::ptr_eq(summary, &proof.summary))
        .then(|| Arc::clone(&proof.remaining))
    }

    pub(super) fn remember_root_reads(
        &mut self,
        call: dae::ExprId<'dae>,
        arguments: &[dae::ExprId<'dae>],
        summary: &Arc<[Dependency]>,
    ) {
        if summary.len() < MIN_READS || self.omitted.is_some() {
            return;
        }
        #[cfg(test)]
        if self.cache.uncached_fold_reference || self.cache.uncached_parameter_fragments {
            return;
        }
        let Some(super::FunctionFrame::Summary { function, .. }) = self.function_frames.last()
        else {
            return;
        };
        let Some(capture) = self.function_summary_captures.last_mut() else {
            return;
        };
        let Some(destination) = capture.folds.active_call_slot() else {
            return;
        };
        let roots = arguments
            .iter()
            .map(|&argument| is_root_carry(self.view, *function, argument))
            .collect::<Vec<_>>();
        if !roots.iter().any(|&root| root) {
            return;
        }
        let remaining = summary
            .iter()
            .filter(|read| match read {
                Dependency::Scalar { parameter, .. } => !roots[*parameter as usize],
                Dependency::RecordField { .. } => true,
            })
            .cloned()
            .collect::<Vec<_>>();
        *destination = Some(ProjectedCall {
            call: call.index(),
            activation: self.activation,
            summary: Arc::clone(summary),
            remaining: remaining.into(),
        });
    }
}

fn is_root_carry<'dae>(
    view: dae::DaeView<'dae>,
    caller: dae::FunctionId<'dae>,
    expression: dae::ExprId<'dae>,
) -> bool {
    let value = super::indexed_write_fold::transparent(view, expression);
    let (dae::ExpressionOperation::FunctionFoldParameter { fold, .. }
    | dae::ExpressionOperation::FunctionFoldOutput { fold, .. }) =
        view.expression(value).unwrap().operation()
    else {
        return false;
    };
    fold.function() == caller
        && view
            .domain(view.function_fold(fold).unwrap().domain())
            .unwrap()
            .parent()
            .is_none()
}
