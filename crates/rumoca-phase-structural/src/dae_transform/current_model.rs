//! The model a reduction is currently working on, held together with the
//! facts collected from it.

use rumoca_ir_dae as dae;

use super::source::{ReductionSource, SourceFacts};

/// The reduced model, if any (otherwise the original), and the facts of the
/// last pass over it. Every setter that changes the model drops the facts, and
/// facts are kept only by [`Self::with_source`] from a source over this
/// model, so facts never outlive the model they were collected from.
pub(super) struct CurrentModel {
    reduced: Option<dae::Dae>,
    collected: Option<SourceFacts>,
}

impl CurrentModel {
    pub(super) fn new(reduced: Option<dae::Dae>) -> Self {
        Self {
            reduced,
            collected: None,
        }
    }

    pub(super) fn is_reduced(&self) -> bool {
        self.reduced.is_some()
    }

    /// Makes `model` current.
    pub(super) fn replace(&mut self, model: dae::Dae) {
        self.collected = None;
        self.reduced = Some(model);
    }

    /// Falls back to the original model, returning the reduced one.
    pub(super) fn take_reduced(&mut self) -> Option<dae::Dae> {
        self.collected = None;
        self.reduced.take()
    }

    /// Runs `pass` over a source of the current model, built from the facts
    /// of the last pass over it when there was one, and keeps its facts for
    /// the next.
    pub(super) fn with_source<R>(
        &mut self,
        original: &dae::Dae,
        pass: impl FnOnce(&ReductionSource<'_>) -> R,
    ) -> R {
        let source = ReductionSource::resume(
            self.reduced.as_ref().unwrap_or(original),
            self.collected.take(),
        );
        let result = pass(&source);
        self.collected = Some(source.into_facts());
        result
    }

    #[cfg(test)]
    pub(super) fn current<'a>(&'a self, original: &'a dae::Dae) -> &'a dae::Dae {
        self.reduced.as_ref().unwrap_or(original)
    }
}
