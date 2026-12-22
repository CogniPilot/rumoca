//! The model a reduction is currently working on, held together with the
//! facts collected from it and the incidence built for it.

use rumoca_ir_dae as dae;

use crate::incidence::ReusableIncidence;

use super::source::{ReductionSource, SourceFacts};

/// The reduced model, if any (otherwise the original), the facts of the last
/// pass over it, and the incidence the step that made it current built for it.
/// Every setter that changes the model drops the facts and takes the new
/// model's incidence with it, facts are kept only by [`Self::with_source`]
/// from a source over this model, so neither outlives the model it describes.
pub(super) struct CurrentModel {
    reduced: Option<dae::Dae>,
    collected: Option<SourceFacts>,
    incidence: Option<ReusableIncidence>,
}

impl CurrentModel {
    /// `incidence`, when given, is the incidence of the model this makes
    /// current: `reduced`, else the original.
    pub(super) fn new(reduced: Option<dae::Dae>, incidence: Option<ReusableIncidence>) -> Self {
        Self {
            reduced,
            collected: None,
            incidence,
        }
    }

    pub(super) fn is_reduced(&self) -> bool {
        self.reduced.is_some()
    }

    /// Makes `model` current; `incidence`, when given, is its incidence.
    pub(super) fn replace(&mut self, model: dae::Dae, incidence: Option<ReusableIncidence>) {
        self.collected = None;
        self.incidence = incidence;
        self.reduced = Some(model);
    }

    /// Falls back to the original model, returning the reduced one.
    pub(super) fn take_reduced(&mut self) -> Option<dae::Dae> {
        self.collected = None;
        self.incidence = None;
        self.reduced.take()
    }

    /// Runs `pass` over a source of the current model, built from the facts
    /// of the last pass over it when there was one, and with its incidence
    /// when known, and keeps its facts for the next.
    pub(super) fn with_source<R>(
        &mut self,
        original: &dae::Dae,
        pass: impl FnOnce(&ReductionSource<'_>, Option<&ReusableIncidence>) -> R,
    ) -> R {
        let source = ReductionSource::resume(
            self.reduced.as_ref().unwrap_or(original),
            self.collected.take(),
        );
        let result = pass(&source, self.incidence.as_ref());
        self.collected = Some(source.into_facts());
        result
    }

    #[cfg(test)]
    pub(super) fn incidence(&self) -> Option<&ReusableIncidence> {
        self.incidence.as_ref()
    }

    #[cfg(test)]
    pub(super) fn current<'a>(&'a self, original: &'a dae::Dae) -> &'a dae::Dae {
        self.reduced.as_ref().unwrap_or(original)
    }
}
