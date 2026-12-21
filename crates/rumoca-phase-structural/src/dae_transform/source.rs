use rumoca_ir_dae as dae;

use super::constraints::DifferentiationFacts;
use super::demotion_bounds::DemotionRowBounds;

/// One immutable candidate-round source and the facts collected from it.
pub(super) struct ReductionSource<'model> {
    model: &'model dae::Dae,
    facts: DifferentiationFacts,
    pub(super) demotion_rows: DemotionRowBounds,
}

/// The facts of a [`ReductionSource`] detached from its model, so that the
/// next pass over the same model takes them instead of collecting them again.
/// They are a function of the model alone.
pub(super) struct SourceFacts {
    facts: DifferentiationFacts,
    demotion_rows: DemotionRowBounds,
}

impl<'model> ReductionSource<'model> {
    pub(super) fn new(model: &'model dae::Dae) -> Self {
        Self {
            model,
            facts: model.inspect(DifferentiationFacts::collect),
            demotion_rows: model.inspect(DemotionRowBounds::collect),
        }
    }

    /// The source of `model`, taking `collected` when it holds the facts of
    /// this same model, and collecting them otherwise.
    pub(super) fn resume(model: &'model dae::Dae, collected: Option<SourceFacts>) -> Self {
        match collected {
            Some(SourceFacts {
                facts,
                demotion_rows,
            }) => Self {
                model,
                facts,
                demotion_rows,
            },
            None => Self::new(model),
        }
    }

    pub(super) fn into_facts(self) -> SourceFacts {
        SourceFacts {
            facts: self.facts,
            demotion_rows: self.demotion_rows,
        }
    }

    pub(super) const fn model(&self) -> &'model dae::Dae {
        self.model
    }

    pub(super) fn inspect<R>(
        &self,
        inspect: impl for<'dae> FnOnce(dae::DaeView<'dae>, &DifferentiationFacts) -> R,
    ) -> R {
        self.model.inspect(|view| inspect(view, &self.facts))
    }
}
