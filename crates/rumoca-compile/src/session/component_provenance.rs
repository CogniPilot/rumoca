//! On-request class provenance of a model's component instances.

use super::{InstantiatedModelOutcome, PhaseInstruments, instantiate_phase};
use rumoca_ir_ast as ast;
use rumoca_phase_instantiate::InstantiateOptions;

/// The class provenance of every component instance of `model_name`
/// (`rumoca_phase_instantiate::component_provenance`), instantiating the model
/// in `tree` through the compile's instantiate phase. Nothing in a compile
/// computes it; a caller that wants it asks here, with the resolved tree of
/// its compile.
pub fn component_provenance(
    tree: &ast::ClassTree,
    model_name: &str,
) -> Result<Vec<ast::ComponentProvenance>, String> {
    match instantiate_phase(
        tree,
        model_name,
        InstantiateOptions::default(),
        PhaseInstruments::UNCACHED_PIPELINE,
    ) {
        InstantiatedModelOutcome::Success(overlay) => Ok(
            rumoca_phase_instantiate::component_provenance(tree, &overlay),
        ),
        InstantiatedModelOutcome::NeedsInner { missing_inners, .. } => Err(format!(
            "{model_name} needs inner declarations: {}",
            missing_inners.join(", ")
        )),
        InstantiatedModelOutcome::Error(error) => {
            Err(format!("{model_name} failed in Instantiate: {error}"))
        }
    }
}

use rumoca_core::DefId;

/// A read-only view of a typed overlay and its owning declaration index.
pub struct ComponentClasses<'a> {
    index: ast::ClassDefIndex<'a>,
    overlay: &'a ast::InstanceOverlay,
}

impl<'a> ComponentClasses<'a> {
    pub(super) fn new(tree: &'a ast::ClassTree, overlay: &'a ast::InstanceOverlay) -> Self {
        Self {
            index: ast::ClassDefIndex::from_tree(tree),
            overlay,
        }
    }

    pub fn declarations(&self) -> &ast::ClassDefIndex<'a> {
        &self.index
    }

    /// Visit each enabled instance with its effective type and transitive bases.
    pub fn visit(&self, visit: impl FnMut(&ast::QualifiedName, DefId, &[DefId])) {
        rumoca_phase_instantiate::visit_component_classes(&self.index, self.overlay, visit);
    }
}
