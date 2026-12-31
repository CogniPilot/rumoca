//! Identities and resource roots of one translation (SPEC_0040 FLAT-C06).

use std::sync::Arc;

use indexmap::IndexMap;
use rumoca_core::resource_roots::ResourceRoots;
use rumoca_core::{
    ComponentRefPart, ComponentReference, DefId, EnumerationDeclaration, Reference, Span,
};
use rumoca_ir_flat::PredefinedTypeIds;
use rustc_hash::FxHashMap;

use crate::translation_reads::TextFiles;

/// The declarations shared by structural evaluation and final binding evaluation.
/// Both the spelling index and the result literals come from the same ordered
/// enumeration declarations (MLS §4.9.5).
#[derive(Debug, Default)]
pub struct TranslationInventory {
    pub(crate) files: Option<ParameterFiles>,
    predefined: PredefinedTypeIds,
    pub(super) predefined_string: Option<DefId>,
    declarations: Arc<Declarations>,
}

#[derive(Debug)]
pub(crate) struct ParameterFiles {
    pub(crate) resources: ResourceRoots,
    pub(crate) text: TextFiles,
}

#[derive(Debug, Default)]
struct Declarations {
    enumerations: IndexMap<DefId, EnumerationDeclaration>,
    literals: FxHashMap<String, (DefId, (String, String))>,
}

impl TranslationInventory {
    pub fn new(
        resources: ResourceRoots,
        predefined: PredefinedTypeIds,
        predefined_string: Option<DefId>,
        enumerations: IndexMap<DefId, EnumerationDeclaration>,
    ) -> Self {
        let mut literals = FxHashMap::default();
        for (&id, declaration) in &enumerations {
            for literal in &declaration.literals {
                literals.insert(
                    format!("{}.{literal}", declaration.name),
                    (id, (declaration.name.clone(), literal.clone())),
                );
            }
        }
        Self {
            files: Some(ParameterFiles {
                resources,
                text: TextFiles::default(),
            }),
            predefined,
            predefined_string,
            declarations: Arc::new(Declarations {
                enumerations,
                literals,
            }),
        }
    }

    /// A closed expression can use typed literals and pure text functions.
    /// A fixed String containing a file name does not fix the file contents.
    pub fn without_files(&self) -> Self {
        Self {
            files: None,
            predefined: self.predefined,
            predefined_string: self.predefined_string,
            declarations: Arc::clone(&self.declarations),
        }
    }

    pub fn enumerations(&self) -> &IndexMap<DefId, EnumerationDeclaration> {
        &self.declarations.enumerations
    }

    pub fn predefined_types(&self) -> PredefinedTypeIds {
        self.predefined
    }

    pub(crate) fn paths(&self) -> impl Iterator<Item = &str> {
        self.declarations.literals.keys().map(String::as_str)
    }

    pub(crate) fn literal(&self, name: &str) -> Option<&(String, String)> {
        self.declarations
            .literals
            .get(name)
            .map(|(_, identity)| identity)
    }

    pub(super) fn reference(&self, kind: &str, literal: &str, span: Span) -> Option<Reference> {
        let path = format!("{kind}.{literal}");
        let &(def_id, (ref declared, ref name)) = self.declarations.literals.get(&path)?;
        if declared != kind || name != literal {
            return None;
        }
        let component = ComponentReference::construct(
            false,
            span,
            vec![ComponentRefPart {
                ident: name.clone(),
                span,
                subs: Vec::new(),
                def_id,
            }],
        )
        .ok()?;
        Some(Reference::with_component_reference(path, component))
    }
}
