//! The one way to read the scope an instance or modification was written in.
//!
//! An instance carries the scope its declaration was written in, which is a
//! lexical class, and the scopes its modifier binding and attributes were
//! written in (MLS §7.2.4). A modification value carries the scope it was
//! written in. Readers go through [`ScopeView`] and the accessors below, so
//! the stored form of those fields is read in this module only.

use crate::{ClassDef, ClassDefIndex, InstanceData, ModificationValue, QualifiedName};

/// How a reader sees one scope.
#[derive(Clone, Copy, Debug)]
pub enum ScopeView<'a> {
    /// A lexical class, by its qualified name.
    Lexical(&'a QualifiedName),
    /// The scope a modifier binding, attribute or modification was written
    /// in, by its path. Usually a class body Instantiate built, but an
    /// inherited attribute or one from a type definition is written in a
    /// lexical class, and the stored path does not yet say which.
    Written(&'a QualifiedName),
}

impl<'a> ScopeView<'a> {
    /// The scope's path: a lexical class's name, or a body's instance path.
    /// Names built under the scope start from it.
    pub fn path(self) -> &'a QualifiedName {
        match self {
            Self::Lexical(path) | Self::Written(path) => path,
        }
    }

    /// The class definition the scope's path names.
    ///
    /// A written scope is looked up by its path as a class name, so a body
    /// whose path happens to spell a class resolves as that class. That is
    /// the existing behaviour, kept here in one place.
    pub fn class_def<'tree>(self, class_index: &ClassDefIndex<'tree>) -> Option<&'tree ClassDef> {
        class_index.get_by_qualified_name(&self.path().to_flat_string())
    }
}

impl InstanceData {
    /// The lexical class the instance's declaration was written in.
    pub fn declaration_scope(&self) -> Option<ScopeView<'_>> {
        self.declaration_source_scope
            .as_ref()
            .map(ScopeView::Lexical)
    }

    /// The scope the instance's modifier binding was written in.
    pub fn binding_scope(&self) -> Option<ScopeView<'_>> {
        self.binding_source_scope.as_ref().map(ScopeView::Written)
    }

    /// The scope the instance's `attribute` modifier was written in.
    pub fn attribute_scope(&self, attribute: &str) -> Option<ScopeView<'_>> {
        self.attribute_source_scopes
            .get(attribute)
            .map(ScopeView::Written)
    }

    /// Every attribute modifier of the instance with the scope it was written
    /// in, in declaration order.
    pub fn attribute_scopes(&self) -> impl Iterator<Item = (&String, ScopeView<'_>)> {
        self.attribute_source_scopes
            .iter()
            .map(|(attribute, scope)| (attribute, ScopeView::Written(scope)))
    }
}

impl ModificationValue {
    /// The scope the modification was written in.
    pub fn written_scope(&self) -> Option<ScopeView<'_>> {
        self.source_scope.as_ref().map(ScopeView::Written)
    }
}
