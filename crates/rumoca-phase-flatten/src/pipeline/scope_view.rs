//! The one way Flatten reads an instance's scope fields.
//!
//! An instance carries the scope its declaration was written in, which is a
//! lexical class, and the scopes its modifier binding and attributes were
//! written in, which are class bodies Instantiate built (MLS §7.2.4). Every
//! reader goes through [`ScopeView`] and the accessors below, so the stored
//! form of those fields is read in this module only.

use rumoca_ir_ast as ast;

/// How a reader sees one scope.
#[derive(Clone, Copy, Debug)]
pub(crate) enum ScopeView<'a> {
    /// A lexical class, by its qualified name.
    Lexical(&'a ast::QualifiedName),
    /// The scope a modifier binding or attribute was written in, by its path.
    /// Usually a class body Instantiate built, but an inherited attribute or
    /// one from a type definition is written in a lexical class, and the
    /// stored path does not yet say which.
    Written(&'a ast::QualifiedName),
}

impl<'a> ScopeView<'a> {
    /// The scope's path: a lexical class's name, or a body's instance path.
    /// Names built under the scope start from it.
    pub(crate) fn path(self) -> &'a ast::QualifiedName {
        match self {
            Self::Lexical(path) | Self::Written(path) => path,
        }
    }

    /// The class definition the scope's path names.
    ///
    /// A written scope is looked up by its path as a class name, so a body
    /// whose path happens to spell a class resolves as that class. That is
    /// the existing behaviour, kept here in one place.
    pub(crate) fn class_def<'tree>(
        self,
        class_index: &ast::ClassDefIndex<'tree>,
    ) -> Option<&'tree ast::ClassDef> {
        class_index.get_by_qualified_name(&self.path().to_flat_string())
    }
}

/// The lexical class the instance's declaration was written in.
pub(crate) fn declaration_scope(instance: &ast::InstanceData) -> Option<ScopeView<'_>> {
    instance
        .declaration_source_scope
        .as_ref()
        .map(ScopeView::Lexical)
}

/// The scope the instance's modifier binding was written in.
pub(crate) fn binding_scope(instance: &ast::InstanceData) -> Option<ScopeView<'_>> {
    instance
        .binding_source_scope
        .as_ref()
        .map(ScopeView::Written)
}

/// The scope the instance's `attribute` modifier was written in.
pub(crate) fn attribute_scope<'a>(
    instance: &'a ast::InstanceData,
    attribute: &str,
) -> Option<ScopeView<'a>> {
    instance
        .attribute_source_scopes
        .get(attribute)
        .map(ScopeView::Written)
}

/// Every attribute modifier of the instance with the scope it was written in,
/// in declaration order.
pub(crate) fn attribute_scopes(
    instance: &ast::InstanceData,
) -> impl Iterator<Item = (&String, ScopeView<'_>)> {
    instance
        .attribute_source_scopes
        .iter()
        .map(|(attribute, scope)| (attribute, ScopeView::Written(scope)))
}
