//! The scope a declaration, binding, attribute or modification was written in.
//!
//! An instance records the class its declaration was written in, and the
//! scope its modifier binding and attributes were written in (MLS §7.2.4); a
//! modification value records the scope it was written in. A written scope is
//! one of three things, and [`SourceScope`] says which: the root model before
//! Instantiate has built it, a class body Instantiate built, or a lexical
//! class with no body, such as a type definition or a class holding an
//! `extends` modifier.
//!
//! Names are built under a scope from its path. [`ScopePaths`] gives that
//! path and [`scope_path`] renders a scope with it. Flatten's scope index
//! answers the same three cases with borrowed paths, because it looks scopes
//! up for every component; both refuse a scope they cannot place.

use rumoca_core::{DefId, InstanceId};
use serde::{Deserialize, Serialize};

use crate::{
    AstIndexMap, ClassDef, ClassTree, InstanceData, InstanceOverlay, ModificationValue,
    QualifiedName,
};

/// A class body Instantiate built. Its own type, so a component's id cannot
/// be passed where its body is meant: the two share a path but not an id.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct BodyId(pub InstanceId);

/// Where a binding, attribute or modification was written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum SourceScope {
    /// The root model, written before any body exists. Renders as the empty
    /// path, which is the root body's path.
    Root,
    /// A class body Instantiate built.
    Occurrence(BodyId),
    /// A lexical class with no body of its own here.
    Lexical(DefId),
}

/// A scope [`ScopePaths`] could not render: a body or class it does not
/// know. That is a fault in whoever wrote the scope, never a reason to read
/// another scope instead.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct UnknownScope(pub SourceScope);

impl std::fmt::Display for UnknownScope {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.0 {
            SourceScope::Root => write!(f, "the root scope has no path"),
            SourceScope::Occurrence(BodyId(id)) => {
                write!(f, "no class body has instance id {}", id.0)
            }
            SourceScope::Lexical(def_id) => write!(f, "no class has definition id {}", def_id.0),
        }
    }
}

impl std::error::Error for UnknownScope {}

/// Answers which path a body or class has.
pub trait ScopePaths {
    /// The instance path of the body with this id.
    fn body_path(&self, body: BodyId) -> Option<QualifiedName>;
    /// The qualified name of the class with this definition id.
    fn class_path(&self, class: DefId) -> Option<QualifiedName>;
}

/// The path names are built under in `scope`.
pub fn scope_path(
    paths: &(impl ScopePaths + ?Sized),
    scope: SourceScope,
) -> Result<QualifiedName, UnknownScope> {
    match scope {
        SourceScope::Root => Some(QualifiedName::default()),
        SourceScope::Occurrence(body) => paths.body_path(body),
        SourceScope::Lexical(class) => paths.class_path(class),
    }
    .ok_or(UnknownScope(scope))
}

/// The qualified name of every class in a tree, by definition id, built from
/// how the classes nest.
#[derive(Debug, Clone, Default)]
pub struct ClassPaths {
    paths: AstIndexMap<DefId, QualifiedName>,
}

impl ClassPaths {
    /// Every class of `tree` that has a definition id.
    pub fn from_tree(tree: &ClassTree) -> Self {
        let mut paths = Self::default();
        let mut path = Vec::new();
        paths.collect(&tree.definitions.classes, &mut path);
        paths
    }

    fn collect(
        &mut self,
        classes: &AstIndexMap<String, ClassDef>,
        path: &mut Vec<(String, Vec<i64>)>,
    ) {
        for class in classes.values() {
            path.push((class.name.text.to_string(), Vec::new()));
            if let Some(def_id) = class.def_id {
                self.paths.insert(
                    def_id,
                    QualifiedName {
                        parts: path.clone(),
                    },
                );
            }
            self.collect(&class.classes, path);
            let _ = path.pop();
        }
    }

    /// The qualified name of the class with this definition id.
    pub fn get(&self, class: DefId) -> Option<&QualifiedName> {
        self.paths.get(&class)
    }
}

/// Scope paths of a finished instance tree: each body is a class occurrence
/// of the overlay, each lexical class a class of the tree.
#[derive(Debug, Clone, Default)]
pub struct InstanceScopePaths {
    bodies: AstIndexMap<BodyId, QualifiedName>,
    classes: ClassPaths,
}

impl InstanceScopePaths {
    pub fn new(tree: &ClassTree, overlay: &InstanceOverlay) -> Self {
        Self {
            bodies: overlay
                .classes
                .iter()
                .map(|(id, class)| (BodyId(*id), class.qualified_name.clone()))
                .collect(),
            classes: ClassPaths::from_tree(tree),
        }
    }

    /// The flat name of the path `scope` names.
    pub fn flat_name(&self, scope: SourceScope) -> Result<String, UnknownScope> {
        scope_path(self, scope).map(|path| path.to_flat_string())
    }
}

impl ScopePaths for InstanceScopePaths {
    fn body_path(&self, body: BodyId) -> Option<QualifiedName> {
        self.bodies.get(&body).cloned()
    }

    fn class_path(&self, class: DefId) -> Option<QualifiedName> {
        self.classes.get(class).cloned()
    }
}

impl InstanceData {
    /// The class the instance's declaration was written in.
    pub fn declaration_scope(&self) -> Option<DefId> {
        self.declaration_source_scope
    }

    /// The scope the instance's modifier binding was written in.
    pub fn binding_scope(&self) -> Option<SourceScope> {
        self.binding_source_scope
    }

    /// The scope the instance's `attribute` modifier was written in.
    pub fn attribute_scope(&self, attribute: &str) -> Option<SourceScope> {
        self.attribute_source_scopes.get(attribute).copied()
    }

    /// Every attribute modifier of the instance with the scope it was written
    /// in, in declaration order.
    pub fn attribute_scopes(&self) -> impl Iterator<Item = (&String, SourceScope)> {
        self.attribute_source_scopes
            .iter()
            .map(|(attribute, scope)| (attribute, *scope))
    }
}

impl ModificationValue {
    /// The scope the modification was written in.
    pub fn written_scope(&self) -> Option<SourceScope> {
        self.source_scope
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Knows one body, at `outer`, and no class.
    struct OneBody;

    impl ScopePaths for OneBody {
        fn body_path(&self, body: BodyId) -> Option<QualifiedName> {
            (body == BodyId(InstanceId(1))).then(|| QualifiedName::from_ident("outer"))
        }

        fn class_path(&self, _class: DefId) -> Option<QualifiedName> {
            None
        }
    }

    #[test]
    fn an_unknown_body_is_an_error_not_another_scope() {
        let unknown = SourceScope::Occurrence(BodyId(InstanceId(2)));
        assert_eq!(scope_path(&OneBody, unknown), Err(UnknownScope(unknown)));
        let class = SourceScope::Lexical(DefId::new(7));
        assert_eq!(scope_path(&OneBody, class), Err(UnknownScope(class)));
    }

    #[test]
    fn known_scopes_render_their_own_path() {
        let body = SourceScope::Occurrence(BodyId(InstanceId(1)));
        assert_eq!(
            scope_path(&OneBody, body),
            Ok(QualifiedName::from_ident("outer"))
        );
        assert_eq!(
            scope_path(&OneBody, SourceScope::Root),
            Ok(QualifiedName::new())
        );
    }
}
