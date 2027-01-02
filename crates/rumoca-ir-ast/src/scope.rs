//! Scope tree for name lookup (MLS §5.3).
//!
//! This module provides the ScopeTree for tracking name visibility
//! and performing name lookup during semantic analysis.

use crate::AstIndexMap as IndexMap;
use rumoca_core::{ComponentPath, DefId, ScopeId};
use serde::{Deserialize, Serialize};

/// Effective visibility of one inherited name in a class scope.
///
/// Ambiguity is distinct from absence: lookup must stop at the class boundary
/// without selecting a declaration or falling through to an enclosing scope.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum InheritedMember {
    Unique(DefId),
    Ambiguous,
}

impl InheritedMember {
    fn candidate(self, exclude: Option<DefId>) -> Option<DefId> {
        match self {
            Self::Unique(id) if Some(id) != exclude => Some(id),
            Self::Unique(_) | Self::Ambiguous => None,
        }
    }
}

/// How the first name in a lexical lookup was exposed (MLS §5.3.1).
/// Two imports can denote the same declaration through different packages.
pub enum LookupOrigin<'a> {
    Member(ScopeId),
    Import(&'a Import),
    Predefined,
}

/// MLS §5.3: Scope tree for name lookup.
///
/// The scope tree tracks the hierarchical structure of scopes and
/// provides name lookup functionality.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ScopeTree {
    /// All scopes indexed by ScopeId.
    scopes: Vec<Scope>,
    /// Predefined names that remain visible at an encapsulated boundary.
    #[serde(default)]
    predefined_members: IndexMap<ComponentPath, DefId>,
}

impl ScopeTree {
    /// Create a new scope tree with a global scope.
    pub fn new() -> Self {
        let mut tree = Self::default();
        tree.scopes.push(Scope {
            kind: ScopeKind::Global,
            parent: None,
            members: IndexMap::default(),
            imports: Vec::new(),
            inherited_members: IndexMap::default(),
        });
        tree
    }

    /// Get the global scope.
    pub fn global(&self) -> ScopeId {
        ScopeId::GLOBAL
    }

    /// Create a new child scope.
    pub fn create_scope(&mut self, parent: ScopeId, kind: ScopeKind) -> ScopeId {
        let id = ScopeId::new(self.scopes.len() as u32);
        self.scopes.push(Scope {
            kind,
            parent: Some(parent),
            members: IndexMap::default(),
            imports: Vec::new(),
            inherited_members: IndexMap::default(),
        });
        id
    }

    /// Get a scope by its ScopeId.
    pub fn get(&self, id: ScopeId) -> Option<&Scope> {
        self.scopes.get(id.index() as usize)
    }

    /// Get a mutable reference to a scope.
    pub fn get_mut(&mut self, id: ScopeId) -> Option<&mut Scope> {
        self.scopes.get_mut(id.index() as usize)
    }

    /// Add a member to a scope.
    pub fn add_member(&mut self, scope: ScopeId, name: ComponentPath, def_id: DefId) {
        if let Some(s) = self.get_mut(scope) {
            s.members.insert(name, def_id);
        }
    }

    /// Register a predefined name in the global scope and in the restricted
    /// fallback used at encapsulated boundaries (MLS §5.3.1).
    pub fn add_predefined_member(&mut self, name: ComponentPath, def_id: DefId) {
        self.predefined_members.insert(name.clone(), def_id);
        self.add_member(ScopeId::GLOBAL, name, def_id);
    }

    /// Return the exact declaration identity registered for a predefined name.
    ///
    /// Unlike ordinary global lookup, this query cannot be changed by a
    /// source declaration that shadows the same spelling.
    pub fn predefined_member(&self, name: &ComponentPath) -> Option<DefId> {
        self.predefined_members.get(name).copied()
    }

    /// Replace every import visible directly in one source scope.
    ///
    /// Resolve constructs the complete import set for a class before publishing
    /// it. Replacing the set makes repeated inheritance/import fixed-point
    /// rounds idempotent: no consumer can observe duplicate or half-resolved
    /// import clauses.
    pub fn set_imports(&mut self, scope: ScopeId, imports: Vec<Import>) {
        if let Some(s) = self.get_mut(scope) {
            s.imports = imports;
        }
    }

    /// Replace the effective inherited-member view for a class scope.
    ///
    /// A present `InheritedMember::Ambiguous` value records an ambiguous
    /// inherited name. Lookup stops at that scope rather than selecting an
    /// arbitrary base declaration or continuing to an unrelated enclosing
    /// declaration.
    pub fn set_inherited_members(
        &mut self,
        scope: ScopeId,
        members: IndexMap<ComponentPath, InheritedMember>,
    ) {
        if let Some(s) = self.get_mut(scope) {
            s.inherited_members = members;
        }
    }

    /// Look up a name in a scope, searching parent scopes if not found.
    ///
    /// MLS §5.3.1: Name lookup starts in the current scope and proceeds
    /// to enclosing scopes until the name is found or global scope is reached.
    pub fn lookup(&self, scope: ScopeId, name: &ComponentPath) -> Option<DefId> {
        self.lookup_excluding(scope, name, None)
    }

    /// Look up a name only in the given scope (no parent search).
    pub fn lookup_local(&self, scope: ScopeId, name: &ComponentPath) -> Option<DefId> {
        self.get(scope).and_then(|s| s.members.get(name).copied())
    }

    /// Look up one member within exactly one class scope.
    ///
    /// Qualified-name traversal uses this operation after the container has
    /// already been resolved to a `DefId`. It must not walk to a parent scope:
    /// an absent `A.b` cannot resolve to an unrelated `b` enclosing `A`.
    pub fn lookup_member(&self, scope: ScopeId, name: &ComponentPath) -> Option<DefId> {
        let scope = self.get(scope)?;
        if let Some(def_id) = scope.members.get(name) {
            return Some(*def_id);
        }
        scope.inherited_members.get(name)?.candidate(None)
    }

    /// Construct the unambiguous declaration view owned by one class scope.
    ///
    /// Direct declarations hide inherited declarations of the same name;
    /// ambiguous inherited names are deliberately absent. Imports are lexical
    /// conveniences and are not re-exported as package members (MLS §13.2.2).
    pub fn effective_members(&self, scope: ScopeId) -> IndexMap<ComponentPath, DefId> {
        let Some(scope) = self.get(scope) else {
            return IndexMap::default();
        };
        let mut members = scope
            .inherited_members
            .iter()
            .filter_map(|(name, member)| match member {
                InheritedMember::Unique(def_id) => Some((name.clone(), *def_id)),
                InheritedMember::Ambiguous => None,
            })
            .collect::<IndexMap<_, _>>();
        members.extend(
            scope
                .members
                .iter()
                .map(|(name, def_id)| (name.clone(), *def_id)),
        );
        members
    }

    /// Whether `target` is declared directly in `scope`.
    ///
    /// This identity query lets post-resolution checks use `DefId` directly
    /// instead of reconstructing a member name from rendered source text.
    pub fn declares(&self, scope: ScopeId, target: DefId) -> bool {
        self.get(scope)
            .is_some_and(|scope| scope.members.values().any(|def_id| *def_id == target))
    }

    /// Look up a name, optionally excluding a specific DefId from results.
    ///
    /// This is used for extends resolution where we don't want a class to find itself.
    /// If the lookup would return the excluded DefId, continue searching parent scopes.
    ///
    /// Pass `None` for `exclude` to perform a normal lookup without exclusion.
    pub fn lookup_excluding(
        &self,
        scope: ScopeId,
        name: &ComponentPath,
        exclude: Option<DefId>,
    ) -> Option<DefId> {
        self.lookup_with_member_scope(scope, name, exclude)
            .map(|(definition, _)| definition)
    }

    /// Return the declaration and the scope whose member was selected.
    /// An import or predefined name exposes a declaration without inheriting
    /// an enclosing occurrence. Use the same precedence and boundaries as
    /// ordinary lookup, including ambiguous inherited names (MLS §5.3.1).
    pub fn lookup_with_member_scope(
        &self,
        scope: ScopeId,
        name: &ComponentPath,
        exclude: Option<DefId>,
    ) -> Option<(DefId, Option<ScopeId>)> {
        self.lookup_with_origin(scope, name, exclude)
            .map(|(id, origin)| {
                let owner = match origin {
                    LookupOrigin::Member(owner) => Some(owner),
                    LookupOrigin::Import(_) | LookupOrigin::Predefined => None,
                };
                (id, owner)
            })
    }

    /// Keep the selected import with the declaration without repeating lookup.
    pub fn lookup_with_origin(
        &self,
        scope: ScopeId,
        name: &ComponentPath,
        exclude: Option<DefId>,
    ) -> Option<(DefId, LookupOrigin<'_>)> {
        let mut current = Some(scope);

        while let Some(scope_id) = current {
            let Some(s) = self.get(scope_id) else {
                break;
            };

            // Check direct members (skip if it matches the excluded DefId)
            let member_result = s
                .members
                .get(name)
                .copied()
                .filter(|&id| exclude.is_none_or(|ex| id != ex));
            if let Some(id) = member_result {
                return Some((id, LookupOrigin::Member(scope_id)));
            }

            // Check imports (skip if it matches the excluded DefId)
            let import_result = s
                .imports
                .iter()
                .find_map(|import| import.resolves(name).map(|id| (id, import)))
                .filter(|&(id, _)| Some(id) != exclude);
            if let Some((id, import)) = import_result {
                return Some((id, LookupOrigin::Import(import)));
            }

            if let Some(inherited) = s.inherited_members.get(name) {
                return inherited
                    .candidate(exclude)
                    .map(|id| (id, LookupOrigin::Member(scope_id)));
            }

            // MLS §5.3.1: an encapsulated boundary exposes predefined names,
            // but neither enclosing scopes nor arbitrary top-level classes.
            if s.is_encapsulated() {
                return self
                    .predefined_members
                    .get(name)
                    .copied()
                    .filter(|&id| exclude.is_none_or(|ex| id != ex))
                    .map(|id| (id, LookupOrigin::Predefined));
            }

            current = self.next_lookup_scope(scope_id, s);
        }

        None
    }

    /// Get the parent scope.
    pub fn parent(&self, scope: ScopeId) -> Option<ScopeId> {
        self.get(scope).and_then(|s| s.parent)
    }

    /// Read the inherited-name state recorded directly on one scope.
    pub fn inherited_member(
        &self,
        scope: ScopeId,
        name: &ComponentPath,
    ) -> Option<InheritedMember> {
        self.get(scope)?.inherited_members.get(name).copied()
    }

    fn next_lookup_scope(&self, scope_id: ScopeId, scope: &Scope) -> Option<ScopeId> {
        debug_assert!(!scope.is_encapsulated() || scope_id == ScopeId::GLOBAL);
        scope.parent
    }

    /// Get the number of scopes.
    pub fn len(&self) -> usize {
        self.scopes.len()
    }

    /// Check if the tree is empty.
    pub fn is_empty(&self) -> bool {
        self.scopes.is_empty()
    }
}

/// A scope in the scope tree.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Scope {
    /// The kind of scope.
    pub kind: ScopeKind,
    /// Parent scope (None for global scope).
    pub parent: Option<ScopeId>,
    /// Names defined in this scope.
    pub members: IndexMap<ComponentPath, DefId>,
    /// Imports in this scope (MLS §13.2).
    pub imports: Vec<Import>,
    /// Effective members contributed by resolved extends clauses.
    ///
    /// `InheritedMember::Ambiguous` records an ambiguous inherited name
    /// without choosing one base.
    #[serde(default)]
    pub inherited_members: IndexMap<ComponentPath, InheritedMember>,
}

impl Scope {
    /// Check if this scope is encapsulated (MLS §5.3.1).
    pub fn is_encapsulated(&self) -> bool {
        matches!(self.kind, ScopeKind::Encapsulated)
    }
}

/// The kind of scope.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum ScopeKind {
    /// Global scope (top-level).
    Global,
    /// Package scope.
    Package,
    /// Class scope (model, record, connector, etc.).
    Class,
    /// Encapsulated class scope (lookup stops here except for Modelica.*).
    Encapsulated,
    /// Function scope.
    Function,
    /// For-loop scope.
    ForLoop,
}

/// MLS §13.2: Import clause.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum Import {
    /// Qualified import: `import A.B.C;`
    /// Makes `C` available as `C`.
    Qualified {
        /// The full path being imported.
        path: Vec<String>,
        /// The definition being imported.
        def_id: DefId,
    },
    /// Renamed import: `import D = A.B.C;`
    /// Makes `C` available as `D`.
    Renamed {
        /// The alias name.
        alias: ComponentPath,
        /// The full path being imported.
        path: Vec<String>,
        /// The definition being imported.
        def_id: DefId,
    },
    /// Unqualified import: `import A.B.*;`
    /// Makes all public names from `A.B` available.
    Unqualified {
        /// The path to the package.
        path: Vec<String>,
        /// All names imported from the package.
        names: IndexMap<ComponentPath, DefId>,
    },
}

impl Import {
    /// Check if this import resolves the given name.
    pub fn resolves(&self, name: &ComponentPath) -> Option<DefId> {
        match self {
            Import::Qualified { path, def_id } => {
                // The last component of the path is the name
                if path.last().map(|s| s.as_str()) == Some(name.as_str()) {
                    Some(*def_id)
                } else {
                    None
                }
            }
            Import::Renamed { alias, def_id, .. } => {
                if alias == name {
                    Some(*def_id)
                } else {
                    None
                }
            }
            Import::Unqualified { names, .. } => names.get(name).copied(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lookup_distinguishes_inherited_members_from_imports_of_the_same_declaration() {
        let mut tree = ScopeTree::new();
        let package = tree.create_scope(ScopeId::GLOBAL, ScopeKind::Package);
        let class = tree.create_scope(package, ScopeKind::Class);
        let name = ComponentPath::from_parts(["Member"]);
        let id = DefId(17);
        tree.set_inherited_members(
            package,
            [(name.clone(), InheritedMember::Unique(id))]
                .into_iter()
                .collect(),
        );
        assert_eq!(
            tree.lookup_with_member_scope(class, &name, None),
            Some((id, Some(package)))
        );
        tree.set_imports(
            class,
            vec![Import::Renamed {
                alias: name.clone(),
                path: vec!["Base".into(), "Member".into()],
                def_id: id,
            }],
        );
        assert_eq!(
            tree.lookup_with_member_scope(class, &name, None),
            Some((id, None))
        );
        tree.add_member(class, name.clone(), DefId(23));
        assert_eq!(
            tree.lookup_with_member_scope(class, &name, None),
            Some((DefId(23), Some(class)))
        );
        assert_eq!(
            tree.lookup_with_member_scope(class, &name, Some(DefId(23))),
            Some((id, None))
        );
        let isolated = tree.create_scope(class, ScopeKind::Encapsulated);
        assert_eq!(tree.lookup_with_member_scope(isolated, &name, None), None);
    }

    #[test]
    fn predefined_member_identity_is_not_replaced_by_global_shadowing() {
        let mut tree = ScopeTree::new();
        let name = ComponentPath::from_flat_path("ExternalObject");
        let predefined = DefId(1);
        let shadow = DefId(99);
        tree.add_predefined_member(name.clone(), predefined);
        tree.add_member(ScopeId::GLOBAL, name.clone(), shadow);

        assert_eq!(tree.lookup(ScopeId::GLOBAL, &name), Some(shadow));
        assert_eq!(tree.predefined_member(&name), Some(predefined));
    }
}
