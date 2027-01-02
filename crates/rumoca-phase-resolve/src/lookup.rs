//! Name lookup helpers for name resolution.
//!
//! This module provides functions for resolving qualified names and
//! looking up inherited members during extends resolution.

use crate::Resolver;
use rumoca_core::{ComponentPath, DefId, ScopeId};

impl Resolver {
    /// Resolve a qualified name (e.g., "Package.Model" or "Model").
    ///
    /// For simple names, uses scope lookup.
    /// For qualified names, resolves the first part via lexical scope lookup,
    /// then traverses exact class scopes for subsequent parts.
    pub(crate) fn resolve_qualified_name(
        &self,
        name: &rumoca_ir_ast::Name,
        scope: ScopeId,
    ) -> Option<DefId> {
        self.resolve_qualified_name_excluding(name, scope, None)
    }

    /// Resolve a qualified name, optionally excluding a specific DefId from results.
    ///
    /// This is used for extends resolution where we don't want a class to find itself.
    /// For example, `record ThermodynamicState extends ThermodynamicState` should find
    /// the parent package's ThermodynamicState, not the class being defined.
    ///
    /// The exclusion only applies to simple (single-part) names. For qualified names like
    /// `ModelicaReference.Icons.Information`, we need to navigate into the first part
    /// even if it matches the excluded DefId, so exclusion is not applied.
    ///
    /// Pass `None` for `exclude` to perform a normal lookup without exclusion.
    pub(crate) fn resolve_qualified_name_excluding(
        &self,
        name: &rumoca_ir_ast::Name,
        scope: ScopeId,
        exclude: Option<DefId>,
    ) -> Option<DefId> {
        self.resolve_qualified_name_path(name, scope, exclude)?
            .last()
            .copied()
    }

    /// The exact declarations traversed by a qualified lookup, including its
    /// exposing namespace(s), rather than just the terminal declaration.
    pub(crate) fn resolve_qualified_name_path(
        &self,
        name: &rumoca_ir_ast::Name,
        scope: ScopeId,
        exclude: Option<DefId>,
    ) -> Option<Vec<DefId>> {
        if name.name.is_empty() {
            return None;
        }

        let first_part = &name.name[0].text;
        let first_path = ComponentPath::from_flat_path(first_part);

        // Only apply exclusion for simple (single-part) names.
        // For qualified names like `Pkg.Class`, we need to navigate into `Pkg` even if
        // it matches the excluded DefId (e.g., `package Pkg extends Pkg.Icons.Info`).
        let effective_exclude = if name.name.len() == 1 { exclude } else { None };
        let scope = if name.absolute {
            ScopeId::GLOBAL
        } else {
            scope
        };

        // Look up the first part in the scope chain
        let (mut current_def_id, origin) =
            self.scope_tree
                .lookup_with_origin(scope, &first_path, effective_exclude)?;
        // An imported head stands for the full route, including its exposing
        // package. Only the remaining source tokens are lexical tail lookups.
        use rumoca_ir_ast::scope::{Import, LookupOrigin};
        let mut path = match origin {
            LookupOrigin::Import(import) => {
                let (parts, whole_package) = match import {
                    Import::Qualified { path, .. } | Import::Renamed { path, .. } => (path, false),
                    Import::Unqualified { path, .. } => (path, true),
                };
                let (mut ids, target) =
                    self.resolve_import_segments(parts.iter().map(String::as_str))?;
                if whole_package {
                    ids.push(current_def_id);
                } else if target != current_def_id {
                    return None;
                }
                ids
            }
            _ => vec![current_def_id],
        };
        for part in name.name.iter().skip(1) {
            current_def_id = self.lookup_class_member(current_def_id, &part.text)?;
            path.push(current_def_id);
        }

        Some(path)
    }

    /// Look up one member in a declaration's authoritative class scope.
    pub(crate) fn lookup_class_member(&self, container: DefId, member_name: &str) -> Option<DefId> {
        let scope = self.class_def_scopes.get(&container).copied()?;
        self.scope_tree
            .lookup_member(scope, &ComponentPath::from_parts([member_name]))
    }

    /// Look up only the effective inherited slot in one class scope.
    ///
    /// Redeclaration must see through the redeclaring direct member to the
    /// inherited declaration it replaces. The scope tree already owns the
    /// reconciled unique/ambiguous state, so this query does not walk bases.
    pub(crate) fn lookup_inherited_class_member(
        &self,
        container: DefId,
        member_name: &str,
    ) -> Option<DefId> {
        let scope = self.class_def_scopes.get(&container).copied()?;
        match self
            .scope_tree
            .inherited_member(scope, &ComponentPath::from_parts([member_name]))?
        {
            rumoca_ir_ast::InheritedMember::Unique(def_id) => Some(def_id),
            rumoca_ir_ast::InheritedMember::Ambiguous => None,
        }
    }
}
