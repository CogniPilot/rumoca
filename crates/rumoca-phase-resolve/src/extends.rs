//! Phase 2a: Extends Resolution - resolve all extends clauses first.
//!
//! This phase processes extends clauses in breadth-first order by nesting depth,
//! ensuring inheritance edges are complete before nested class resolution.

use crate::Resolver;
use rumoca_core::{ComponentPath, DefId, ScopeId};
use rumoca_core::{Diagnostic, PrimaryLabel};
use rumoca_ir_ast as ast;
use rumoca_ir_ast::AstIndexMap as IndexMap;

impl Resolver {
    /// Resolve extends in source order within each nesting level so earlier
    /// levels publish their base edges before nested class lookup.
    pub(crate) fn resolve_extends_all(
        &mut self,
        def: &mut ast::StoredDefinition,
        emit_errors: bool,
    ) {
        let mut level: Vec<_> = def.classes.values_mut().collect();
        let mut next_level = Vec::new();
        while !level.is_empty() {
            for class in level.drain(..) {
                self.resolve_extends_single(class, emit_errors);
                next_level.extend(class.classes.values_mut());
            }
            std::mem::swap(&mut level, &mut next_level);
        }
    }

    /// Resolve every class's imports as one idempotent scope update.
    pub(crate) fn resolve_imports_all(
        &mut self,
        def: &mut ast::StoredDefinition,
        emit_errors: bool,
    ) {
        for class in def.classes.values_mut() {
            self.resolve_class_imports(class, emit_errors);
        }
    }

    fn resolve_class_imports(&mut self, class: &mut ast::ClassDef, emit_errors: bool) {
        let scope = class
            .scope_id
            .expect("class scope must be constructed during registration");
        let imports = class
            .imports
            .iter_mut()
            .filter_map(|import| {
                let resolved = self.resolve_import(import, emit_errors)?;
                let path = match import {
                    ast::Import::Qualified { path, .. }
                    | ast::Import::Renamed { path, .. }
                    | ast::Import::Unqualified { path, .. }
                    | ast::Import::Selective { path, .. } => path,
                };
                if let Some((ids, target)) = self.resolve_import_path(path) {
                    path.def_id = Some(target);
                    path.resolved_path = ids;
                }
                Some(resolved)
            })
            .collect();
        self.scope_tree.set_imports(scope, imports);
        for nested in class.classes.values_mut() {
            self.resolve_class_imports(nested, emit_errors);
        }
    }

    /// Resolve the bases and redeclaration target of one class.
    fn resolve_extends_single(&mut self, class: &mut ast::ClassDef, emit_errors: bool) {
        if class.extends.is_empty() && !class.is_redeclare {
            return;
        }
        let class_scope = class
            .scope_id
            .expect("Class scope should be set in registration phase");
        let class_def_id = class
            .def_id
            .expect("Class DefId should be set in registration phase");

        // Class-local imports are visible here. Excluding the declaration
        // itself lets a redeclaration extend the same slot in its base.
        for extend in &mut class.extends {
            self.resolve_extends(extend, class_scope, class_def_id, emit_errors);
        }

        if class.is_redeclare {
            let class_name = class.name.text.as_ref();
            let class_extends_target = class.extends.iter().find_map(|extend| {
                let extends_same_slot = extend
                    .base_name
                    .name
                    .last()
                    .is_some_and(|part| part.text.as_ref() == class_name);
                extends_same_slot.then_some(extend.base_def_id).flatten()
            });
            // MLS §5.3.2 / §7.3: a `redeclare` element without an `extends`
            // clause of its own replaces the same-named element inherited by
            // the *enclosing* class. That enclosing class is the owner of the
            // parent scope (SPEC_0002), addressed by its `DefId` (SPEC_0001).
            let inherited_target = self
                .enclosing_class_def_id(class_def_id)
                .and_then(|container| self.lookup_inherited_class_member(container, class_name));
            class.redeclare_target_def_id = class_extends_target
                .or(inherited_target)
                .filter(|target| *target != class_def_id);
        }
    }

    /// Resolve an extends clause (MLS §7.1).
    ///
    /// Looks up the base class name in the scope tree and sets base_def_id.
    /// Records the inheritance edge for later cycle detection.
    /// Also checks for direct circular inheritance (A extends A).
    fn resolve_extends(
        &mut self,
        extend: &mut ast::Extend,
        scope: ScopeId,
        current_class_def_id: DefId,
        emit_errors: bool,
    ) {
        if extend.base_def_id.is_some() {
            return;
        }
        let base_name = &extend.base_name;

        // Handle qualified names (e.g., "Package.SubPackage.Model")
        if base_name.name.is_empty() {
            return;
        }

        // Try to resolve the base class name with exclusion.
        // Exclusion handles "redeclare extends SameName" pattern (MLS §7.3) where a nested
        // class extends an inherited class with the same short name. Without exclusion,
        // the class would find itself and trigger a false circular inheritance error.
        //
        // Direct self-extension is refused here. Phase 3 checks longer cycles.
        let path = self.resolve_qualified_name_path(base_name, scope, Some(current_class_def_id));

        match path {
            Some(path) => {
                let Some(&base_def_id) = path.last() else {
                    return;
                };
                extend.base_name.def_id = Some(base_def_id);
                extend.base_name.resolved_path = path;
                self.record_resolved_base(extend, current_class_def_id, base_def_id, emit_errors)
            }
            None => {
                self.resolve_base_by_inheritance(extend, current_class_def_id, emit_errors);
            }
        }
    }

    /// Bind `extend` to its base identity after checking for self-extension.
    fn record_resolved_base(
        &mut self,
        extend: &mut ast::Extend,
        current_class_def_id: DefId,
        base_def_id: DefId,
        emit_errors: bool,
    ) {
        if base_def_id == current_class_def_id {
            if emit_errors {
                self.emit_circular_extends(
                    &extend.location,
                    current_class_def_id,
                    &extend.base_name,
                );
                self.stats.extends_unresolved += 1;
            }
            return;
        }
        extend.base_def_id = Some(base_def_id);
        // Record edge for Phase 3 cycle detection and O(1) lookup
        self.add_inheritance_edge(current_class_def_id, base_def_id, extend.location.clone());
        self.stats.extends_resolved += 1;
    }

    /// Normal lookup failed: fall back to inherited member lookup for simple
    /// names, and report the base class as missing when that also fails.
    fn resolve_base_by_inheritance(
        &mut self,
        extend: &mut ast::Extend,
        current_class_def_id: DefId,
        emit_errors: bool,
    ) {
        if let Some(inherited_def_id) =
            self.try_inherited_member_lookup(&extend.base_name, current_class_def_id)
        {
            extend.base_name.def_id = Some(inherited_def_id);
            extend.base_name.resolved_path = vec![inherited_def_id];
            self.record_extends_result(extend, current_class_def_id, inherited_def_id, emit_errors);
            self.stats.extends_inherited += 1;
            return;
        }

        if emit_errors {
            self.emit_base_class_not_found(&extend.location, &extend.base_name);
            self.stats.extends_unresolved += 1;
        }
    }

    /// Try inherited member lookup for "redeclare extends SameName" pattern.
    ///
    /// MLS §7.3: When a nested class extends an INHERITED class with the same short name,
    /// we search the containing class's inheritance chain.
    ///
    /// Example:
    /// ```modelica
    /// package Base record State end State; end Base;
    /// package Derived extends Base
    ///     redeclare record extends State end State;  // State from Base
    /// end Derived;
    /// ```
    fn try_inherited_member_lookup(
        &self,
        base_name: &rumoca_ir_ast::Name,
        current_class_def_id: DefId,
    ) -> Option<DefId> {
        // Only applies to simple (single-part) names
        if base_name.absolute || base_name.name.len() != 1 {
            return None;
        }

        let member_name = &base_name.name[0].text;

        // The containing class, found through the scope tree rather than by
        // re-parsing the qualified name.
        let container = self.enclosing_class_def_id(current_class_def_id)?;

        self.lookup_inherited_class_member(container, member_name)
    }

    /// Record a successful extends resolution, checking for cycles.
    fn record_extends_result(
        &mut self,
        extend: &mut ast::Extend,
        current_class_def_id: DefId,
        base_def_id: DefId,
        emit_errors: bool,
    ) {
        if base_def_id == current_class_def_id {
            if emit_errors {
                self.emit_circular_extends(
                    &extend.location,
                    current_class_def_id,
                    &extend.base_name,
                );
            }
        } else {
            extend.base_def_id = Some(base_def_id);
            self.add_inheritance_edge(current_class_def_id, base_def_id, extend.location.clone());
        }
    }

    fn emit_circular_extends(
        &mut self,
        location: &rumoca_core::Location,
        class: DefId,
        base_name: impl std::fmt::Display,
    ) {
        let Some(span) = crate::location_span_or_emit(
            &mut self.diagnostics,
            location,
            &self.source_map,
            "extends clause",
        ) else {
            return;
        };
        let class_name = &self.def_names[&class];
        self.diagnostics.emit(Diagnostic::error(
            "ER004",
            format!(
                "circular inheritance: `{}` extends `{}` which creates a cycle",
                class_name, base_name
            ),
            PrimaryLabel::new(span).with_message("circular extends chain detected"),
        ));
    }

    fn emit_base_class_not_found(
        &mut self,
        location: &rumoca_core::Location,
        base_name: impl std::fmt::Display,
    ) {
        let Some(span) = crate::location_span_or_emit(
            &mut self.diagnostics,
            location,
            &self.source_map,
            "extends clause",
        ) else {
            return;
        };
        self.diagnostics.emit(Diagnostic::error(
            "ER003",
            format!("base class not found: `{}` does not exist", base_name),
            PrimaryLabel::new(span).with_message("base class not found"),
        ));
    }

    /// Report an import whose path did not resolve, when diagnostics are enabled.
    ///
    /// The `emit_errors` check lives here so the call sites stay flat: this
    /// runs inside per-variant `let`-`else` arms that are already three levels
    /// deep (SPEC_0021 nesting budget).
    fn note_unresolved_import(&mut self, import: &ast::Import, emit_errors: bool) {
        if emit_errors {
            self.emit_unresolved_import(import);
        }
    }

    /// Report an import that resolved to something that cannot be imported.
    fn note_invalid_import_target(&mut self, import: &ast::Import, emit_errors: bool) {
        if emit_errors {
            self.emit_invalid_import_target(import);
        }
    }

    /// Resolve an import clause (MLS §13.2).
    ///
    /// Converts an AST import to a scope import carrying resolved identities.
    /// Returns None if resolution fails.
    pub(crate) fn resolve_import(
        &mut self,
        import: &ast::Import,
        emit_errors: bool,
    ) -> Option<ast::scope::Import> {
        let scope_import = match import {
            ast::Import::Qualified { path, .. } => {
                // import A.B.C; -> makes C available as C
                let Some((path_ids, def_id)) = self.resolve_import_path(path) else {
                    self.note_unresolved_import(import, emit_errors);
                    return None;
                };
                if !self.qualified_import_target_is_valid(&path_ids) {
                    self.note_invalid_import_target(import, emit_errors);
                    return None;
                }
                let path_strs: Vec<String> = path.name.iter().map(|t| t.text.to_string()).collect();
                ast::scope::Import::Qualified {
                    path: path_strs,
                    def_id,
                }
            }
            ast::Import::Renamed { alias, path, .. } => {
                // import D = A.B.C; -> makes C available as D
                let Some((path_ids, def_id)) = self.resolve_import_path(path) else {
                    self.note_unresolved_import(import, emit_errors);
                    return None;
                };
                if !self.qualified_import_target_is_valid(&path_ids) {
                    self.note_invalid_import_target(import, emit_errors);
                    return None;
                }
                ast::scope::Import::Renamed {
                    alias: ComponentPath::from_flat_path(&alias.text),
                    path: path.name.iter().map(|t| t.text.to_string()).collect(),
                    def_id,
                }
            }
            ast::Import::Unqualified { path, .. } => {
                // import A.B.*; -> imports all public names from A.B
                let Some((path_ids, pkg_def_id)) = self.resolve_import_path(path) else {
                    self.note_unresolved_import(import, emit_errors);
                    return None;
                };
                if !self.package_import_target_is_valid(&path_ids) {
                    self.note_invalid_import_target(import, emit_errors);
                    return None;
                }
                let names = self.collect_package_children(pkg_def_id);
                ast::scope::Import::Unqualified {
                    path: path.name.iter().map(|t| t.text.to_string()).collect(),
                    names,
                }
            }
            ast::Import::Selective { path, names, .. } => {
                // import A.B.{C, D}; -> imports specific names from A.B
                let Some((path_ids, pkg_def_id)) = self.resolve_import_path(path) else {
                    self.note_unresolved_import(import, emit_errors);
                    return None;
                };
                if !self.package_import_target_is_valid(&path_ids) {
                    self.note_invalid_import_target(import, emit_errors);
                    return None;
                }
                let resolved_names =
                    self.resolve_selective_import_entries(import, pkg_def_id, names, emit_errors)?;
                ast::scope::Import::Unqualified {
                    path: path.name.iter().map(|t| t.text.to_string()).collect(),
                    names: resolved_names,
                }
            }
        };

        Some(scope_import)
    }

    fn resolve_import_path(&self, path: &ast::Name) -> Option<(Vec<DefId>, DefId)> {
        self.resolve_import_segments(path.name.iter().map(|token| token.text.as_ref()))
    }

    pub(crate) fn resolve_import_segments<'a>(
        &self,
        mut segments: impl Iterator<Item = &'a str>,
    ) -> Option<(Vec<DefId>, DefId)> {
        let first_path = ComponentPath::from_flat_path(segments.next()?);
        // MLS §13.2.2: unlike ordinary lexical lookup, every import path
        // starts by resolving its first segment in the top-level scope.
        let mut current_def_id = self.scope_tree.lookup_local(ScopeId::GLOBAL, &first_path)?;
        let mut path_ids = vec![current_def_id];

        for part in segments {
            current_def_id = self.lookup_class_member(current_def_id, part)?;
            path_ids.push(current_def_id);
        }

        Some((path_ids, current_def_id))
    }

    fn qualified_import_target_is_valid(&self, path_ids: &[DefId]) -> bool {
        if path_ids.is_empty() {
            return false;
        }
        if path_ids.len() == 1 {
            // MLS §13.2: a single-segment import may name a class directly
            // (for example `import Complex;` inside an operator record).
            return self.class_types.contains_key(&path_ids[0]);
        }
        path_ids[..path_ids.len() - 1]
            .iter()
            .copied()
            .all(|def_id| self.is_package_def(def_id))
    }

    fn package_import_target_is_valid(&self, path_ids: &[DefId]) -> bool {
        self.qualified_import_target_is_valid(path_ids)
            && path_ids
                .last()
                .copied()
                .is_some_and(|def_id| self.is_package_def(def_id))
    }

    fn is_package_def(&self, def_id: DefId) -> bool {
        self.class_types.get(&def_id) == Some(&rumoca_core::ClassType::Package)
    }

    fn emit_unresolved_import(&mut self, import: &ast::Import) {
        let Some(span) = self.import_span(import, "import clause") else {
            return;
        };
        self.diagnostics.emit(Diagnostic::error(
            "ER002",
            format!(
                "unresolved import: '{}'",
                Self::format_import_clause(import)
            ),
            PrimaryLabel::new(span).with_message("import could not be resolved"),
        ));
    }

    fn emit_invalid_import_target(&mut self, import: &ast::Import) {
        let Some(span) = self.import_span(import, "import clause") else {
            return;
        };
        self.diagnostics.emit(Diagnostic::error(
            "ER002",
            format!(
                "invalid import target: '{}' (imports must traverse packages only)",
                Self::format_import_clause(import)
            ),
            PrimaryLabel::new(span).with_message("import target is not a package path"),
        ));
    }

    fn emit_unresolved_selective_import_member(
        &mut self,
        import: &ast::Import,
        name_token: &rumoca_core::Token,
    ) {
        let Some(span) = crate::location_span_or_emit(
            &mut self.diagnostics,
            &name_token.location,
            &self.source_map,
            "selective import member",
        ) else {
            return;
        };
        self.diagnostics.emit(Diagnostic::error(
            "ER002",
            format!(
                "unresolved import member: '{}' in '{}'",
                name_token.text,
                Self::format_import_clause(import)
            ),
            PrimaryLabel::new(span).with_message("import member could not be resolved"),
        ));
    }

    /// Report a selective-import member that the package does not declare.
    ///
    /// Gated here rather than at the call site, which sits inside a loop and a
    /// branch already at the SPEC_0021 nesting budget.
    fn note_unresolved_selective_import_member(
        &mut self,
        import: &ast::Import,
        name_token: &rumoca_core::Token,
        emit_errors: bool,
    ) {
        if emit_errors {
            self.emit_unresolved_selective_import_member(import, name_token);
        }
    }

    fn resolve_selective_import_entries(
        &mut self,
        import: &ast::Import,
        package: DefId,
        names: &[rumoca_core::Token],
        emit_errors: bool,
    ) -> Option<IndexMap<ComponentPath, DefId>> {
        let mut resolved_names = IndexMap::default();
        let mut has_missing_name = false;
        for name_token in names {
            if let Some(def_id) = self.lookup_class_member(package, &name_token.text) {
                resolved_names.insert(ComponentPath::from_flat_path(&name_token.text), def_id);
            } else {
                has_missing_name = true;
                self.note_unresolved_selective_import_member(import, name_token, emit_errors);
            }
        }
        if has_missing_name {
            None
        } else {
            Some(resolved_names)
        }
    }

    fn import_span(&mut self, import: &ast::Import, context: &str) -> Option<rumoca_core::Span> {
        crate::location_span_or_emit(
            &mut self.diagnostics,
            import.location(),
            &self.source_map,
            context,
        )
    }

    fn format_import_clause(import: &ast::Import) -> String {
        fn format_path(path: &ast::Name, global_scope: bool) -> String {
            if global_scope {
                format!(".{path}")
            } else {
                path.to_string()
            }
        }

        match import {
            ast::Import::Qualified {
                path, global_scope, ..
            } => format_path(path, *global_scope),
            ast::Import::Renamed {
                alias,
                path,
                global_scope,
                ..
            } => format!("{} = {}", alias.text, format_path(path, *global_scope)),
            ast::Import::Unqualified {
                path, global_scope, ..
            } => format!("{}.*", format_path(path, *global_scope)),
            ast::Import::Selective {
                path,
                names,
                global_scope,
                ..
            } => {
                let names = names
                    .iter()
                    .map(|name| name.text.to_string())
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{}.{{{names}}}", format_path(path, *global_scope))
            }
        }
    }

    /// Collect the authoritative direct-and-inherited member view of a package.
    fn collect_package_children(&self, package: DefId) -> IndexMap<ComponentPath, DefId> {
        self.class_def_scopes
            .get(&package)
            .map(|scope| self.scope_tree.effective_members(*scope))
            .unwrap_or_default()
    }
}
