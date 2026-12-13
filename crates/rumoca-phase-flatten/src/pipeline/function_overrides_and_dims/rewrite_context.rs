//! Rewrite context threaded through function override rewriting.

use super::*;

pub(crate) struct FunctionOverrideRewriteContext<'a> {
    pub(super) tree: &'a ClassTree,
    pub(super) class_index: &'a rumoca_ir_ast::ClassDefIndex<'a>,
    pub(super) override_packages: &'a [OverrideTarget],
    pub(super) override_functions: &'a OverrideFunctionMap,
    component_overrides: Option<&'a ComponentOverrideMap>,
    pub(super) component_members: Option<&'a component_member_scope::ComponentMemberScopes>,
    pub(super) active_scope: ComponentPath,
    pub(super) local_def_ids: FxHashSet<rumoca_core::DefId>,
    pub(super) lexical_package_def_id: Option<rumoca_core::DefId>,
    predefined_callables: PredefinedCallableIds,
    package_chain_cache: std::cell::RefCell<
        rustc_hash::FxHashMap<rumoca_core::DefId, rustc_hash::FxHashSet<rumoca_core::DefId>>,
    >,
}

impl<'a> FunctionOverrideRewriteContext<'a> {
    pub(crate) fn new(
        tree: &'a ClassTree,
        class_index: &'a rumoca_ir_ast::ClassDefIndex<'a>,
        override_packages: &'a [OverrideTarget],
        override_functions: &'a OverrideFunctionMap,
    ) -> Self {
        Self {
            tree,
            class_index,
            override_packages,
            override_functions,
            component_overrides: None,
            component_members: None,
            active_scope: ComponentPath::root(),
            local_def_ids: FxHashSet::default(),
            lexical_package_def_id: None,
            predefined_callables: PredefinedCallableIds::from_tree(tree),
            package_chain_cache: std::cell::RefCell::new(rustc_hash::FxHashMap::default()),
        }
    }

    /// True when the call target is one of the predefined operators Resolve
    /// registered as a scope member (MLS §3.7), matched on its exact `DefId`.
    pub(super) fn targets_predefined_callable(&self, def_id: rumoca_core::DefId) -> bool {
        self.predefined_callables.contains(def_id)
    }

    pub(crate) fn with_active_scope(mut self, active_scope: ComponentPath) -> Self {
        self.active_scope = active_scope;
        self
    }

    pub(crate) fn with_component_overrides(mut self, overrides: &'a ComponentOverrideMap) -> Self {
        self.component_overrides = Some(overrides);
        self
    }

    /// MLS §7.3: qualified calls use the receiver's modification environment.
    /// The slot is still selected by DefId; the structured occurrence path
    /// separates receivers instantiated from the same declaration.
    pub(super) fn function_override_scope(
        &self,
        reference: &rumoca_core::Reference,
    ) -> (Option<&OverrideFunctionMap>, ComponentPath) {
        let lexical = || (Some(self.override_functions), self.active_scope.clone());
        let Some(overrides) = self.component_overrides else {
            return lexical();
        };
        let Some(scope) = reference.component_scope() else {
            return lexical();
        };
        let Some(receiver) = scope.prefix_parts().last() else {
            return lexical();
        };
        if self.class_index.get(receiver.def_id).is_some() {
            return lexical();
        }
        let relative = ComponentPath::from_reference(reference)
            .parent()
            .expect("a receiver has at least one path part");
        // MLS §5.3: the receiver is the nearest enclosing instance of that name,
        // whether or not it selects function modifications; a farther one of the
        // same name (an unrelated top-level `world`) never stands in for it.
        let mut enclosing = Some(self.active_scope.clone());
        while let Some(scope) = enclosing {
            let path = scope.join(&relative);
            if let Some(selected) = overrides.get(&path) {
                return (Some(selected), path);
            }
            if self
                .component_members
                .is_some_and(|members| members.contains_component_path(&path))
            {
                return (None, path);
            }
            enclosing = scope.parent();
        }
        (None, relative)
    }

    /// Resolve the receiver occurrence even when it has no function redeclaration.
    /// An outer occurrence remains an occurrence here: the existing MLS §5.4
    /// redirect later maps its qualified modifier reads onto the selected inner.
    /// Contexts without instance membership retain the source receiver fallback.
    pub(super) fn selected_component_receiver_scope(
        &self,
        reference: &rumoca_core::Reference,
    ) -> Option<ComponentPath> {
        if self.component_overrides.is_some() {
            let (selected, path) = self.function_override_scope(reference);
            if selected.is_some() {
                return Some(path);
            }
        }
        let members = self.component_members?;
        let relative = ComponentPath::from_reference(reference).parent()?;
        let mut enclosing = Some(self.active_scope.clone());
        while let Some(scope) = enclosing {
            let path = scope.join(&relative);
            if members.contains_component_path(&path) {
                return Some(path);
            }
            enclosing = scope.parent();
        }
        None
    }

    pub(crate) fn with_component_member_scope(
        mut self,
        component_members: &'a component_member_scope::ComponentMemberScopes,
    ) -> Self {
        self.component_members = Some(component_members);
        self
    }

    pub(super) fn with_local_def_ids(
        mut self,
        local_def_ids: FxHashSet<rumoca_core::DefId>,
    ) -> Self {
        self.local_def_ids = local_def_ids;
        self
    }

    pub(super) fn with_lexical_package_def_id(
        mut self,
        lexical_package_def_id: Option<rumoca_core::DefId>,
    ) -> Self {
        self.lexical_package_def_id = lexical_package_def_id;
        self
    }

    fn package_chain_contains_def_id(
        &self,
        package: &OverrideTarget,
        query_def_id: rumoca_core::DefId,
    ) -> bool {
        if !self
            .package_chain_cache
            .borrow()
            .contains_key(&package.def_id)
        {
            let mut chain = Vec::new();
            let mut visited = FxHashSet::default();
            collect_package_chain(
                self.tree,
                self.class_index,
                &package.name,
                &mut chain,
                &mut visited,
            );
            self.package_chain_cache
                .borrow_mut()
                .insert(package.def_id, chain.into_iter().collect());
        }
        self.package_chain_cache
            .borrow()
            .get(&package.def_id)
            .is_some_and(|chain| chain.contains(&query_def_id))
    }

    pub(super) fn active_override_package_for_source_package(
        &self,
        source_package_def_id: rumoca_core::DefId,
    ) -> Option<&'a OverrideTarget> {
        let mut matches = self.override_packages.iter().filter(|package| {
            package.active && self.package_chain_contains_def_id(package, source_package_def_id)
        });
        let package = matches.next()?;
        matches.next().is_none().then_some(package)
    }

    pub(super) fn concrete_override_package_for_source_package(
        &self,
        source_package_def_id: rumoca_core::DefId,
    ) -> Option<&'a OverrideTarget> {
        if let Some(package) =
            self.active_override_package_for_source_package(source_package_def_id)
        {
            return Some(package);
        }
        let mut matches = self
            .override_packages
            .iter()
            .filter(|package| self.package_chain_contains_def_id(package, source_package_def_id));
        let package = matches.next()?;
        matches.next().is_none().then_some(package)
    }

    pub(super) fn unique_active_override_package(&self) -> Option<&'a OverrideTarget> {
        let mut matches = self
            .override_packages
            .iter()
            .filter(|package| package.active);
        let package = matches.next()?;
        matches.next().is_none().then_some(package)
    }
}
