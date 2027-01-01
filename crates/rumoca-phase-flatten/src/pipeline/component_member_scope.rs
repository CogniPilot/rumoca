use super::type_alias_packages::{TypePackage, component_type_packages, package_chain};
use super::*;
use rumoca_core::{DefId, InstanceId};
use rustc_hash::{FxHashMap, FxHashSet};

/// Named packages share a binding. An inline redeclaration belongs to
/// one slot of one component, even when it keeps the same package.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) enum PackageBinding {
    Package(DefId),
    Modified(InstanceId, DefId),
}

impl PackageBinding {
    pub(crate) fn selected(ctx: &Context, owner: InstanceId, slot: DefId) -> Option<Self> {
        if let Some((component, modified)) = ctx.modified_package_key(owner, slot) {
            return Some(Self::Modified(component, modified));
        }
        let (package, _) = ctx.selected_package(slot, Some(owner))?;
        (package != slot).then_some(Self::Package(package))
    }

    pub(crate) fn package(self, ctx: &Context) -> DefId {
        match self {
            Self::Package(package) => package,
            Self::Modified(component, slot) => {
                ctx.modified_package_scopes[&(component, slot)].target
            }
        }
    }

    pub(crate) fn modified_declarations(self, ctx: &Context) -> Option<&FxHashSet<DefId>> {
        match self {
            Self::Package(package) => ctx.named_package_modifiers.get(&package),
            Self::Modified(component, slot) => {
                Some(&ctx.modified_package_scopes[&(component, slot)].declarations)
            }
        }
    }

    pub(crate) fn scope(self, ctx: &Context) -> &String {
        match self {
            Self::Package(package) => &ctx.target_def_names[&package],
            Self::Modified(component, slot) => {
                &ctx.modified_package_scopes[&(component, slot)].scope
            }
        }
    }
}

/// A constant may depend on a modified declaration through other constants.
/// Extraction has already evaluated each binding in the selected scope.
/// Include the differing exposures as well as the direct modifier arguments.
pub(crate) fn index_modified_constants(ctx: &mut Context, classes: &ast::ClassDefIndex<'_>) {
    let mut named = ctx
        .component_packages()
        .filter(|id| {
            classes.get(*id).is_some_and(|class| {
                class.end_name_token.is_none()
                    && class
                        .extends
                        .iter()
                        .any(|base| !base.modifications.is_empty())
            })
        })
        .map(|id| (id, FxHashSet::default()))
        .collect::<FxHashMap<_, _>>();
    if ctx.modified_package_scopes.is_empty() && named.is_empty() {
        return;
    }
    let mut affected = FxHashMap::<&str, Vec<_>>::default();
    for (package, declarations) in &mut named {
        if let Some(scope) = ctx.target_def_names.get(package) {
            affected.entry(scope).or_default().push(declarations);
        }
    }
    for package in ctx.modified_package_scopes.values_mut() {
        affected
            .entry(&package.scope)
            .or_default()
            .push(&mut package.declarations);
    }
    for (scope, declaration) in ctx.constant_values_by_scope.keys() {
        if let Some(sets) = affected.get_mut(scope.as_str())
            && ctx
                .constant_values_by_declaration
                .get(declaration)
                .is_some_and(Option::is_none)
        {
            for set in sets {
                set.insert(*declaration);
            }
        }
    }
    named.retain(|_, declarations| !declarations.is_empty());
    ctx.named_package_modifiers = named;
}

#[derive(Default)]
pub(crate) struct ComponentMemberScopes {
    pub(crate) class_owner_components: FxHashMap<InstanceId, InstanceId>,
    type_packages: FxHashMap<InstanceId, TypePackage>,
    members: IndexMap<rumoca_core::ComponentPath, indexmap::IndexSet<String>>,
}

impl ComponentMemberScopes {
    /// The type's package for the precise class occurrence attached to a
    /// source reference. Every pass rewriting the call uses this same index.
    pub(crate) fn class_package(&self, class: InstanceId) -> Option<DefId> {
        let owner = self
            .class_owner_components
            .get(&class)
            .copied()
            .unwrap_or(class);
        self.type_packages
            .get(&owner)
            .map(|exposure| exposure.package)
    }

    pub(crate) fn insert_component_member_path(&mut self, path: &rumoca_core::ComponentPath) {
        let parts = path.parts();
        for child_index in 0..parts.len() {
            let parent = rumoca_core::ComponentPath::from_parts(parts[..child_index].iter());
            self.members
                .entry(parent)
                .or_default()
                .insert(parts[child_index].clone());
        }
    }

    pub(crate) fn contains_component_path(&self, path: &rumoca_core::ComponentPath) -> bool {
        let Some((member, parent_parts)) = path.parts().split_last() else {
            return false;
        };
        let parent = rumoca_core::ComponentPath::from_parts(parent_parts.iter());
        self.members
            .get(&parent)
            .is_some_and(|members| members.contains(member))
    }

    pub(crate) fn has_member(&self, scope: &QualifiedName, name: &str) -> bool {
        self.members
            .get(&scope.to_component_path())
            .is_some_and(|members| members.contains(name))
    }
}

impl Context {
    pub(crate) fn seed_component_member_scopes(
        &mut self,
        overlay: &InstanceOverlay,
        index: &ast::ClassDefIndex<'_>,
    ) -> Result<(), FlattenError> {
        let mut component_members = ComponentMemberScopes::default();
        self.component_instance_references.clear();
        self.root_class_instance = None;
        for instance_data in overlay.components.values() {
            component_members
                .insert_component_member_path(&instance_data.qualified_name.to_component_path());
            if let Some(component_ref) = instance_data.component_ref.as_ref() {
                self.component_instance_references
                    .insert(instance_data.instance_id, component_ref.clone());
            }
        }
        for class_data in overlay.classes.values() {
            component_members
                .insert_component_member_path(&class_data.qualified_name.to_component_path());
            if let Some(owner_component) = class_data.owner_component_id {
                component_members
                    .class_owner_components
                    .insert(class_data.instance_id, owner_component);
            } else {
                self.root_class_instance = Some(class_data.instance_id);
            }
        }
        self.seed_package_selections(overlay);
        component_members.type_packages = component_type_packages(overlay, index, self)?;
        self.component_members = std::sync::Arc::new(component_members);
        Ok(())
    }

    /// Record each class occurrence's virtual class selections (MLS §7.3).
    fn seed_package_selections(&mut self, overlay: &InstanceOverlay) {
        self.class_package_selections = overlay
            .classes
            .values()
            .filter(|class_data| !class_data.class_overrides.is_empty())
            .map(|class_data| {
                let selections = class_data
                    .class_overrides
                    .iter()
                    .map(|(slot, selection)| (*slot, selection.target_def_id))
                    .collect();
                (class_data.instance_id, selections)
            })
            .collect();
    }

    /// An extends clause may forward another slot of this same class
    /// (`extends Base(redeclare package N = M)`). Follow only the selected
    /// declarations of this occurrence, stopping at the nearest modifier.
    pub(crate) fn modified_package_key(
        &self,
        instance: rumoca_core::InstanceId,
        mut slot: rumoca_core::DefId,
    ) -> Option<(rumoca_core::InstanceId, rumoca_core::DefId)> {
        if self.modified_package_scopes.is_empty() {
            return None;
        }
        let owner = self.constant_owner_for_class(instance)?;
        let selected = self.class_package_selections.get(&instance)?;
        for _ in 0..selected.len() {
            if self.modified_package_scopes.contains_key(&(owner, slot)) {
                return Some((owner, slot));
            }
            slot = *selected.get(&slot)?;
        }
        None
    }

    /// Each package selected by this type, nearest first. Relative nested
    /// packages retain their enclosing occurrence and its distinct arguments.
    pub(crate) fn type_package_bindings(
        &self,
        component: InstanceId,
    ) -> impl Iterator<Item = PackageBinding> + '_ {
        package_chain(&self.component_members.type_packages, component).map(|(_, frame)| {
            let key = frame
                .slot
                .and_then(|slot| self.modified_package_key(slot.body.0, slot.declaration));
            match key {
                Some((component, slot)) => PackageBinding::Modified(component, slot),
                None => PackageBinding::Package(frame.package),
            }
        })
    }

    fn component_packages(&self) -> impl Iterator<Item = DefId> + '_ {
        self.component_members
            .type_packages
            .values()
            .map(|frame| frame.package)
    }

    /// The package a class slot denotes inside `class_instance` (MLS §7.3):
    /// that occurrence's redeclaration of the slot, else the slot class itself,
    /// when it is a package, with its qualified name.
    pub(crate) fn selected_package(
        &self,
        slot: rumoca_core::DefId,
        class_instance: Option<rumoca_core::InstanceId>,
    ) -> Option<(rumoca_core::DefId, &str)> {
        let package = class_instance
            .and_then(|instance| self.class_package_selections.get(&instance))
            .and_then(|selections| selections.get(&slot))
            .copied()
            .unwrap_or(slot);
        if !self.package_def_ids.contains(&package) {
            return None;
        }
        self.target_def_names
            .get(&package)
            .map(|name| (package, name.as_str()))
    }

    /// The qualified name of a package declaration, as the one exposing
    /// package of a constant read through it.
    pub(crate) fn package_names(&self, package: rumoca_core::DefId) -> Option<&[String]> {
        self.package_def_ids
            .contains(&package)
            .then(|| self.target_def_names.get(&package))
            .flatten()
            .map(std::slice::from_ref)
    }

    /// Qualified names of every package a class occurrence selects by
    /// redeclaration or a component type is spelled through, by a slot or
    /// outright (`PureMedium.BaseProperties medium`): the packages whose
    /// constants a selection exposes.
    pub(crate) fn selected_package_names(&self) -> Vec<String> {
        self.class_package_selections
            .values()
            .flat_map(|selections| selections.values().copied())
            .chain(
                self.component_members
                    .type_packages
                    .values()
                    .flat_map(|exposure| {
                        std::iter::once(exposure.package)
                            .chain(exposure.slot.map(|slot| slot.declaration))
                    }),
            )
            .filter(|package| self.package_def_ids.contains(package))
            .filter_map(|package| self.target_def_names.get(&package).cloned())
            .collect()
    }

    /// The value of the constant `declaration` as the package `component`'s
    /// type is spelled through exposes it, with that package: only when the
    /// package records an exposure of this very declaration.
    pub(crate) fn alias_package_constant(
        &self,
        component: rumoca_core::InstanceId,
        declaration: rumoca_core::DefId,
    ) -> Option<(rumoca_core::DefId, &rumoca_core::Expression)> {
        let package = self.component_constant_package(component)?;
        let name = self.target_def_names.get(&package)?;
        self.constant_values_by_scope
            .get(&(name.clone(), declaration))
            .map(|value| (package, value))
    }

    /// The value of a constant by its declaration identity alone, for a read
    /// no exposing package could be found for (callers ask the exposing
    /// package first, MLS 3.7 section 7.3).
    ///
    /// When every package that is not partial agrees on the value, that value
    /// answers: a partial interface's value is a placeholder its extensions
    /// override (`PartialMedium.substanceNames = {"unusablePartialMedium"}`),
    /// never a value a model means. Otherwise the last exposure recorded
    /// answers, deterministic because the exposing scopes are visited in
    /// sorted order; refusing instead left references unresolved that main
    /// resolves (`nS`, `dryair.R_s`). When concrete packages disagree, the
    /// read is recorded for a warning (WF001).
    pub(crate) fn declaration_constant_value(
        &self,
        read: &rumoca_core::Reference,
        declaration: rumoca_core::DefId,
    ) -> Option<&rumoca_core::Expression> {
        let concrete = self.concrete_exposures(declaration);
        if let Some((_, agreed)) = concrete.first()
            && concrete
                .iter()
                .all(|(_, value)| value.semantically_eq_ignoring_spans(agreed))
        {
            return Some(agreed);
        }
        let value = self.constant_values_by_def_id.get(&declaration)?;
        if concrete.len() > 1
            && !self
                .package_constant_ambiguities
                .borrow()
                .contains_key(&declaration)
        {
            let ambiguity = self.package_constant_ambiguity(read, declaration, &concrete, value);
            self.package_constant_ambiguities
                .borrow_mut()
                .insert(declaration, ambiguity);
        }
        Some(value)
    }

    /// The values packages that are not partial expose for `declaration`, in
    /// the order they were recorded. Component occurrences and partial
    /// interfaces are not packages a model's value comes from.
    fn concrete_exposures(
        &self,
        declaration: rumoca_core::DefId,
    ) -> Vec<(&String, &rumoca_core::Expression)> {
        self.constant_exposing_scopes
            .get(&declaration)
            .into_iter()
            .flatten()
            .filter(|scope| self.concrete_package_names.contains(scope.as_str()))
            .filter_map(|scope| {
                self.constant_values_by_scope
                    .get(&(scope.clone(), declaration))
                    .map(|value| (scope, value))
            })
            .collect()
    }

    /// The recorded ambiguities, sorted so the warnings do not depend on the
    /// order the reads were answered in.
    pub(crate) fn take_package_constant_ambiguities(
        &self,
    ) -> Vec<rumoca_ir_flat::PackageConstantAmbiguity> {
        let mut ambiguities: Vec<_> = self
            .package_constant_ambiguities
            .take()
            .into_values()
            .collect();
        ambiguities.sort_by(|a, b| {
            a.constant
                .cmp(&b.constant)
                .then_with(|| a.packages.cmp(&b.packages))
        });
        ambiguities
    }

    /// The ambiguity of answering `read` with `used` while the `concrete`
    /// packages disagree on the value of `declaration`.
    fn package_constant_ambiguity(
        &self,
        read: &rumoca_core::Reference,
        declaration: rumoca_core::DefId,
        concrete: &[(&String, &rumoca_core::Expression)],
        used: &rumoca_core::Expression,
    ) -> rumoca_ir_flat::PackageConstantAmbiguity {
        // The value used is the last exposure recorded, which may be a scope
        // that is not one of the concrete packages; name it either way.
        let used_package = self
            .constant_exposing_scopes
            .get(&declaration)
            .into_iter()
            .flatten()
            .rev()
            .find(|scope| {
                self.constant_values_by_scope
                    .get(&((*scope).clone(), declaration))
                    .is_some_and(|value| value.semantically_eq_ignoring_spans(used))
            })
            .cloned()
            .unwrap_or_else(|| "its declaration".to_string());
        let mut packages: Vec<String> =
            concrete.iter().map(|(scope, _)| (*scope).clone()).collect();
        packages.sort_unstable();
        packages.dedup();
        rumoca_ir_flat::PackageConstantAmbiguity {
            constant: read.to_string(),
            packages,
            used: used_package,
            span: read.span(),
        }
    }

    /// The package a component occurrence's type is selected from, when the
    /// type is spelled through a package slot.
    pub(crate) fn component_type_package(
        &self,
        component: rumoca_core::InstanceId,
    ) -> Option<(rumoca_core::DefId, &str)> {
        let exposure = self.component_members.type_packages.get(&component)?;
        exposure.slot?;
        let package = exposure.package;
        Some((package, self.target_def_names.get(&package)?.as_str()))
    }

    /// The package selecting the type of a component occurrence, either
    /// through an already resolved alias or its owning class's package slot.
    pub(crate) fn component_constant_package(
        &self,
        component: rumoca_core::InstanceId,
    ) -> Option<rumoca_core::DefId> {
        self.component_members
            .type_packages
            .get(&component)
            .map(|exposure| exposure.package)
    }

    pub(crate) fn constant_owner_for_class(
        &self,
        class_instance: rumoca_core::InstanceId,
    ) -> Option<rumoca_core::InstanceId> {
        self.component_members
            .class_owner_components
            .get(&class_instance)
            .copied()
            .or_else(|| {
                (self.root_class_instance == Some(class_instance)).then_some(class_instance)
            })
    }

    pub(crate) fn has_component_member(&self, scope: &QualifiedName, name: &str) -> bool {
        self.component_members.has_member(scope, name)
    }

    /// Instance path of the component occurrence that owns `class_instance`.
    ///
    /// The root class occurrence has no containing component, so it answers
    /// `None`; every nested class occurrence answers the exact reference
    /// Instantiate proved for its owning component (`alg`, `bus.ctl[2]`, …),
    /// one part per enclosing component with its declaration identity.
    pub(crate) fn owner_instance_reference(
        &self,
        class_instance: rumoca_core::InstanceId,
    ) -> Option<&rumoca_core::ComponentReference> {
        let owner = self
            .component_members
            .class_owner_components
            .get(&class_instance)?;
        self.component_instance_references.get(owner)
    }

    /// Instance path that this class occurrence's algorithm write targets must
    /// carry, as the part chain to prepend.
    ///
    /// The root class occurrence owns no component and answers an empty path.
    /// A nested occurrence answers `owner_instance_reference`, because an
    /// algorithm section there writes members of that component occurrence and
    /// a Flat write target's identity is its part chain (see
    /// `algorithms::qualify_write_targets_with_owner_path`). A nested
    /// occurrence that has algorithm sections but no proven owner path cannot
    /// be flattened without inventing a coordinate, so it fails here.
    pub(crate) fn algorithm_owner_instance_path(
        &self,
        class_data: &ClassInstanceData,
    ) -> Result<Vec<rumoca_core::ComponentRefPart>, FlattenError> {
        if class_data.owner_component_id.is_none()
            || (class_data.algorithms.is_empty() && class_data.initial_algorithms.is_empty())
        {
            return Ok(Vec::new());
        }
        let owner = self
            .owner_instance_reference(class_data.instance_id)
            .ok_or_else(|| {
                let reason = format!(
                    "algorithm section of `{}` has no proven owning component instance path",
                    class_data.qualified_name.to_flat_string()
                );
                class_data
                    .algorithms
                    .iter()
                    .chain(&class_data.initial_algorithms)
                    .flatten()
                    .map(|statement| statement.span)
                    .find(|span| !span.is_dummy())
                    .map_or_else(
                        || FlattenError::missing_source_context(reason.clone()),
                        |span| FlattenError::missing_flat_variable_identity(reason.clone(), span),
                    )
            })?;
        Ok(owner.parts().to_vec())
    }
}

pub(super) fn imports_without_instance_member_aliases(
    expr: &ast::Expression,
    prefix: &QualifiedName,
    imports: &qualify::ImportMap,
    ctx: &Context,
) -> qualify::ImportMap {
    let mut shadowed = indexmap::IndexSet::new();
    collect_instance_member_shadowed_import_aliases(expr, prefix, imports, ctx, &mut shadowed);
    if shadowed.is_empty() {
        return imports.clone();
    }

    imports
        .iter()
        .filter(|(alias, _)| !shadowed.contains(alias.as_str()))
        .map(|(alias, target)| (alias.clone(), target.clone()))
        .collect()
}

fn collect_instance_member_shadowed_import_aliases(
    expr: &ast::Expression,
    prefix: &QualifiedName,
    imports: &qualify::ImportMap,
    ctx: &Context,
    shadowed: &mut indexmap::IndexSet<String>,
) {
    use rumoca_ir_ast::visitor::Visitor;
    use std::ops::ControlFlow;

    struct InstanceMemberImportShadowCollector<'a> {
        prefix: &'a QualifiedName,
        imports: &'a qualify::ImportMap,
        ctx: &'a Context,
        shadowed: &'a mut indexmap::IndexSet<String>,
    }

    impl Visitor for InstanceMemberImportShadowCollector<'_> {
        fn visit_component_reference_ctx(
            &mut self,
            cr: &ast::ComponentReference,
            component_ctx: ast::ComponentReferenceContext,
        ) -> ControlFlow<()> {
            if matches!(component_ctx, ast::ComponentReferenceContext::Expression) {
                self.collect_component_reference(cr);
            }
            ast::walk_component_reference_default(self, cr)
        }
    }

    impl InstanceMemberImportShadowCollector<'_> {
        fn collect_component_reference(&mut self, cr: &ast::ComponentReference) {
            let Some(first) = cr.parts.first() else {
                return;
            };
            let alias = first.ident.text.as_ref();
            if self.imports.contains_key(alias) && self.ctx.has_component_member(self.prefix, alias)
            {
                self.shadowed.insert(alias.to_string());
            }
        }
    }

    let mut collector = InstanceMemberImportShadowCollector {
        prefix,
        imports,
        ctx,
        shadowed,
    };
    let _ = collector.visit_expression(expr);
}
