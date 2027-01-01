//! Effective virtual-class selections for one instantiation scope.
//!
//! [`TypeOverrideMap`] records which concrete class each replaceable class or
//! package alias currently selects (MLS §7.3). Selections are keyed both by the
//! alias declaration identity proved by Resolve and by the alias source path,
//! because an alias can be reached either way from a component declaration.

use super::class_hierarchy::class_hierarchy;
use crate::type_lookup::find_member_type_in_class;
use rumoca_core::DefId;
use rumoca_ir_ast as ast;
use rumoca_ir_ast::AstIndexMap as IndexMap;
use std::sync::Arc;

#[derive(Debug, Clone, Default)]
pub(crate) struct ClassModifierValues {
    pub(crate) bindings: IndexMap<ast::QualifiedName, ast::ModificationValue>,
    pub(crate) final_paths: Vec<ast::QualifiedName>,
    /// An extends clause has no component occurrence to carry its written
    /// arguments into the overlay. Keep them on the body that wrote them.
    pub(crate) extends_arguments: Option<(ast::SourceScope, Vec<ast::Expression>)>,
}

#[derive(Debug, Clone)]
struct TypeSelection {
    target_def_id: DefId,
    package_origin: Option<ast::instance::PackageOrigin>,
    modifier_values: Option<Arc<ClassModifierValues>>,
}

impl TypeSelection {
    fn new(target_def_id: DefId) -> Self {
        Self {
            target_def_id,
            package_origin: None,
            modifier_values: None,
        }
    }
}

#[derive(Debug, Clone, Default)]
pub(crate) struct TypeOverrideMap {
    /// Modifiers on an inherited type keep its declaration identity. Each
    /// layer is one extends argument, most derived first (MLS §7.2.3).
    type_attributes: IndexMap<DefId, Vec<Arc<[ast::ExtendModification]>>>,
    targets_by_alias_def_id: IndexMap<DefId, TypeSelection>,
    targets_by_alias_path: IndexMap<ast::QualifiedName, DefId>,
}

impl TypeOverrideMap {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.type_attributes.is_empty()
            && self.targets_by_alias_def_id.is_empty()
            && self.targets_by_alias_path.is_empty()
    }

    pub(super) fn add_type_attributes(
        &mut self,
        id: DefId,
        attributes: impl Iterator<Item = ast::ExtendModification>,
    ) {
        self.type_attributes
            .entry(id)
            .or_default()
            .push(attributes.collect());
    }

    pub(crate) fn type_attribute_layers(
        &self,
        id: Option<DefId>,
    ) -> impl Iterator<Item = &[ast::ExtendModification]> + Clone {
        id.and_then(|id| self.type_attributes.get(&id))
            .into_iter()
            .flatten()
            .map(AsRef::as_ref)
    }

    pub(crate) fn insert_alias(
        &mut self,
        alias_path: ast::QualifiedName,
        alias_def_id: Option<DefId>,
        target_def_id: DefId,
    ) {
        if let Some(alias_def_id) = alias_def_id {
            self.targets_by_alias_def_id
                .insert(alias_def_id, TypeSelection::new(target_def_id));
        }
        self.targets_by_alias_path.insert(alias_path, target_def_id);
    }

    pub(super) fn insert_alias_if_absent(
        &mut self,
        alias_path: ast::QualifiedName,
        alias_def_id: Option<DefId>,
        target_def_id: DefId,
    ) {
        if let Some(alias_def_id) = alias_def_id {
            self.targets_by_alias_def_id
                .entry(alias_def_id)
                .or_insert_with(|| TypeSelection::new(target_def_id));
        }
        self.targets_by_alias_path
            .entry(alias_path)
            .or_insert(target_def_id);
    }

    pub(crate) fn insert_class_override(&mut self, class_override: &ast::ClassOverride) {
        self.insert_class_override_with_values(class_override, ClassModifierValues::default());
    }

    pub(crate) fn insert_class_override_with_values(
        &mut self,
        class_override: &ast::ClassOverride,
        values: ClassModifierValues,
    ) {
        let modifier_values = (!values.bindings.is_empty() || !values.final_paths.is_empty())
            .then(|| Arc::new(values));
        self.targets_by_alias_def_id.insert(
            class_override.alias_def_id,
            TypeSelection {
                target_def_id: class_override.target_def_id,
                package_origin: class_override.package_origin,
                modifier_values,
            },
        );
        self.targets_by_alias_path.insert(
            ast::QualifiedName::from_ident(&class_override.alias),
            class_override.target_def_id,
        );
    }

    /// Attach the modifiers written with an extends-redeclaration to the
    /// selection it made (MLS §7.3). The first writer of a selection keeps
    /// its values, so a derived class's redeclaration precedes its bases'.
    pub(crate) fn attach_class_modifier_values(
        &mut self,
        alias_def_id: DefId,
        target_def_id: DefId,
        values: &Arc<ClassModifierValues>,
        origin: Option<ast::instance::PackageOrigin>,
    ) {
        if let Some(selection) = self.targets_by_alias_def_id.get_mut(&alias_def_id)
            && selection.target_def_id == target_def_id
            && selection.modifier_values.is_none()
        {
            selection.modifier_values = Some(Arc::clone(values));
            selection.package_origin = origin;
        }
    }

    /// A forwarded slot carries the origin of the selected package, even
    /// when the forwarding class has no lexical relationship to it.
    pub(crate) fn package_origin(
        &self,
        tree: &ast::ClassTree,
        selection: &ast::ClassOverride,
        writer: Option<(ast::BodyId, DefId)>,
    ) -> Option<ast::instance::PackageOrigin> {
        if tree
            .get_class_by_def_id(selection.target_def_id)?
            .class_type
            != rumoca_core::ClassType::Package
        {
            return None;
        }
        let reference = selection.target_ref.as_ref()?;
        if let Some(rhs) = reference.target_def_id()
            && let Some(forwarded) = self.targets_by_alias_def_id.get(&rhs)
            && forwarded.target_def_id != rhs
        {
            return forwarded.package_origin;
        }
        let (body, declared_in) = writer?;
        let member_of = crate::type_lookup::package_member_owner(tree, declared_in, reference)?;
        Some(ast::instance::PackageOrigin { body, member_of })
    }

    pub(crate) fn extend_from(&mut self, other: &TypeOverrideMap) {
        for (type_id, layers) in &other.type_attributes {
            self.type_attributes.insert(*type_id, layers.clone());
        }
        for (alias_def_id, selection) in &other.targets_by_alias_def_id {
            self.targets_by_alias_def_id
                .insert(*alias_def_id, selection.clone());
        }
        for (alias_path, target_def_id) in &other.targets_by_alias_path {
            self.targets_by_alias_path
                .insert(alias_path.clone(), *target_def_id);
        }
    }

    pub(crate) fn target_for_alias_def_id(&self, alias_def_id: DefId) -> Option<DefId> {
        self.targets_by_alias_def_id
            .get(&alias_def_id)
            .map(|selection| selection.target_def_id)
    }

    pub(crate) fn class_modifier_values(
        &self,
        alias_def_id: DefId,
    ) -> Option<&ClassModifierValues> {
        self.targets_by_alias_def_id
            .get(&alias_def_id)?
            .modifier_values
            .as_deref()
    }

    pub(crate) fn target_for_alias_name(&self, alias: &str) -> Option<DefId> {
        self.targets_by_alias_path
            .get(&ast::QualifiedName::from_ident(alias))
            .copied()
    }

    pub(super) fn selected_redeclare_value(&self, mut rhs: DefId) -> DefId {
        let mut visited = rustc_hash::FxHashSet::default();
        while let Some(selected) = self.target_for_alias_def_id(rhs)
            && rhs != selected
            && visited.insert(rhs)
        {
            rhs = selected;
        }
        rhs
    }

    /// Materialize the effective virtual-class selections for instance IR.
    ///
    /// Identity mappings describe locally declared classes, not overrides, so
    /// only changed declaration slots are retained.
    pub(crate) fn class_overrides(
        &self,
        tree: &ast::ClassTree,
        body: ast::BodyId,
    ) -> ast::ClassOverrideMap {
        self.targets_by_alias_def_id
            .iter()
            .filter_map(|(alias_def_id, selection)| {
                if *alias_def_id == selection.target_def_id {
                    return None;
                }
                let alias = tree
                    .get_class_by_def_id(*alias_def_id)?
                    .name
                    .text
                    .to_string();
                let arguments = selection
                    .modifier_values
                    .as_ref()
                    .and_then(|values| values.extends_arguments.as_ref())
                    .filter(|(scope, _)| *scope == ast::SourceScope::Occurrence(body))
                    .map(|(_, args)| args.clone())
                    .unwrap_or_default();
                let mut selected =
                    ast::ClassOverride::new(alias, *alias_def_id, selection.target_def_id, None)
                        .with_modifier_args(arguments);
                selected.package_origin = selection.package_origin;
                Some((*alias_def_id, selected))
            })
            .collect()
    }

    pub(super) fn target_for_path(&self, path: &ast::QualifiedName) -> Option<DefId> {
        self.targets_by_alias_path.get(path).copied()
    }

    /// Specialize inherited nested type identities for one effective package.
    ///
    /// A package alias such as `Medium` can select a derived package while the
    /// selected `BaseProperties` model is declared in an ancestor package.
    /// Components inherited by that model still carry the ancestor's resolved
    /// `DefId` (for example `PartialMedium.ThermodynamicState`). Once the
    /// package is selected for a concrete component instance, map every
    /// declaration of a nested member in its extends chain to the member that
    /// is effective in the selected package.
    pub(crate) fn specialize_inherited_nested_types(
        &mut self,
        tree: &ast::ClassTree,
        effective_package_def_id: DefId,
    ) {
        let Some(effective_package) = tree.get_class_by_def_id(effective_package_def_id) else {
            return;
        };
        let hierarchy = class_hierarchy(tree, effective_package).collect::<Vec<_>>();

        let member_names: std::collections::HashSet<String> = hierarchy
            .iter()
            .flat_map(|class| class.classes.keys().cloned())
            .collect();
        for member_name in member_names {
            let Some(effective_member_def_id) =
                find_member_type_in_class(tree, effective_package, &member_name)
                    .and_then(|member| member.def_id)
            else {
                continue;
            };
            for inherited_member_def_id in hierarchy.iter().filter_map(|class| {
                class
                    .classes
                    .get(&member_name)
                    .and_then(|member| member.def_id)
            }) {
                self.insert_alias(
                    ast::QualifiedName::from_ident(&member_name),
                    Some(inherited_member_def_id),
                    effective_member_def_id,
                );
            }
        }
    }
}
