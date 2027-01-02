//! One package exposure per component occurrence (MLS §5.3, §7.3).
//!
//! A package declaration alone cannot distinguish two slots with different
//! arguments. Follow lexical member types through the owning class bodies,
//! retaining the body and slot of the original selection. The overlay already
//! distinguishes explicit paths, imports and lexical members.

use rumoca_core::{ClassType, DefId, InstanceId};
use rumoca_ir_ast::{self as ast, BodyId, instance::TypePackageOrigin};
use rustc_hash::{FxHashMap, FxHashSet};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct PackageSlot {
    pub(super) body: BodyId,
    pub(super) declaration: DefId,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct TypePackage {
    pub(super) package: DefId,
    pub(super) slot: Option<PackageSlot>,
    pub(super) enclosing: Option<InstanceId>,
}

pub(crate) type PackageSelections = FxHashMap<InstanceId, FxHashMap<DefId, TypePackage>>;

impl TypePackage {
    fn named(package: DefId) -> Self {
        Self {
            package,
            slot: None,
            enclosing: None,
        }
    }
}

/// An unresolved lexical edge. A sibling inherits an existing selection.
/// A nested package adds its own frame, retaining access to outer constants.
struct Member {
    parent: InstanceId,
    package: DefId,
    nested: Option<TypePackage>,
    ty: Option<DefId>,
}

impl Member {
    fn selection(
        self,
        index: &ast::ClassDefIndex<'_>,
        packages: &FxHashMap<InstanceId, TypePackage>,
    ) -> Option<TypePackage> {
        let parent = package_chain(packages, self.parent)
            .find(|(_, frame)| exposes_package(index, frame.package, self.package));
        let selection = if let Some(mut nested) = self.nested {
            nested.enclosing = parent.map(|(id, _)| id);
            nested
        } else if let Some((id, frame)) = parent {
            if inherits_package(index, frame.package, self.package) {
                frame
            } else {
                TypePackage {
                    enclosing: Some(id),
                    ..TypePackage::named(self.package)
                }
            }
        } else {
            TypePackage::named(self.package)
        };
        self.ty
            .is_none_or(|ty| exposes(index, selection.package, ty))
            .then_some(selection)
    }
}

/// Only nested package selections add links. Walking a chain of sibling
/// component types reuses the same frame and costs no additional lookup.
pub(super) fn package_chain(
    packages: &FxHashMap<InstanceId, TypePackage>,
    component: InstanceId,
) -> impl Iterator<Item = (InstanceId, TypePackage)> + '_ {
    let mut current = Some(component);
    std::iter::from_fn(move || {
        let id = current?;
        let frame = *packages.get(&id)?;
        current = frame.enclosing;
        Some((id, frame))
    })
}

/// Resolve a package relative to the body that wrote the selection. A
/// forwarding class can be outside the package containing the original call.
fn slot_package(
    slot: PackageSlot,
    overlay: &ast::InstanceOverlay,
    index: &ast::ClassDefIndex<'_>,
) -> Option<(TypePackage, Option<Member>)> {
    let body = overlay.classes.get(&slot.body.0)?;
    let selection = body.class_overrides.get(&slot.declaration);
    let package = selection.map_or(slot.declaration, |s| s.target_def_id);
    if index.get(package)?.class_type != ClassType::Package {
        return None;
    }
    let selected = TypePackage {
        package,
        slot: Some(slot),
        enclosing: None,
    };
    let origin = match selection {
        Some(selected) => selected.package_origin,
        None => index
            .parent_def_id(package)
            .map(|member_of| ast::instance::PackageOrigin {
                body: slot.body,
                member_of,
            }),
    };
    let member = origin.and_then(|origin| {
        let writer = overlay.classes.get(&origin.body.0)?;
        let (_, enclosing) = relative_package(index, package, Some(origin.member_of))?;
        Some(Member {
            parent: writer.owner_component_id.unwrap_or(writer.instance_id),
            package: enclosing?,
            nested: Some(selected),
            ty: None,
        })
    });
    Some((selected, member))
}

/// Capture package slots used by expressions as well as those used by types.
pub(super) fn package_selections(
    overlay: &ast::InstanceOverlay,
    index: &ast::ClassDefIndex<'_>,
    packages: &FxHashMap<InstanceId, TypePackage>,
) -> PackageSelections {
    let mut selections = PackageSelections::default();
    for body in overlay.classes.values() {
        for &declaration in body.class_overrides.keys() {
            let slot = PackageSlot {
                body: BodyId(body.instance_id),
                declaration,
            };
            if let Some((selected, member)) = slot_package(slot, overlay, index) {
                let resolved = member
                    .and_then(|member| member.selection(index, packages))
                    .unwrap_or(selected);
                selections
                    .entry(body.instance_id)
                    .or_default()
                    .insert(declaration, resolved);
            }
        }
    }
    selections
}

/// A derived class may select an inherited package member in its own
/// extends clause. Preserve the selection on that edge even when the class
/// is later instantiated through a local name. Multiple bases do not imply
/// a unique package for the entire occurrence.
fn inherited_type_package(index: &ast::ClassDefIndex<'_>, mut ty: DefId) -> Option<DefId> {
    let mut seen = FxHashSet::default();
    loop {
        let [base] = index.get(ty)?.extends.as_slice() else {
            return None;
        };
        let target = base.base_def_id?;
        if let [.., package, member] = base.base_name.resolved_path.as_slice()
            && *member == target
            && index.get(*package)?.class_type == ClassType::Package
            && exposes(index, *package, target)
        {
            return relative_package(index, *package, None).map(|(id, _)| id);
        }
        if !seen.insert(ty) {
            return None;
        }
        ty = target;
    }
}

pub(super) fn component_type_packages(
    overlay: &ast::InstanceOverlay,
    index: &ast::ClassDefIndex<'_>,
) -> Result<FxHashMap<InstanceId, TypePackage>, crate::FlattenError> {
    let mut packages = FxHashMap::default();
    let mut members = FxHashMap::default();
    for class in overlay
        .classes
        .values()
        .filter(|class| class.owner_component_id.is_none())
    {
        if let Some(package) = class
            .class_def_id
            .and_then(|ty| declaring_package(index, ty))
        {
            packages.insert(class.instance_id, TypePackage::named(package));
        }
    }
    for component in overlay.components.values() {
        let id = component.instance_id;
        if let Some(declaration) = component.type_reference_root_def_id {
            let Some(body) = component.owner_class_id.map(BodyId) else {
                continue;
            };
            let Some((selected, member)) =
                slot_package(PackageSlot { body, declaration }, overlay, index)
            else {
                continue;
            };
            if let Some(member) = member {
                members.insert(id, member);
            } else {
                packages.insert(id, selected);
            }
            continue;
        }
        let Some(ty) = component.type_def_id else {
            continue;
        };
        if let Some(class) = component.declaration_scope()
            && index.get(class).is_none()
        {
            return Err(crate::FlattenError::missing_source_context(format!(
                "component `{}` is declared in {}, a class the class tree does not hold",
                component.qualified_name.to_flat_string(),
                ast::UnknownScope(ast::SourceScope::Lexical(class))
            )));
        }
        let Some(origin) = component.type_package_origin else {
            continue;
        };
        let (package, nested) = match origin {
            TypePackageOrigin::Member(owner) => (enclosing_package(index, owner), None),
            TypePackageOrigin::Qualified { package, member_of } => {
                let Some((named, enclosing)) = relative_package(index, package, member_of) else {
                    continue;
                };
                (enclosing, Some(named))
            }
        };
        let parent = component
            .owner_class_id
            .and_then(|id| overlay.classes.get(&id))
            .map(|body| body.owner_component_id.unwrap_or(body.instance_id));
        if let Some((parent, package)) = parent.zip(package) {
            members.insert(
                id,
                Member {
                    parent,
                    package,
                    nested: nested.map(TypePackage::named),
                    ty: Some(ty),
                },
            );
        } else if let Some(package) = nested.or(package).filter(|&p| exposes(index, p, ty)) {
            packages.insert(id, TypePackage::named(package));
        }
    }
    resolve_members(index, &mut packages, members);
    // Do not overwrite an explicit occurrence or redeclared slot. Memoize
    // definition-only routes across arrays of the same component type.
    let mut inherited = FxHashMap::default();
    for component in overlay.components.values() {
        let Some(ty) = component.type_def_id else {
            continue;
        };
        if packages.contains_key(&component.instance_id)
            || component.type_reference_root_def_id.is_some()
        {
            continue;
        }
        if let Some(package) = *inherited
            .entry(ty)
            .or_insert_with(|| inherited_type_package(index, ty))
        {
            packages.insert(component.instance_id, TypePackage::named(package));
        }
    }
    Ok(packages)
}

/// Resolve every member once, even if children precede parents in the
/// overlay. Descend from the first known exposure without a recursion limit.
fn resolve_members(
    index: &ast::ClassDefIndex<'_>,
    packages: &mut FxHashMap<InstanceId, TypePackage>,
    mut members: FxHashMap<InstanceId, Member>,
) {
    let mut path = Vec::new();
    let ids = members.keys().copied().collect::<Vec<_>>();
    for mut id in ids {
        while let Some(member) = members.remove(&id) {
            let parent = member.parent;
            path.push((id, member));
            id = parent;
        }
        while let Some((id, member)) = path.pop() {
            if let Some(selection) = member.selection(index, packages) {
                packages.insert(id, selection);
            }
        }
    }
}

/// Determine which package occurrence a qualified type or call can inherit.
/// Each unmodified alias is resolved where it was written. A relative
/// `K = Sub` can keep the surrounding selection, while `K = G.A.Sub`
/// starts at G even though both aliases denote the same declaration.
pub(crate) fn relative_package(
    index: &ast::ClassDefIndex<'_>,
    package: DefId,
    member_of: Option<DefId>,
) -> Option<(DefId, Option<DefId>)> {
    let mut anchor = member_of.and_then(|owner| enclosing_package(index, owner));
    let target = super::follow_package_alias(index, package, |alias, base| {
        anchor = anchor.and_then(|outer| {
            let first = base.base_name.name.first()?;
            let parent = index.parent_def_id(alias)?;
            let (_, owner) = index.lexical_binding(parent, &first.text, Some(alias))?;
            let package = enclosing_package(index, owner?)?;
            if exposes_package(index, outer, package) {
                Some(outer)
            } else {
                Some(package)
            }
        });
    })?;
    (index.get(target)?.class_type == ClassType::Package).then_some((target, anchor))
}

/// A selection of a derived package also selects its inherited subpackages.
pub(crate) fn exposes_package(
    index: &ast::ClassDefIndex<'_>,
    selected: DefId,
    package: DefId,
) -> bool {
    std::iter::once(package)
        .chain(lexical_parents(index, package))
        .any(|id| inherits_package(index, selected, id))
}

/// Every enclosing class in which a member can find lexical names (§5.3).
fn lexical_parents<'a>(
    index: &'a ast::ClassDefIndex<'_>,
    mut class: DefId,
) -> impl Iterator<Item = DefId> + 'a {
    std::iter::from_fn(move || {
        if index.get(class)?.encapsulated {
            return None;
        }
        class = index.parent_def_id(class)?;
        Some(class)
    })
}

fn declaring_package(index: &ast::ClassDefIndex<'_>, ty: DefId) -> Option<DefId> {
    enclosing_package(index, index.parent_def_id(ty)?)
}

/// A member can be declared within any number of locally nested models.
fn enclosing_package(index: &ast::ClassDefIndex<'_>, class: DefId) -> Option<DefId> {
    std::iter::once(class)
        .chain(lexical_parents(index, class))
        .find(|&id| {
            index
                .get(id)
                .is_some_and(|def| def.class_type == ClassType::Package)
        })
}

fn exposes(index: &ast::ClassDefIndex<'_>, package: DefId, ty: DefId) -> bool {
    declaring_package(index, ty)
        .is_some_and(|declaring| inherits_package(index, package, declaring))
}

fn inherits_package(index: &ast::ClassDefIndex<'_>, package: DefId, declaring: DefId) -> bool {
    package == declaring || package_bases(index, package).any(|base| base == declaring)
}

/// Each base of a selected package, once even for a diamond.
pub(super) fn package_bases<'a>(
    index: &'a ast::ClassDefIndex<'_>,
    package: DefId,
) -> impl Iterator<Item = DefId> + 'a {
    let mut pending = vec![package];
    let mut seen = FxHashSet::default();
    std::iter::from_fn(move || {
        while let Some(class) = pending.pop() {
            if !seen.insert(class) {
                continue;
            }
            if let Some(def) = index.get(class) {
                pending.extend(def.extends.iter().filter_map(|extend| extend.base_def_id));
            }
            if class != package {
                return Some(class);
            }
        }
        None
    })
}
