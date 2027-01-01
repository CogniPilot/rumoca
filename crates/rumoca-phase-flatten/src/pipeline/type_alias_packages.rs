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
pub(super) struct TypePackage {
    pub(super) package: DefId,
    pub(super) slot: Option<PackageSlot>,
    enclosing: Option<InstanceId>,
}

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

/// A replaceable package may itself be a relative alias in another
/// selected package. Its own slot and any enclosing slot are independent.
fn slot_package(
    component: &ast::InstanceData,
    slot: DefId,
    overlay: &ast::InstanceOverlay,
    index: &ast::ClassDefIndex<'_>,
    ctx: &super::Context,
) -> Option<(TypePackage, Option<DefId>)> {
    let (package, _) = ctx.selected_package(slot, component.owner_class_id)?;
    let body = component.owner_class_id;
    let member_of = if package == slot {
        index.parent_def_id(slot)
    } else {
        body.and_then(|id| overlay.classes.get(&id))
            .and_then(|class| class.class_overrides.get(&slot))
            .and_then(|selection| selection.target_ref.as_ref())
            .filter(|path| !path.local)
            .and_then(|path| index.parent_def_id(path.root_def_id()?))
    };
    let (_, enclosing) = relative_package(index, package, member_of)?;
    let slot = body.map(|id| PackageSlot {
        body: BodyId(id),
        declaration: slot,
    });
    Some((
        TypePackage {
            package,
            slot,
            enclosing: None,
        },
        enclosing,
    ))
}

pub(super) fn component_type_packages(
    overlay: &ast::InstanceOverlay,
    index: &ast::ClassDefIndex<'_>,
    ctx: &super::Context,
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
        let parent = component
            .owner_class_id
            .and_then(|id| overlay.classes.get(&id))
            .map(|body| body.owner_component_id.unwrap_or(body.instance_id));
        if let Some(slot) = component.type_reference_root_def_id {
            let Some((selected, enclosing)) = slot_package(component, slot, overlay, index, ctx)
            else {
                continue;
            };
            if let Some((parent, package)) = parent.zip(enclosing) {
                members.insert(
                    id,
                    Member {
                        parent,
                        package,
                        nested: Some(selected),
                        ty: None,
                    },
                );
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
    if package == declaring {
        return true;
    }
    let mut pending = vec![package];
    let mut seen = FxHashSet::default();
    while let Some(class) = pending.pop() {
        if class == declaring {
            return true;
        }
        if seen.insert(class)
            && let Some(def) = index.get(class)
        {
            pending.extend(def.extends.iter().filter_map(|extend| extend.base_def_id));
        }
    }
    false
}
