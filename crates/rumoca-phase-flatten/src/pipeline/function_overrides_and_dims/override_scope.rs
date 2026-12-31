//! Scope lookup over the component override map: the package and
//! function aliases visible from a component path.

use super::*;

pub(super) type OverrideDeclarations = rustc_hash::FxHashMap<ComponentPath, OverrideFunctionMap>;

/// One immutable overlay. Only paths declaring overrides own a visible
/// context. Descendants with no declarations borrow their nearest one.
#[derive(Default)]
pub(crate) struct ComponentOverrideMap {
    scopes: rustc_hash::FxHashMap<ComponentPath, OverrideScope>,
    empty: OverrideContext,
}

struct OverrideScope {
    declared: OverrideFunctionMap,
    visible: std::sync::OnceLock<OverrideContext>,
}

impl From<OverrideDeclarations> for ComponentOverrideMap {
    fn from(declarations: OverrideDeclarations) -> Self {
        let scopes = declarations
            .into_iter()
            .map(|(path, declared)| {
                (
                    path,
                    OverrideScope {
                        declared,
                        visible: Default::default(),
                    },
                )
            })
            .collect();
        Self {
            scopes,
            empty: Default::default(),
        }
    }
}

impl ComponentOverrideMap {
    /// A qualified receiver selects only declarations at its exact path.
    pub(super) fn get(&self, path: &ComponentPath) -> Option<&OverrideFunctionMap> {
        self.scopes.get(path).map(|scope| &scope.declared)
    }
}

pub(crate) fn override_context_for_scope<'a>(
    scope: &str,
    component_override_map: &'a ComponentOverrideMap,
) -> &'a OverrideContext {
    let scope_path = ComponentPath::from_flat_path(scope);
    override_context_for_component_path(&scope_path, component_override_map)
}

pub(crate) fn override_context_for_component_path<'a>(
    scope_path: &ComponentPath,
    map: &'a ComponentOverrideMap,
) -> &'a OverrideContext {
    if map.scopes.is_empty() {
        return &map.empty;
    }
    let mut scopes = scope_chain_inner_to_outer(scope_path)
        .chain(std::iter::once(ComponentPath::root()))
        .filter_map(|path| map.scopes.get(&path));
    let Some(nearest) = scopes.next() else {
        return &map.empty;
    };
    nearest.visible.get_or_init(|| {
        let declarations = std::iter::once(nearest)
            .chain(scopes)
            .map(|scope| &scope.declared);
        visible_overrides(declarations)
    })
}

fn visible_overrides<'a>(scopes: impl Iterator<Item = &'a OverrideFunctionMap>) -> OverrideContext {
    let mut packages = Vec::new();
    let mut package_aliases = rustc_hash::FxHashMap::default();
    let mut functions = OverrideFunctionMap::default();
    for (alias, target) in scopes.flatten() {
        if target.is_package() {
            if let Some(index) = package_aliases.get(alias.as_str()).copied() {
                update_package_override_slot(&mut packages, index, target);
            } else {
                package_aliases.insert(alias.as_str(), packages.len());
                packages.push(target.clone());
            }
        }
        update_function_override_entry(&mut functions, alias, target);
    }
    (packages, functions)
}

fn update_function_override_entry(
    function_overrides: &mut OverrideFunctionMap,
    alias: &str,
    target: &OverrideTarget,
) {
    match function_overrides.get(alias) {
        Some(existing) if target.active && !existing.active => {
            function_overrides.insert(alias.to_string(), target.clone());
        }
        Some(_) => {}
        None => {
            function_overrides.insert(alias.to_string(), target.clone());
        }
    }
}

fn update_package_override_slot(
    packages: &mut [OverrideTarget],
    index: usize,
    target: &OverrideTarget,
) {
    if target.active && !packages[index].active {
        packages[index] = target.clone();
    }
}

pub(crate) fn override_aliases(packages: &[OverrideTarget]) -> Vec<(String, String)> {
    packages
        .iter()
        .map(|target| (target.alias.clone(), target.name.clone()))
        .collect()
}

pub(crate) fn override_package_names(override_packages: &[OverrideTarget]) -> Vec<String> {
    override_package_names_with_preferred_aliases(override_packages, &[])
}

pub(crate) fn override_package_names_with_preferred_aliases(
    override_packages: &[OverrideTarget],
    preferred_aliases: &[String],
) -> Vec<String> {
    let mut names = Vec::with_capacity(override_packages.len());
    for alias in preferred_aliases {
        names.extend(
            override_packages
                .iter()
                .filter(|target| &target.alias == alias)
                .map(|target| target.name.clone()),
        );
    }
    override_packages
        .iter()
        .filter(|target| !preferred_aliases.iter().any(|alias| alias == &target.alias))
        .map(|target| target.name.clone())
        .for_each(|name| names.push(name));
    names
}

/// Scope prefixes of `scope_path`, innermost first.
///
/// Yields owned paths rather than `&[String]` slices: a `ComponentPath` probes
/// the override map by its interned identity, while a slice probe hashed every
/// segment. Callers guard the walk with an emptiness check so the usual
/// override-free model does no prefix work at all.
fn scope_chain_inner_to_outer(
    scope_path: &ComponentPath,
) -> impl Iterator<Item = ComponentPath> + '_ {
    (1..=scope_path.len())
        .rev()
        .filter_map(|end| scope_path.prefix(end))
}
