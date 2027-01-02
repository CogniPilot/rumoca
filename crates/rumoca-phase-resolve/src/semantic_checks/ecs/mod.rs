//! Opt-in simulation interface contracts on resolved Modelica declarations.
mod boundaries;
mod components;
#[cfg(test)]
mod tests;

use super::*;
pub use components::{ComponentSchema, component_schema, signal_type};
use std::collections::BTreeMap;

const INTERFACE: &str = "ER051";
const CONNECTOR: &str = "ER052";
const DEPENDENCY: &str = "ER053";

/// Ownership supplied by the declaring library, independent of class spelling.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub enum Role {
    Library,
    Pack,
    Entities,
    Systems,
    Worlds,
    World,
    Entity,
    System,
    Component,
}

fn parse_role(name: &str) -> Option<Role> {
    Some(match name {
        "library" => Role::Library,
        "pack" => Role::Pack,
        "entities" => Role::Entities,
        "systems" => Role::Systems,
        "worlds" => Role::Worlds,
        "world" => Role::World,
        "entity" => Role::Entity,
        "system" => Role::System,
        "component" => Role::Component,
        _ => return None,
    })
}

fn identifier(cr: &ComponentReference) -> Option<&str> {
    let [part] = cr.parts.as_slice() else {
        return None;
    };
    Some(part.ident.text.as_ref())
}

fn markers(expression: &Expression) -> impl Iterator<Item = &Expression> {
    let args: &[Expression] = match expression {
        Expression::ClassModification {
            target,
            modifications,
            ..
        } if identifier(target) == Some("__rumoca") => modifications,
        Expression::FunctionCall { comp, args, .. } if identifier(comp) == Some("__rumoca") => args,
        _ => &[],
    };
    args.iter().filter_map(|arg| match arg {
        Expression::Modification { target, value, .. } if identifier(target) == Some("ECS") => {
            Some(value.as_ref())
        }
        Expression::NamedArgument { name, value, .. } if name.text.as_ref() == "ECS" => {
            Some(value.as_ref())
        }
        _ => None,
    })
}

fn declared_role(expr: &Expression) -> Option<Role> {
    let Expression::Terminal {
        terminal_type: TerminalType::String,
        token,
        ..
    } = expr
    else {
        return None;
    };
    parse_role(token.text.trim_matches('"'))
}

/// Role of the declaration itself, before inheritance.
pub fn role(class: &ClassDef) -> Option<Role> {
    class
        .annotation
        .iter()
        .flat_map(markers)
        .next()
        .and_then(declared_role)
}

fn error(code: &str, token: &Token, message: impl Into<String>, help: &str) -> Diagnostic {
    semantic_error(
        code,
        message,
        label_from_token(token, "simulation interface", help),
    )
}

fn collect(class: &ClassDef, roles: &mut HashMap<DefId, Role>, diags: &mut Vec<Diagnostic>) {
    if let Some(id) = class.def_id {
        for expr in class.annotation.iter().flat_map(markers) {
            let Some(role) = declared_role(expr) else {
                diags.push(error(
                    INTERFACE,
                    &class.name,
                    format!("Unknown ECS role {expr}"),
                    "use a declared simulation role",
                ));
                continue;
            };
            let valid = match role {
                Role::World | Role::System | Role::Entity => {
                    matches!(class.class_type, ClassType::Model | ClassType::Block)
                }
                Role::Component => class.class_type == ClassType::Connector && class.partial,
                _ => class.class_type == ClassType::Package,
            };
            if !valid || roles.insert(id, role).is_some() {
                diags.push(error(
                    INTERFACE,
                    &class.name,
                    format!("Invalid ECS role {role:?} on {}", class.name.text),
                    "check the kind of declaration and use a single role",
                ));
            }
        }
    }
    for nested in class.classes.values() {
        collect(nested, roles, diags);
    }
}

/// Resolved inheritance graph shared by the compiler and pack publication.
pub struct Hierarchy(HashMap<DefId, Vec<DefId>>);

impl Hierarchy {
    pub fn new(ids: &ast::ClassDefIndex<'_>) -> Self {
        let mut children = HashMap::<DefId, Vec<DefId>>::new();
        for id in ids.def_ids() {
            let Some(class) = ids.get(id) else {
                continue;
            };
            for parent in class.extends.iter().filter_map(|e| e.base_def_id) {
                children.entry(parent).or_default().push(id);
            }
        }
        Self(children)
    }

    pub fn descendants(&self, roots: impl IntoIterator<Item = DefId>) -> HashSet<DefId> {
        let mut todo: Vec<_> = roots.into_iter().collect();
        let mut seen = HashSet::new();
        while let Some(id) = todo.pop() {
            if seen.insert(id) {
                todo.extend(self.0.get(&id).into_iter().flatten().copied());
            }
        }
        seen
    }
}

struct Interfaces<'a, 'tree> {
    ids: &'a ast::ClassDefIndex<'tree>,
    roles: HashMap<DefId, Role>,
    hierarchy: Hierarchy,
}

impl Interfaces<'_, '_> {
    fn descendants(&self, role: Role) -> HashSet<DefId> {
        let roots = self
            .roles
            .iter()
            .filter_map(|(&id, &value)| (value == role).then_some(id));
        self.hierarchy.descendants(roots)
    }

    fn check_service(&self, id: DefId, worlds: &HashSet<DefId>, diags: &mut Vec<Diagnostic>) {
        let Some(class) = self.ids.get(id).filter(|c| !c.partial) else {
            return;
        };
        let mut dependencies = bases(self.ids, [id], true)
            .into_iter()
            .filter_map(|base| self.ids.get(base))
            .flat_map(|base| base.components.values())
            .filter(|c| c.type_def_id.is_some_and(|ty| worlds.contains(&ty)));
        let first = dependencies.next();
        let extra = dependencies.next();
        if first.is_some_and(|c| c.outer && !c.inner && c.condition.is_none()) && extra.is_none() {
            return;
        }
        let name = self.ids.qualified_name(id).unwrap_or_default();
        let token = extra.or(first).map_or(&class.name, |c| &c.name_token);
        diags.push(error(
            INTERFACE,
            token,
            format!("{name} needs exactly one outer world service"),
            "inherit the system interface and let the scenario provide its world",
        ));
    }

    fn check_surfaces(&self, diags: &mut Vec<Diagnostic>) {
        let systems = self.descendants(Role::System);
        let worlds = self.descendants(Role::World);
        for &id in &systems {
            self.check_service(id, &worlds, diags);
        }
        let mut participants = self.descendants(Role::Entity);
        participants.extend(&systems);
        for id in public_bases(self.ids, participants) {
            let Some(class) = self.ids.get(id) else {
                continue;
            };
            let name = self.ids.qualified_name(id).unwrap_or_default();
            for c in class
                .components
                .values()
                .filter(|c| implementation_member(self.ids, c))
            {
                diags.push(error(
                    INTERFACE,
                    &c.name_token,
                    format!(
                        "{name}.{} exposes implementation type {}",
                        c.name, c.type_name
                    ),
                    "use a protected implementation or a typed public connector, input or output",
                ));
            }
        }
    }
}

/// Implementation storage cannot be part of an entity or system's public API.
pub fn implementation_member(ids: &ast::ClassDefIndex<'_>, c: &ast::Component) -> bool {
    if c.is_protected || (c.outer && !c.inner) {
        return false;
    }
    match c
        .type_def_id
        .and_then(|id| ids.get(id))
        .map(|class| &class.class_type)
    {
        Some(ClassType::Connector) => false,
        Some(ClassType::Model | ClassType::Block | ClassType::Class) => true,
        _ => {
            matches!(c.causality, Causality::Empty)
                && !matches!(
                    c.variability,
                    Variability::Constant(_) | Variability::Parameter(_)
                )
        }
    }
}

/// Public inheritance closure, keeping a declaration ahead of its bases.
pub fn public_bases(
    ids: &ast::ClassDefIndex<'_>,
    roots: impl IntoIterator<Item = DefId>,
) -> Vec<DefId> {
    bases(ids, roots, false)
}

fn bases(
    ids: &ast::ClassDefIndex<'_>,
    roots: impl IntoIterator<Item = DefId>,
    include_protected: bool,
) -> Vec<DefId> {
    let mut pending: Vec<_> = roots.into_iter().collect();
    let mut seen = HashSet::new();
    let mut result = Vec::new();
    while let Some(id) = pending.pop() {
        if seen.insert(id)
            && let Some(class) = ids.get(id)
        {
            result.push(id);
            pending.extend(
                class
                    .extends
                    .iter()
                    .rev()
                    .filter(|e| include_protected || !e.is_protected)
                    .filter_map(|e| e.base_def_id),
            );
        }
    }
    result
}

pub(super) fn check(tree: &ast::ClassTree) -> Vec<Diagnostic> {
    let mut roles = HashMap::new();
    let mut diags = Vec::new();
    for class in tree.definitions.classes.values() {
        collect(class, &mut roles, &mut diags);
    }
    if roles.is_empty() {
        return diags;
    }
    let ids = ast::ClassDefIndex::from_tree(tree);
    let context = Interfaces {
        ids: &ids,
        roles,
        hierarchy: Hierarchy::new(&ids),
    };
    context.check_surfaces(&mut diags);
    components::check(&context, &mut diags);
    boundaries::check(&context, &mut diags);
    diags.sort_by(|a, b| a.message.cmp(&b.message));
    diags
}
