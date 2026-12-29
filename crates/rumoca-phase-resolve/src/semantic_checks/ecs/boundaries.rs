use super::*;
use std::ops::ControlFlow;

fn layer(ctx: &Interfaces<'_, '_>, mut id: DefId) -> Option<Role> {
    loop {
        if let Some(&role) = ctx.roles.get(&id)
            && matches!(
                role,
                Role::Library | Role::Pack | Role::Entities | Role::Systems | Role::Worlds
            )
        {
            return Some(role);
        }
        id = ctx.ids.parent_def_id(id)?;
    }
}

struct References<'a, 'tree> {
    ids: &'a ast::ClassDefIndex<'tree>,
    targets: HashMap<DefId, Token>,
}

impl References<'_, '_> {
    fn note(&mut self, id: Option<DefId>, token: &Token) {
        if let Some(id) = id
            && self.ids.get(id).is_some()
        {
            self.targets.entry(id).or_insert_with(|| token.clone());
        }
    }
}

impl Visitor for References<'_, '_> {
    fn visit_class_def(&mut self, _class: &ClassDef) -> ControlFlow<()> {
        // Nested declarations have their own owner and are visited independently.
        ControlFlow::Continue(())
    }

    fn visit_import(&mut self, import: &Import) -> ControlFlow<()> {
        let path = import.base_path();
        if let Some(token) = path.name.last() {
            self.note(
                self.ids
                    .def_id_by_qualified_name(&path.to_string())
                    .or(path.def_id),
                token,
            );
        }
        ControlFlow::Continue(())
    }

    fn enter_extend(&mut self, ext: &ast::Extend) -> ControlFlow<()> {
        if let Some(token) = ext.base_name.name.last() {
            self.note(ext.base_def_id, token);
        }
        ControlFlow::Continue(())
    }

    fn enter_component(&mut self, c: &ast::Component) -> ControlFlow<()> {
        self.note(c.type_def_id, &c.name_token);
        ControlFlow::Continue(())
    }

    fn visit_type_name(&mut self, name: &ast::Name, _ctx: ast::TypeNameContext) -> ControlFlow<()> {
        if let Some(token) = name.name.last() {
            self.note(name.def_id, token);
        }
        ControlFlow::Continue(())
    }

    fn visit_component_reference(&mut self, cr: &ComponentReference) -> ControlFlow<()> {
        for part in &cr.parts {
            self.note(part.def_id, &part.ident);
        }
        ast::walk_component_reference_default(self, cr)
    }
}

fn forbidden(source: Role, target: Role) -> bool {
    match source {
        Role::Library => target != Role::Library,
        Role::Entities | Role::Systems => target == Role::Worlds,
        _ => false,
    }
}

pub(super) fn check(ctx: &Interfaces<'_, '_>, diags: &mut Vec<Diagnostic>) {
    let ids = ctx.ids;
    for id in ids.def_ids() {
        let Some(source @ (Role::Library | Role::Entities | Role::Systems)) = layer(ctx, id) else {
            continue;
        };
        let Some(class) = ids.get(id) else {
            continue;
        };
        let mut refs = References {
            ids,
            targets: HashMap::new(),
        };
        let _ = ast::walk_class_def_default(&mut refs, class);
        for (target, token) in refs.targets {
            if layer(ctx, target).is_some_and(|t| forbidden(source, t)) {
                let name = ids.qualified_name(id).unwrap_or_default();
                let dependency = ids.qualified_name(target).unwrap_or_default();
                diags.push(error(
                    DEPENDENCY,
                    &token,
                    format!("{name} cannot depend on {dependency}"),
                    "supply a typed provider or move shared behavior to the reusable layer",
                ));
            }
        }
    }
}
