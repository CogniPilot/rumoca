//! Validate the Modelica simulation pack interfaces with the compiler's resolved declarations.
mod catalog;
mod component;
#[cfg(test)]
mod tests;

use anyhow::{Context, Result, ensure};
use rumoca_compile::parsing;
use rumoca_core::{ClassType, DefId};
use rumoca_ir_ast as ast;
use rumoca_phase_resolve::semantic_checks::ecs::{
    self, Role, implementation_member, public_bases, signal_type,
};
use std::collections::{BTreeSet, HashSet};
use std::path::{Path, PathBuf};

fn sources(modelica: &Path) -> Result<Vec<PathBuf>> {
    let msl = rumoca_core::required_msl_root(env!("CARGO_MANIFEST_DIR"));
    let mut packages = vec![
        modelica.join("Rumoca"),
        msl.join("Modelica 4.1.0"),
        msl.join("ModelicaServices 4.1.0"),
    ];
    for entry in std::fs::read_dir(modelica.join("packs"))? {
        let path = entry?.path();
        if path.join("package.mo").is_file() {
            packages.push(path);
        }
    }
    let mut files = vec![msl.join("Complex.mo")];
    for package in packages {
        files.extend(parsing::collect_compile_unit_source_files(
            &package.join("package.mo"),
        )?);
    }
    files.sort();
    files.dedup();
    Ok(files)
}

fn packs() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs")
}
type Errors = BTreeSet<String>;

struct Participants {
    models: HashSet<DefId>,
    declarations: HashSet<DefId>,
    systems: HashSet<DefId>,
    worlds: HashSet<DefId>,
    components: HashSet<DefId>,
    schemas: component::Inventory,
}

fn contract() -> Result<rumoca::SceneContract> {
    let contract: rumoca::SceneContract =
        serde_json::from_slice(&std::fs::read(packs().join("scene-contract.json"))?)?;
    ensure!(contract.schema == 1, "unsupported scene contract schema");
    Ok(contract)
}
fn participants(
    ids: &ast::ClassDefIndex<'_>,
    contract: &rumoca::SceneContract,
) -> Result<Participants> {
    let graph = ecs::Hierarchy::new(ids);
    let role = |key: &str, expected: Role| -> Result<_> {
        let name = contract
            .roles
            .get(key)
            .with_context(|| format!("missing scene role {key}"))?;
        let root = ids
            .def_id_by_qualified_name(name)
            .with_context(|| format!("missing {key} declaration {name}"))?;
        ensure!(
            ids.get(root).and_then(ecs::role) == Some(expected),
            "{name} is missing its ECS role {expected:?}"
        );
        Ok(graph.descendants([root]))
    };
    let systems = role("entitySystem", Role::System)?;
    let mut models = role("entity", Role::Entity)?;
    models.extend(&systems);
    Ok(Participants {
        declarations: public_bases(ids, models.iter().copied())
            .into_iter()
            .collect(),
        models,
        systems,
        worlds: role("world", Role::World)?,
        components: role("component", Role::Component)?,
        schemas: component::Inventory::default(),
    })
}

#[derive(Default)]
struct Bindings(BTreeSet<String>);

impl ast::Visitor for Bindings {
    fn visit_expression(&mut self, expr: &ast::Expression) -> std::ops::ControlFlow<()> {
        if let ast::Expression::Terminal {
            terminal_type: ast::TerminalType::String,
            token,
            ..
        } = expr
            && let Some(path) = token.text.trim_matches('"').strip_prefix("system.")
        {
            self.0.insert(path.to_owned());
        }
        ast::walk_expression_default(self, expr)
    }
}

fn display_bindings(ids: &ast::ClassDefIndex<'_>, panel: DefId) -> Result<Bindings> {
    let mut paths = Bindings::default();
    let mut pending = vec![panel];
    let mut seen = HashSet::new();
    while let Some(id) = pending.pop() {
        if !seen.insert(id) {
            continue;
        }
        let class = ids.get(id).context("missing inherited controls")?;
        let _ = ast::Visitor::visit_class_def(&mut paths, class);
        pending.extend(class.extends.iter().filter_map(|base| base.base_def_id));
    }
    Ok(paths)
}

fn public_member<'a>(
    ids: &ast::ClassDefIndex<'a>,
    owner: DefId,
    name: &str,
) -> Option<&'a ast::Component> {
    let mut pending = vec![owner];
    let mut seen = HashSet::new();
    while let Some(id) = pending.pop() {
        if !seen.insert(id) {
            continue;
        }
        let class = ids.get(id)?;
        if let Some(c) = class.components.get(name) {
            let field = matches!(class.class_type, ClassType::Record | ClassType::Connector);
            return (!c.is_protected && !c.outer && (field || !implementation_member(ids, c)))
                .then_some(c);
        }
        pending.extend(
            class
                .extends
                .iter()
                .filter(|base| !base.is_protected)
                .filter_map(|base| base.base_def_id),
        );
    }
    None
}

fn exported_path<'a>(
    ids: &ast::ClassDefIndex<'a>,
    mut owner: DefId,
    mut path: &str,
) -> Option<&'a ast::Component> {
    loop {
        let head = rumoca_core::rendered_top_level_segment(path)?;
        let member = public_member(ids, owner, rumoca_core::strip_array_index(head))?;
        if head == path {
            return Some(member);
        }
        owner = member.type_def_id?;
        path = path[head.len()..].strip_prefix('.')?;
    }
}

fn binding_errors(
    ids: &ast::ClassDefIndex<'_>,
    scope: &Participants,
    errors: &mut Errors,
) -> Result<()> {
    for &id in &scope.systems {
        let name = ids.qualified_name(id).context("missing system name")?;
        if !name.ends_with(".System") {
            continue;
        }
        let Some((pack, rest)) = name.split_once(".Entities.") else {
            continue;
        };
        let Some((entity, _)) = rumoca_core::split_first_top_level(rest) else {
            continue;
        };
        let default = ids.def_id_by_qualified_name(&format!("{pack}.Entities.{entity}.System"));
        let controls = format!("{pack}.Entities.{entity}.Controls");
        let Some(panel) = ids.def_id_by_qualified_name(&controls) else {
            continue;
        };
        for path in display_bindings(ids, panel)?.0 {
            let Some(signal) = exported_path(ids, id, &path) else {
                errors.insert(format!(
                    "{controls} binds system.{path}, which {name} does not export"
                ));
                continue;
            };
            if let Some(reference) = default
                .filter(|&d| d != id)
                .and_then(|d| exported_path(ids, d, &path))
                && signal_type(ids, reference) != signal_type(ids, signal)
            {
                errors.insert(format!("{controls} signal system.{path} has incompatible type, shape, unit or direction on {name}"));
            }
        }
    }
    Ok(())
}

fn diagnostic(tree: &rumoca_core::SourceMap, d: &rumoca_core::Diagnostic) -> String {
    let location = d
        .labels
        .iter()
        .find(|label| label.primary)
        .and_then(|label| {
            let (source, text) = tree.get_source(label.span.source)?;
            let line = text.get(..label.span.start.0)?.lines().count().max(1);
            Some(format!("{source}:{line}: "))
        })
        .unwrap_or_default();
    format!(
        "{location}{} {}",
        d.code.as_deref().unwrap_or("resolve"),
        d.message
    )
}

fn interfaces(
    tree: &ast::ClassTree,
    catalog_root: Option<&Path>,
) -> Result<(Participants, BTreeSet<String>)> {
    let ids = ast::ClassDefIndex::from_tree(tree);
    let contract = contract()?;
    let mut scope = participants(&ids, &contract)?;
    let mut errors = BTreeSet::new();
    binding_errors(&ids, &scope, &mut errors)?;
    scope.schemas = component::inspect(&ids, &scope.components, &mut errors)?;
    if let Some(root) = catalog_root {
        let cat = catalog::check(root, &ids, &scope, &contract, &mut errors)?;
        println!(
            "Catalog covers {} systems in {} worlds",
            cat.entities.len(),
            cat.worlds.len()
        );
    }
    Ok((scope, errors))
}

fn inspect(parsed: ast::ParsedTree, record: bool) -> Result<()> {
    let lookup = rumoca_phase_resolve::resolve_lookup(parsed);
    let (scope, mut errors) = interfaces(lookup.tree(), Some(&packs()))?;
    let source_map = lookup.tree().source_map.clone();
    if let Err(failure) = lookup.complete() {
        for d in failure.diagnostics().iter().filter(|d| d.is_error()) {
            errors.insert(diagnostic(&source_map, d));
        }
    }
    let path = packs().join("component-interfaces.json");
    let mut history = component::History::load(&path, record)?;
    let pairs = scope.schemas.len();
    history.verify(scope.schemas, record, &mut errors);
    for e in &errors {
        eprintln!("{e}")
    }
    ensure!(
        errors.is_empty(),
        "{} simulation interface errors",
        errors.len()
    );
    if record {
        history.save(&path)?;
    }
    println!(
        "Checked {} entity and system classes across {} declarations, {} component pairs, {} world classes",
        scope.models.len(),
        scope.declarations.len(),
        pairs,
        scope.worlds.len()
    );
    Ok(())
}

fn main() -> Result<()> {
    let record = match std::env::args().skip(1).collect::<Vec<_>>().as_slice() {
        [] => false,
        [arg] if arg == "--record-interfaces" => true,
        _ => anyhow::bail!("usage: cargo sim-ecs [-- --record-interfaces]"),
    };
    let files = sources(Path::new("modelica"))?;
    ensure!(!files.is_empty(), "No Modelica sources");
    let docs = parsing::parse_files_parallel(&files)?;
    let source_map = parsing::source_map_for_parsed_files(&docs)?;
    let def = parsing::merge_stored_definitions(docs)?;
    let mut tree = ast::ClassTree::from_parsed(def);
    tree.source_map = source_map;
    inspect(ast::ParsedTree::new(tree), record)
}
