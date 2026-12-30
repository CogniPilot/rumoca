//! Discover optional actor projections alongside the entity's Modelica sources.
use crate::{flight, models};
use anyhow::{Context, Result, ensure};
use rumoca_compile::{
    Session,
    parsing::{Expression, TerminalType, parse_source_to_ast},
};
use rumoca_core::ClassType;
use serde_json::Value;
use std::{collections::BTreeSet, fmt::Write, fs, path::Path};

fn files(root: &Path) -> Result<Vec<std::path::PathBuf>> {
    let mut views = Vec::new();
    for pack in fs::read_dir(root.join("modelica/packs"))? {
        let entities = pack?.path().join("Entities");
        if !entities.is_dir() {
            continue;
        }
        for entity in fs::read_dir(entities)? {
            let file = entity?.path().join("EntityView.mo");
            if file.is_file() {
                views.push(file);
            }
        }
    }
    views.sort();
    Ok(views)
}

fn local_name(name: &str) -> Result<String> {
    ensure!(
        rumoca_core::is_plain_identifier(name) && name.is_ascii(),
        "invalid projection name {name}"
    );
    let mut symbol = name.to_owned();
    symbol[..1].make_ascii_lowercase();
    Ok(symbol)
}

fn group(
    session: &mut Session,
    package: &str,
    path: &Path,
    target: &str,
    out: &mut String,
) -> Result<()> {
    let ast = parse_source_to_ast(&fs::read_to_string(path)?, &path.to_string_lossy())?;
    let name = rumoca_core::top_level_last_segment(package);
    let view = ast
        .classes
        .get(name)
        .with_context(|| format!("Missing {package}"))?;
    let mut methods = BTreeSet::new();
    writeln!(out, "{}: (()=>{{", local_name(name)?)?;
    for (member, class) in &view.classes {
        if class.is_protected || class.partial || class.class_type != ClassType::Model {
            continue;
        }
        let symbol = local_name(member)?;
        ensure!(
            methods.insert(symbol.clone()),
            "duplicate binding {package}.{member}"
        );
        let id = format!("{package}.{member}");
        if member == "Settings" {
            let data = flight::recording_table(session, &id).with_context(|| id.clone())?;
            writeln!(out, "const {symbol}=Object.freeze({data});")?;
        } else {
            let (plan, inputs, fields) =
                models::material(session, &id, target).with_context(|| id.clone())?;
            flight::local_function(out, &plan, &symbol, &inputs, &fields)?;
        }
    }
    let bindings = methods.into_iter().collect::<Vec<_>>().join(",");
    writeln!(out, "return Object.freeze({{ {bindings} }});}})(),")?;
    Ok(())
}

fn names<'a>(settings: &'a Value, key: &str) -> Result<Vec<&'a str>> {
    let Some(values) = settings.get(key) else {
        return Ok(Vec::new());
    };
    values
        .as_array()
        .context("Expected an array of view sources")?
        .iter()
        .map(|file| {
            file.as_str()
                .filter(|name| rumoca_core::is_plain_identifier(name))
                .context("Expected a local Modelica class name")
        })
        .collect()
}

fn entity(
    session: &mut Session,
    file: &Path,
    target: &str,
    out: &mut String,
    kinds: &mut BTreeSet<String>,
) -> Result<()> {
    let dir = file.parent().context("Missing entity folder")?;
    let name = dir
        .file_name()
        .and_then(|n| n.to_str())
        .context("Invalid entity name")?;
    let pack = dir
        .ancestors()
        .nth(2)
        .and_then(Path::file_name)
        .and_then(|n| n.to_str())
        .context("Invalid pack")?;
    let package = format!("{pack}.Entities.{name}");
    models::load(session, file)?;
    let settings = flight::recording_table(session, &format!("{package}.EntityView"))?;
    let kind = settings["kind"].as_str().context("Missing actor kind")?;
    ensure!(
        !kind.is_empty() && kinds.insert(kind.into()),
        "Duplicate or empty actor kind {kind}"
    );
    let projections = names(&settings, "projections")?;
    for class in names(&settings, "dependencies")?.iter().chain(&projections) {
        models::load(session, &dir.join(format!("{class}.mo")))?;
    }
    writeln!(
        out,
        "[{}]:Object.freeze({{settings:Object.freeze({settings}),",
        settings["kind"]
    )?;
    let mut groups = BTreeSet::from(["settings".to_owned()]);
    for class in projections {
        ensure!(
            groups.insert(local_name(class)?),
            "duplicate projection {class}"
        );
        group(
            session,
            &format!("{package}.{class}"),
            &dir.join(format!("{class}.mo")),
            target,
            out,
        )?;
    }
    writeln!(out, "}}),")?;
    Ok(())
}

pub(super) fn render(
    session: &mut Session,
    root: &Path,
    target: &str,
    out: &mut String,
) -> Result<()> {
    models::load(session, &root.join("modelica/packs/RumPakStd/Training.mo"))?;
    let hulls = supports(&root.join("modelica/Rumoca/Marine/Wildlife/SwimmerHulls.mo"))?;
    writeln!(out, "export const swimmerHulls = Object.freeze({hulls});")?;
    let mut kinds = BTreeSet::new();
    writeln!(out, "export const entityViews = Object.freeze({{")?;
    for file in files(root)? {
        entity(session, &file, target, out, &mut kinds)
            .with_context(|| file.display().to_string())?;
    }
    writeln!(out, "}});")?;
    Ok(())
}

fn numeric(value: &Expression) -> Result<Value> {
    match value {
        Expression::Array { elements, .. } => Ok(Value::Array(
            elements.iter().map(numeric).collect::<Result<_>>()?,
        )),
        Expression::Terminal {
            terminal_type: TerminalType::UnsignedReal | TerminalType::UnsignedInteger,
            token,
            ..
        } => Ok(Value::from(token.text.parse::<f64>()?)),
        Expression::Unary {
            op: rumoca_core::OpUnary::Minus,
            rhs,
            ..
        } => Ok(Value::from(
            -numeric(rhs)?.as_f64().context("Expected a scalar")?,
        )),
        _ => anyhow::bail!("expected a numeric literal or array in the support geometry"),
    }
}

fn supports(path: &Path) -> Result<Value> {
    let ast = parse_source_to_ast(&fs::read_to_string(path)?, &path.to_string_lossy())?;
    let package = ast
        .classes
        .get("SwimmerHulls")
        .context("Missing support geometry")?;
    let mut fields = serde_json::Map::new();
    for key in ["count", "joint", "planes"] {
        let field = package
            .components
            .get(key)
            .and_then(|c| c.binding.as_ref())
            .with_context(|| format!("Missing {key}"))?;
        fields.insert(
            key.to_string(),
            numeric(field).with_context(|| key.to_owned())?,
        );
    }
    Ok(Value::Object(fields))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn actor_projections_are_scoped_to_their_declared_kinds() -> Result<()> {
        let root = crate::workspace();
        let target = root.join(models::MATERIAL_PLAN);
        let mut js = String::new();
        render(
            &mut Session::default(),
            &root,
            target.to_str().unwrap(),
            &mut js,
        )?;
        ensure!(
            js.matches("export const entityViews").count() == 1,
            "missing actor table"
        );
        ensure!(
            !js.contains("export function"),
            "entity functions must remain private"
        );
        let hulls = supports(&root.join("modelica/Rumoca/Marine/Wildlife/SwimmerHulls.mo"))?;
        assert_eq!(hulls["planes"][0].as_array().unwrap().len(), 4);
        Ok(())
    }
}
