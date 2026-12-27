//! Identify the direct experiment setting on the requested class, including
//! classes nested in a single package file. No inference from solver output.

use super::super::super::common::resolve_msl_packages;
use super::MslPaths;
use anyhow::{Context, Result, bail};
use rumoca_compile::parsing::{
    ast::ClassTree, experiment_tolerance_declaration, merge_stored_definitions, parse_source_to_ast,
};
use serde::Serialize;
use std::path::PathBuf;

#[derive(Debug, Serialize, PartialEq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum Origin {
    MslAnnotation {
        file: String,
        line: u32,
        tolerance: f64,
    },
    MslExpression {
        file: String,
        line: u32,
    },
    NoDirectTolerance {
        file: String,
        line: u32,
    },
    Unknown {
        reason: String,
    },
}

impl Origin {
    pub(super) fn inspect(paths: &MslPaths, name: &str) -> Self {
        inspect(paths, name).unwrap_or_else(|error| Self::Unknown {
            reason: format!("{error:#}"),
        })
    }
}

fn source_file(paths: &MslPaths, name: &str) -> Result<(PathBuf, String)> {
    let (package, nested) = name.split_once('.').context("no library name")?;
    let (_, file) = resolve_msl_packages(paths)
        .into_iter()
        .find(|(key, _)| *key == package)
        .context("no package source")?;
    if file.file_name().is_none_or(|base| base != "package.mo") {
        return Ok((file, format!("{package}.mo")));
    }
    let root = file.parent().context("missing package directory")?;
    let mut path = root.to_path_buf();
    let mut found = file.clone();
    for segment in nested.split('.') {
        if !segment.chars().all(|ch| ch.is_alphanumeric() || ch == '_') {
            bail!("unsupported package component {segment:?}");
        }
        path.push(segment);
        let single = path.with_extension("mo");
        if single.is_file() {
            found = single;
            break;
        }
        let package_file = path.join("package.mo");
        if !package_file.is_file() {
            break;
        }
        found = package_file;
    }
    let relative = found
        .strip_prefix(root)?
        .to_string_lossy()
        .replace('\\', "/");
    Ok((found, format!("{package}/{relative}")))
}

fn inspect(paths: &MslPaths, name: &str) -> Result<Origin> {
    let (path, file) = source_file(paths, name)?;
    let source = std::fs::read_to_string(path)?;
    let parsed = parse_source_to_ast(&source, &file)?;
    let tree = ClassTree {
        definitions: merge_stored_definitions(vec![(file.clone(), parsed)])?,
        ..ClassTree::new()
    };
    let class = tree
        .get_class_by_qualified_name(name)
        .context("class absent from source")?;
    let Some((declaration, value)) = experiment_tolerance_declaration(class) else {
        return Ok(Origin::NoDirectTolerance {
            file,
            line: class.name.location.start_line,
        });
    };
    let line = declaration
        .get_location()
        .context("no tolerance source location")?
        .start_line;
    Ok(match value {
        Some(tolerance) => Origin::MslAnnotation {
            file,
            line,
            tolerance,
        },
        None => Origin::MslExpression { file, line },
    })
}
