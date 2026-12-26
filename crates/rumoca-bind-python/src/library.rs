//! Expose parsed public Modelica declarations to the Python namespace.

use rumoca_compile::parsing::ast::{ClassDef, Component, StoredDefinition};
use rumoca_core::{Causality, ClassType, Token};
use serde_json::{Map, Value, json};

use crate::error::{ApiError, ApiResult};

pub(crate) type Catalog = Map<String, Value>;

pub(crate) fn package_name(definition: &StoredDefinition) -> ApiResult<String> {
    let mut packages = definition
        .classes
        .iter()
        .filter(|(_, class)| class.class_type == ClassType::Package && !class.is_protected);
    let (name, _) = packages
        .next()
        .ok_or_else(|| ApiError::Compile("Expected a public Modelica package".into()))?;
    if packages.next().is_some() {
        return Err(ApiError::Compile(
            "A library entry must declare one public package".into(),
        ));
    }
    Ok(qualified(&within(definition), name))
}

fn within(definition: &StoredDefinition) -> String {
    definition
        .within
        .as_ref()
        .map(ToString::to_string)
        .unwrap_or_default()
}

pub(crate) fn collect(definition: &StoredDefinition, catalog: &mut Catalog) {
    let parent = within(definition);
    for (name, class) in &definition.classes {
        collect_class(&qualified(&parent, name), class, catalog);
    }
}

fn collect_class(name: &str, class: &ClassDef, catalog: &mut Catalog) {
    if class.is_protected || class.partial {
        return;
    }
    let kind = class.class_type.as_str();
    let description = description(&class.description);
    let mut symbol = json!({"kind": kind, "description": description});
    match class.class_type {
        ClassType::Package => {
            for (child, definition) in &class.classes {
                collect_class(&qualified(name, child), definition, catalog);
            }
        }
        ClassType::Function => {
            symbol["pure"] = json!(class.pure);
            symbol["inputs"] = members(class, |kind| matches!(kind, Causality::Input(_)));
            symbol["outputs"] = members(class, |kind| matches!(kind, Causality::Output(_)));
        }
        ClassType::Model | ClassType::Block => {}
        _ => return,
    }
    catalog.insert(name.to_owned(), symbol);
}

fn members(class: &ClassDef, direction: fn(&Causality) -> bool) -> Value {
    Value::Array(
        class
            .components
            .values()
            .filter(|component| !component.is_protected && direction(&component.causality))
            .map(component_info)
            .collect(),
    )
}

fn component_info(component: &Component) -> Value {
    let dimensions: Vec<_> = if component.shape_expr.is_empty() {
        component.shape.iter().map(ToString::to_string).collect()
    } else {
        component
            .shape_expr
            .iter()
            .map(ToString::to_string)
            .collect()
    };
    json!({
        "name": component.name,
        "type": component.type_name.to_string(),
        "dimensions": dimensions,
        "default": component.binding.as_ref().map(ToString::to_string),
        "description": description(&component.description),
    })
}

fn description(tokens: &[Token]) -> String {
    tokens.iter().map(|token| token.text.as_ref()).collect()
}

fn qualified(parent: &str, child: &str) -> String {
    if parent.is_empty() {
        child.to_owned()
    } else {
        format!("{parent}.{child}")
    }
}
