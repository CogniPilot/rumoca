use super::*;

/// The public contract of one component connector, including nested records.
#[derive(Debug, PartialEq, Eq)]
pub struct ComponentSchema {
    pub version: u32,
    pub members: BTreeMap<String, String>,
}

/// Signal identity with resolved class names and owner-relative dimensions.
/// Parameter values are part of the structure when checking connector pairs.
pub fn signal_type(ids: &ast::ClassDefIndex<'_>, c: &ast::Component) -> String {
    field_type(ids, c, false)
}

fn field_type(ids: &ast::ClassDefIndex<'_>, c: &ast::Component, reverse: bool) -> String {
    let ty = c
        .type_def_id
        .and_then(|id| ids.qualified_name(id))
        .map(str::to_owned)
        .unwrap_or_else(|| c.type_name.to_string());
    let shape: Vec<String> = if c.shape_expr.is_empty() {
        c.shape.iter().map(ToString::to_string).collect()
    } else {
        c.shape_expr.iter().map(ToString::to_string).collect()
    };
    let dimensions = if shape.is_empty() {
        String::new()
    } else {
        format!("[{}]", shape.join(","))
    };
    let mode = match c.variability {
        Variability::Parameter(_) => "parameter ",
        Variability::Constant(_) => "constant ",
        Variability::Discrete(_) => "discrete ",
        _ => "",
    };
    let direction = match c.causality {
        Causality::Input(_) if !reverse => "input ",
        Causality::Output(_) if reverse => "input ",
        Causality::Empty => "",
        _ => "output ",
    };
    let flow = match c.connection {
        ast::Connection::Flow(_) => "flow ",
        ast::Connection::Stream(_) => "stream ",
        _ => "",
    };
    let mut result = format!("{mode}{flow}{direction}{ty}{dimensions}");
    for attr in ["unit", "quantity", "min", "max"] {
        if let Some(value) = c.modifications.get(attr) {
            result.push_str(&format!(" {attr}={value}"));
        }
    }
    if matches!(
        c.variability,
        Variability::Parameter(_) | Variability::Constant(_)
    ) && let Some(value) = &c.binding
    {
        result.push_str(&format!(" = {value}"));
    }
    result
}

fn revision(ids: &ast::ClassDefIndex<'_>, id: DefId) -> Option<u32> {
    for base in public_bases(ids, [id]) {
        let class = ids.get(base)?;
        for m in class.extends.iter().flat_map(|e| &e.modifications) {
            if let Expression::Modification { target, value, .. } = &m.expr
                && identifier(target) == Some("version")
            {
                return value.to_string().parse().ok().filter(|v| *v > 0);
            }
        }
    }
    None
}

fn fields(ids: &ast::ClassDefIndex<'_>, root: DefId, reverse: bool) -> BTreeMap<String, String> {
    let mut fields = BTreeMap::new();
    let mut todo = vec![(root, String::new(), Vec::new())];
    while let Some((id, prefix, mut stack)) = todo.pop() {
        if stack.contains(&id) {
            continue;
        }
        stack.push(id);
        let members = public_bases(ids, [id])
            .into_iter()
            .filter_map(|base| ids.get(base))
            .flat_map(|class| class.components.values())
            .filter(|c| !c.is_protected && (!prefix.is_empty() || c.name != "version"));
        for c in members {
            let name = format!("{prefix}{}", c.name);
            if fields.contains_key(&name) {
                continue;
            }
            fields.insert(name.clone(), field_type(ids, c, reverse));
            if let Some(child) = c.type_def_id
                && ids.get(child).is_some_and(|t| {
                    matches!(t.class_type, ClassType::Record | ClassType::Connector)
                })
            {
                todo.push((child, format!("{name}."), stack.clone()));
            }
        }
    }
    fields
}

/// Report the connector in the port's direction. Both halves must agree.
pub fn component_schema(ids: &ast::ClassDefIndex<'_>, id: DefId) -> Option<ComponentSchema> {
    let reverse = ids.local_name(id)?.ends_with("Slot");
    Some(ComponentSchema {
        version: revision(ids, id)?,
        members: fields(ids, id, reverse),
    })
}

fn compare(
    prefix: &str,
    port: ComponentSchema,
    mut slot: ComponentSchema,
    token: &Token,
    diags: &mut Vec<Diagnostic>,
) {
    if port.version != slot.version {
        diags.push(error(
            CONNECTOR,
            token,
            format!(
                "{prefix}Port and {prefix}Slot have different versions ({} and {})",
                port.version, slot.version
            ),
            "match the version on both halves",
        ));
    }
    for (name, left) in port.members {
        let right = slot.members.remove(&name);
        if right.as_ref() != Some(&left) {
            let right = right.as_deref().unwrap_or("missing");
            diags.push(error(CONNECTOR,token,format!("{prefix}Slot.{name} does not mirror {prefix}Port.{name} ({left}, found {right} after reversing directions)"),"match the type, units, dimensions and complementary direction"));
        }
    }
    for name in slot.members.keys() {
        diags.push(error(
            CONNECTOR,
            token,
            format!("{prefix}Port lacks {prefix}Slot.{name}"),
            "provide the same fields on both halves",
        ));
    }
}

pub(super) fn check(ctx: &Interfaces<'_, '_>, diags: &mut Vec<Diagnostic>) {
    let ids = ctx.ids;
    let components = ctx.descendants(Role::Component);
    for &id in &components {
        let Some(class) = ids.get(id) else {
            continue;
        };
        if class.partial {
            continue;
        }
        let Some(name) = ids.qualified_name(id) else {
            continue;
        };
        let Some(schema) = component_schema(ids, id) else {
            diags.push(error(
                CONNECTOR,
                &class.name,
                format!("{name} needs a positive component version"),
                "supply a positive integer version in extends",
            ));
            continue;
        };
        if class.class_type != ClassType::Connector
            || class.expandable
            || !(name.ends_with("Port") || name.ends_with("Slot"))
        {
            diags.push(error(
                CONNECTOR,
                &class.name,
                format!("{name} must be a closed Port or Slot connector"),
                "declare both halves of the component",
            ));
            continue;
        }
        let Some(prefix) = name.strip_suffix("Port") else {
            continue;
        };
        // A model-specific compilation unit need not include an unused sibling.
        let Some(peer) = ids.def_id_by_qualified_name(&format!("{prefix}Slot")) else {
            continue;
        };
        if !components.contains(&peer) || ids.get(peer).is_some_and(|p| p.partial) {
            diags.push(error(
                CONNECTOR,
                &class.name,
                format!("{prefix}Slot is not a concrete component"),
                "extend the component interface",
            ));
        } else if let Some(other) = component_schema(ids, peer) {
            compare(prefix, schema, other, &class.name, diags);
        }
    }
}
