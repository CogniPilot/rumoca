use std::collections::HashSet;

use rumoca_core::simulation_terminal::{TerminalDeclaration, TerminalMemberDeclaration};
use rumoca_core::{ComponentPath, DefId, Expression, Literal, VarName, Variability};
use rumoca_ir_ast::{ClassDefIndex, InstanceOverlay};
use rumoca_ir_flat::Model;

pub(super) fn collect(
    flat: &Model,
    overlay: &InstanceOverlay,
    index: &ClassDefIndex<'_>,
) -> Vec<TerminalDeclaration> {
    let Some(marker) = index.def_id_by_qualified_name("Rumoca.Simulation.Core.PartialComponent")
    else {
        return Vec::new();
    };
    overlay
        .components
        .values()
        .filter(|instance| instance.is_connector_type && !instance.is_protected)
        .filter_map(|instance| {
            let path = instance.qualified_name.to_component_path();
            if path.len() != 1 {
                return None;
            }
            let classes = component_classes(index, instance.type_def_id?, marker);
            if classes.is_empty() {
                return None;
            }
            let component = if classes.len() == 1 {
                index.local_name(*classes.iter().next()?).and_then(|name| {
                    name.strip_suffix("Port")
                        .or_else(|| name.strip_suffix("Slot"))
                        .map(str::to_owned)
                })
            } else {
                None
            };
            let version_path = path.join(&ComponentPath::from_flat_path("version"));
            let version = flat
                .variables
                .get(&VarName::new(version_path.as_str()))
                .and_then(|variable| match variable.binding.as_ref()? {
                    Expression::Literal {
                        value: Literal::Integer(value),
                        ..
                    } => u32::try_from(*value).ok().filter(|version| *version > 0),
                    _ => None,
                });
            let members = flat
                .variables
                .values()
                .filter(|variable| {
                    !matches!(
                        variable.variability,
                        Variability::Constant(_) | Variability::Parameter(_)
                    )
                })
                .filter_map(|variable| {
                    let variable_path =
                        ComponentPath::from_component_reference(variable.component_ref.as_ref()?);
                    let name = variable_path.strip_prefix(&path)?;
                    // The FMI inventory has no variable for a zero-extent signal.
                    (!name.is_empty() && !matches!(variable.shape_size(), Ok(0))).then(|| {
                        TerminalMemberDeclaration {
                            variable: variable.name.clone(),
                            name,
                            causality: variable.causality.clone(),
                            span: variable.source_span,
                        }
                    })
                })
                .collect::<Vec<_>>();
            (!members.is_empty()).then_some(TerminalDeclaration {
                path,
                component,
                version,
                members,
                span: instance.source_location.span(),
            })
        })
        .collect()
}

/// Follow resolved bases. A connector subtype keeps the component name of the
/// declaration that directly extends the library's marker.
fn component_classes(index: &ClassDefIndex<'_>, root: DefId, marker: DefId) -> HashSet<DefId> {
    let mut classes = HashSet::new();
    let mut seen = HashSet::new();
    let mut pending = vec![root];
    while let Some(id) = pending.pop() {
        if !seen.insert(id) {
            continue;
        }
        if let Some(class) = index.get(id) {
            for base in class.extends.iter().filter_map(|base| base.base_def_id) {
                if base == marker {
                    classes.insert(id);
                } else {
                    pending.push(base);
                }
            }
        }
    }
    classes
}
