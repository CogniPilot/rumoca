use std::collections::{HashMap, HashSet};

use rumoca_core::simulation_terminal::{TERMINAL_KIND_PREFIX, TerminalDeclaration};
use rumoca_core::{Causality, Span};
use serde::Serialize;

use super::{FmiCausality, FmiVariable};

#[derive(Debug, thiserror::Error)]
#[error("FMI terminal `{terminal}`: {reason} at {span:?}")]
pub struct FmiTerminalError {
    terminal: String,
    reason: String,
    span: Span,
}

/// The XML names of one terminal, validated against the same variable
/// inventory that prints modelDescription.xml. Type, value reference and
/// extents remain on those variable entries.
#[derive(Clone, Debug, Serialize)]
pub(super) struct TerminalPlan {
    name: String,
    kind: String,
    members: Vec<Member>,
}

#[derive(Clone, Debug, Serialize)]
struct Member {
    name: String,
    variable: String,
}

pub(super) fn lower(
    declarations: &[TerminalDeclaration],
    variables: &[FmiVariable],
) -> Result<Vec<TerminalPlan>, FmiTerminalError> {
    if declarations.is_empty() {
        return Ok(Vec::new());
    }
    let variables: HashMap<_, _> = variables.iter().map(|v| (v.name(), v)).collect();
    let mut names = HashSet::new();
    declarations
        .iter()
        .map(|terminal| {
            let name = terminal.path.as_str();
            let error = |reason, span| FmiTerminalError {
                terminal: name.to_owned(),
                reason,
                span,
            };
            if !names.insert(name) {
                return Err(error("duplicate terminal name".into(), terminal.span));
            }
            let (Some(component), Some(version)) = (terminal.component.as_deref(), terminal.version)
            else {
                return Err(error(
                    "expected one component class with a Port or Slot name and a positive evaluated version".into(),
                    terminal.span,
                ));
            };
            if terminal.members.is_empty() {
                return Err(error("no signal members".into(), terminal.span));
            }
            let mut member_names = HashSet::new();
            let members = terminal
                .members
                .iter()
                .map(|member| {
                    let name = member.name.as_str();
                    let variable = variables.get(member.variable.as_str()).ok_or_else(|| {
                        error(format!("member `{name}` has no FMI variable"), member.span)
                    })?;
                    let causality = match member.causality {
                        Causality::Input(_) => FmiCausality::Input,
                        Causality::Output(_) => FmiCausality::Output,
                        _ => return Err(error(format!("member `{name}` has no signal direction"), member.span)),
                    };
                    if variable.causality() != causality || variable.scalar_count() == 0 {
                        return Err(error(
                            format!("member `{name}` needs a nonempty FMI variable with {causality:?} causality"),
                            member.span,
                        ));
                    }
                    if !member_names.insert(name) {
                        return Err(error(format!("duplicate member `{name}`"), member.span));
                    }
                    Ok(Member {
                        name: name.to_owned(),
                        variable: variable.name().to_owned(),
                    })
                })
                .collect::<Result<_, _>>()?;
            Ok(TerminalPlan {
                name: name.to_owned(),
                kind: format!("{TERMINAL_KIND_PREFIX}.{component}.v{version}"),
                members,
            })
        })
        .collect()
}
