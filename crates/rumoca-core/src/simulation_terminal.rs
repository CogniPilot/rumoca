//! The authored interface of one public Rumoca.Simulation connector.

use crate::{Causality, ComponentPath, Span, VarName};
use serde::{Deserialize, Serialize};

pub const TERMINAL_KIND_PREFIX: &str = "org.cognipilot.rumoca.simulation";
pub const TERMINALS_FILE: &str = "terminalsAndIcons/terminalsAndIcons.xml";

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TerminalDeclaration {
    pub path: ComponentPath,
    /// Short name of the component, without its Port or Slot suffix.
    pub component: Option<String>,
    pub version: Option<u32>,
    pub members: Vec<TerminalMemberDeclaration>,
    pub span: Span,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TerminalMemberDeclaration {
    pub variable: VarName,
    pub name: ComponentPath,
    pub causality: Causality,
    pub span: Span,
}
