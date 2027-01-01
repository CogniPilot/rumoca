//! Environment threaded through constant folding, including the chain of
//! constant keys whose bindings are currently being expanded.
//!
//! A constant whose binding expands back into itself would otherwise fold
//! forever; the expansion chain lets the substituter report that as a spanned
//! diagnostic (`EF021`) instead of exhausting the stack.

use super::*;

/// One link of the chain of constant keys whose bindings are currently being
/// expanded. Stored as a stack-allocated linked list so the `Copy` environment
/// can be threaded through the recursive rewrite without allocating.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum SemanticConstantId {
    Occurrence(ConstantOccurrenceId),
    /// Two slots on one component can modify the same inherited declaration.
    ModifiedPackage {
        key: (rumoca_core::InstanceId, rumoca_core::DefId),
        declaration: rumoca_core::DefId,
    },
    /// A declaration as an element of the package a component's type is
    /// selected from (MLS §7.1, §7.3).
    Exposure {
        package: rumoca_core::DefId,
        declaration: rumoca_core::DefId,
    },
    Declaration(rumoca_core::DefId),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum ConstantExpansionId<'a> {
    Semantic(SemanticConstantId),
    Generated(&'a str),
}

pub(super) struct ConstantExpansion<'a> {
    pub(super) identity: ConstantExpansionId<'a>,
    pub(super) display: &'a str,
    pub(super) parent: Option<&'a ConstantExpansion<'a>>,
}

impl ConstantExpansion<'_> {
    fn contains(&self, identity: ConstantExpansionId<'_>) -> bool {
        self.display_for(identity).is_some()
    }

    fn display_for(&self, identity: ConstantExpansionId<'_>) -> Option<&str> {
        let mut frame = Some(self);
        while let Some(current) = frame {
            if current.identity == identity {
                return Some(current.display);
            }
            frame = current.parent;
        }
        None
    }

    /// Render the expansion chain oldest-first, ending at `key`.
    fn chain_to(&self, display: &str) -> String {
        let mut keys: Vec<&str> = Vec::new();
        let mut frame = Some(self);
        while let Some(current) = frame {
            keys.push(current.display);
            frame = current.parent;
        }
        keys.reverse();
        keys.push(display);
        keys.join(" -> ")
    }
}

#[derive(Clone, Copy)]
pub(super) struct ConstantSubstitutionEnv<'a> {
    pub(super) ctx: &'a Context,
    pub(super) live_vars: &'a rustc_hash::FxHashSet<String>,
    pub(super) locals: &'a HashSet<String>,
    pub(super) scope: &'a str,
    pub(super) prefer_scoped_parameters: bool,
    pub(super) expanding: Option<&'a ConstantExpansion<'a>>,
    /// The packages that expose the function whose body is being folded
    /// (see `function_exposures`), or the package a constant was read
    /// through; empty otherwise.
    pub(super) exposures: &'a [String],
}

impl<'a> ConstantSubstitutionEnv<'a> {
    pub(super) fn with_scope<'b>(&'b self, scope: &'b str) -> ConstantSubstitutionEnv<'b> {
        ConstantSubstitutionEnv {
            ctx: self.ctx,
            live_vars: self.live_vars,
            locals: self.locals,
            scope,
            prefer_scoped_parameters: self.prefer_scoped_parameters,
            expanding: self.expanding,
            exposures: self.exposures,
        }
    }

    /// True when the exact constant identity is already being folded further up
    /// the stack.
    pub(super) fn is_expanding(&self, identity: ConstantExpansionId<'_>) -> bool {
        self.expanding.is_some_and(|frame| frame.contains(identity))
    }

    pub(super) fn expansion_chain(&self, display: &str) -> String {
        match self.expanding {
            Some(frame) => frame.chain_to(display),
            None => display.to_string(),
        }
    }

    pub(super) fn expanding_display(&self, identity: ConstantExpansionId<'_>) -> Option<&str> {
        self.expanding.and_then(|frame| frame.display_for(identity))
    }
}
