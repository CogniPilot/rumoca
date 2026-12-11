//! Typed facts the explicit-RHS host targets are admitted on.
//!
//! Each fact is issued where the refresh view is built, from the Solve IR
//! types and the prepared implicit block the view is built from, and is the
//! same for every target. The built-in C and CasADi gates
//! (`codegen::explicit_host`) only compare these facts with what the target
//! can print; nothing reads the serialized view back.

use rumoca_core::Span;

/// One refresh block, in the order of the view's `blocks`.
#[derive(Debug, Clone, Copy)]
pub(in crate::codegen) struct BlockAdmission {
    /// The block is affine in its unknowns (Solve IR refresh owners).
    pub(in crate::codegen) affine: bool,
    /// A singleton whose row exactly assigns its unknown.
    pub(in crate::codegen) singleton_exact: bool,
    /// For an exact singleton, its isolation has an executable form: the
    /// row output's own value or an isolator program.
    pub(in crate::codegen) checked_isolator: bool,
    /// Source of the block's first row.
    pub(in crate::codegen) span: Option<Span>,
}

impl BlockAdmission {
    /// Settled without a nonlinear solve: affine, or an exact singleton.
    pub(in crate::codegen) fn settles_explicitly(&self) -> bool {
        self.affine || self.singleton_exact
    }
}

/// One step of a staged refresh plan.
#[derive(Debug, Clone, Copy)]
pub(in crate::codegen) enum StepAdmission {
    Assignments,
    ProjectComplete,
    /// Projects block `block`, from issued seeds when `seeded`.
    Project {
        block: usize,
        seeded: bool,
    },
}

/// One block of a plan's complete simultaneous projection.
#[derive(Debug, Clone, Copy)]
pub(in crate::codegen) struct CompleteEntry {
    pub(in crate::codegen) block: usize,
    /// Projecting it may invalidate an earlier block of the plan.
    pub(in crate::codegen) invalidates_earlier: bool,
}

/// One refresh plan of the primary chart.
#[derive(Debug, Clone, Default)]
pub(in crate::codegen) struct PlanAdmission {
    /// The complete projection a staged plan falls back to; `None` for a
    /// plan that is not staged.
    pub(in crate::codegen) complete: Option<Vec<CompleteEntry>>,
    pub(in crate::codegen) steps: Vec<StepAdmission>,
}

/// The initialization projection, present when it has residual rows.
#[derive(Debug, Clone)]
pub(in crate::codegen) struct InitAdmission {
    /// The initial rows read the settled algebraic view.
    pub(in crate::codegen) settled: bool,
    /// An unknown is a parameter slot (beyond the solver coordinates).
    pub(in crate::codegen) publishes_parameter: bool,
    /// An unknown is beyond the states: an algebraic or a parameter.
    pub(in crate::codegen) publishes_non_state: bool,
    /// The initialization refreshes delay channels.
    pub(in crate::codegen) refreshes_delays: bool,
    /// The tangent propagates through parameter binding updates.
    pub(in crate::codegen) binding_tangents: bool,
    /// The blocks the settled tangent linearizes.
    pub(in crate::codegen) tangent_blocks: Vec<usize>,
}

/// Every fact of one refresh view.
#[derive(Debug, Clone)]
pub(in crate::codegen) struct RefreshAdmission {
    pub(in crate::codegen) blocks: Vec<BlockAdmission>,
    pub(in crate::codegen) switching: bool,
    pub(in crate::codegen) state_manifold: bool,
    pub(in crate::codegen) init: Option<InitAdmission>,
    /// The primary chart's derivative and algebraic plans.
    pub(in crate::codegen) plans: [PlanAdmission; 2],
    /// Every tensor load of the assignment segments, residual rows and
    /// isolator groups reads a single lane.
    pub(in crate::codegen) single_lane_loads: bool,
}

impl RefreshAdmission {
    /// The source of block `block`.
    pub(in crate::codegen) fn block_span(&self, block: usize) -> Option<Span> {
        self.blocks.get(block).and_then(|block| block.span)
    }

    /// The source of the first block that has one, for a refusal of the
    /// view's whole shape.
    pub(in crate::codegen) fn first_span(&self) -> Option<Span> {
        self.blocks.iter().find_map(|block| block.span)
    }
}
