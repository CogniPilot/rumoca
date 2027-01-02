//! Standalone scalar plans with checked, allocation-free typed calls.
use super::{
    CodegenError, SolveTemplateRenderer, checked_dae_template_value, dae, solve,
    solve_render_context_value_with_handles,
};
use crate::codegen::{pure_call_families::fixed_scalar_owner, solve_lazy::SolveRenderHandle};
use std::sync::Arc;

impl SolveTemplateRenderer {
    /// Retain checked scalar call bodies from the very same lowering as the
    /// event rows. Derivatives normally use the inline plan. When an owner
    /// cannot be inlined, admit only an already scalar program with those
    /// typed calls. There is no tensor expansion or speculative inlining.
    pub fn new_owned_with_fixed_scalar_calls(
        problem: solve::SolveProblem,
        artifacts: solve::SolveArtifacts,
        calls: solve::SolvePureCallTable,
        dae: Option<&dae::Dae>,
    ) -> Result<Self, CodegenError> {
        let dae_entry = dae.map(checked_dae_template_value).transpose()?;
        let problem = Arc::new(problem);
        let calls = Arc::new(calls);
        let handle = SolveRenderHandle::standalone_with_calls(
            problem.clone(),
            Arc::new(artifacts),
            calls.clone(),
        );
        let mut renderer = solve_render_context_value_with_handles(handle, Some(""), dae_entry, 0)?;
        let owners = calls
            .owners()
            .iter()
            .map(fixed_scalar_owner)
            .collect::<Result<Vec<_>, _>>()?;
        if let Err(refusal) = renderer.require_scalar_derivative_programs()
            && !fixed_rows(&problem.continuous.derivative_rhs, &calls, &owners)
        {
            return Err(refusal);
        }
        renderer.context =
            minijinja::context! { fixed_scalar_owners => owners, ..renderer.context };
        Ok(renderer)
    }
}

fn fixed_rows(
    block: &solve::ComputeBlock,
    calls: &solve::SolvePureCallTable,
    owners: &[Option<serde_json::Value>],
) -> bool {
    let mut typed = false;
    for node in &block.nodes {
        let solve::ComputeNode::ScalarPrograms(programs) = node else {
            return false;
        };
        for op in programs.programs().iter().flatten() {
            if !fixed_op(op, calls, owners) {
                return false;
            }
            typed |= matches!(op, solve::LinearOp::PureCall { .. });
        }
    }
    typed
}

fn fixed_op(
    op: &solve::LinearOp,
    calls: &solve::SolvePureCallTable,
    owners: &[Option<serde_json::Value>],
) -> bool {
    use solve::LinearOp as Op;
    match op {
        Op::PureCall { site, .. } => {
            calls.matches_site(site)
                && owners
                    .get(site.owner().index() as usize)
                    .is_some_and(Option::is_some)
        }
        Op::Const { .. }
        | Op::LoadTime { .. }
        | Op::LoadY { .. }
        | Op::LoadP { .. }
        | Op::LoadIndexedP { .. }
        | Op::Move { .. }
        | Op::Unary { .. }
        | Op::Binary { .. }
        | Op::Compare { .. }
        | Op::Select { .. }
        | Op::StoreOutput { .. } => true,
        _ => false,
    }
}
