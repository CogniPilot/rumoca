//! Exact immutable source identity of a relation actually derived by the
//! pattern authority. This proof is erased from wire and cannot be minted from
//! a shape, a caller's dependency list, or a digest.
use super::*;
use crate::{
    AlgebraicProjectionPlan, ComputeBlock, InitializationProjectionBlock, ProjectionBlocks,
    ScalarSlot, SolveArtifacts, SolveProblem,
};

#[derive(Debug)]
pub(super) enum PatternAuthority {
    Unbound,
    Scalar(ScalarProgramBlock),
    Compute(Arc<ComputeBlock>),
    Projection {
        source: StructuralPattern,
        rows: Box<[usize]>,
        columns: Box<[usize]>,
    },
    State {
        derivative: StructuralPattern,
        implicit: Option<StructuralPattern>,
        stages: ProjectionBlocks,
        state_count: usize,
        solver_count: usize,
    },
    Initialization(Box<InitializationAuthority>),
}

#[derive(Debug)]
pub(super) struct InitializationAuthority {
    residual: StructuralPattern,
    updates: Option<ScalarProgramBlock>,
    implicit: ScalarProgramBlock,
    update_targets: Box<[ScalarSlot]>,
    algebraic_stages: ProjectionBlocks,
    solver_count: usize,
    rows: Box<[usize]>,
    unknowns: Box<[ScalarSlot]>,
}

impl StructuralPattern {
    pub(super) fn with_authority(mut self, authority: PatternAuthority) -> Self {
        // All callers attach only to a newly issued, unshared pattern. No
        // previously published certificate may acquire a different source.
        Arc::get_mut(&mut self.owner)
            .expect("fresh structural pattern owner")
            .authority = authority;
        self
    }
    fn same_owner(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.owner, &other.owner)
    }
    fn conservative_full(&self) -> bool {
        matches!(self.view(), StructuralPatternView::Full)
    }

    /// Derive once from the exact immutable JVP allocation. Later checked
    /// model admission borrows the same allocation; it never reruns AD or
    /// enumerates the sparsity relation merely to detect substitutions.
    pub fn derive_from_owned_compute_jvp(
        block: &Arc<ComputeBlock>,
        rows: usize,
        columns: usize,
        span: Span,
    ) -> Result<Self, StructuralPatternError> {
        block
            .validate_shape_contract("structural JVP owner")
            .map_err(|error| dependency_error(error.to_string(), Some(span)))?;
        let pattern = if let [crate::ComputeNode::ScalarPrograms(source)] = block.nodes.as_slice() {
            Self::derive_from_scalar_jvp(source, rows, columns, span)?
        } else {
            Self::derive_from_compute_jvp(block, rows, columns, span)?
        };
        Ok(pattern.with_authority(PatternAuthority::Compute(Arc::clone(block))))
    }

    pub(crate) fn owns_compute(&self, block: &Arc<ComputeBlock>) -> bool {
        self.conservative_full()
            || matches!(&self.owner.authority,PatternAuthority::Compute(source) if Arc::ptr_eq(source,block))
    }
    pub(crate) fn owns_scalar(&self, block: &ScalarProgramBlock) -> bool {
        self.conservative_full()
            || matches!(&self.owner.authority,PatternAuthority::Scalar(source) if source.shares_program_owner(block))
    }
    pub(crate) fn owns_projection(&self, source: &Self, rows: &[usize], columns: &[usize]) -> bool {
        self.conservative_full()
            || matches!(&self.owner.authority,PatternAuthority::Projection{source:owner,rows:owned_rows,columns:owned_columns} if owner.same_owner(source) && owned_rows.as_ref()==rows && owned_columns.as_ref()==columns)
    }
    /// Fast path for a projection applied to the exact retained scalar JVP
    /// (either standalone or the sole scalar node of an owned compute block).
    /// A materialized tensor/heterogeneous view needs its own dependency check.
    pub(crate) fn owns_projected_scalar(
        &self,
        source: &ScalarProgramBlock,
        rows: &[usize],
        columns: &[usize],
    ) -> bool {
        if self.conservative_full() {
            return true;
        }
        let matches_scalar = |pattern: &Self| match &pattern.owner.authority {
            PatternAuthority::Scalar(owner) => owner.shares_program_owner(source),
            PatternAuthority::Compute(owner) => {
                matches!(owner.nodes.as_slice(), [crate::ComputeNode::ScalarPrograms(block)] if block.shares_program_owner(source))
            }
            _ => false,
        };
        if let PatternAuthority::Projection {
            source: parent,
            rows: owned_rows,
            columns: owned_columns,
        } = &self.owner.authority
        {
            return owned_rows.as_ref() == rows
                && owned_columns.as_ref() == columns
                && matches_scalar(parent);
        }
        rows.iter().copied().eq(0..rows.len())
            && columns.iter().copied().eq(0..columns.len())
            && matches_scalar(self)
    }

    pub(crate) fn owns_state(
        &self,
        derivative: &Self,
        implicit: Option<&Self>,
        plan: &AlgebraicProjectionPlan,
        state_count: usize,
        solver_count: usize,
    ) -> bool {
        self.conservative_full()
            || matches!(&self.owner.authority,PatternAuthority::State{derivative:owner,implicit:owner_implicit,stages,state_count:states,solver_count:solver}
            if owner.same_owner(derivative) && match (owner_implicit,implicit) {(Some(a),Some(b))=>a.same_owner(b),(None,None)=>true,_=>false}
            && stages.shares_stage_owner(&plan.blocks) && *states==state_count && *solver==solver_count)
    }
    pub(super) fn with_initialization_authority(
        self,
        residual: &Self,
        problem: &SolveProblem,
        artifacts: &SolveArtifacts,
        block: &InitializationProjectionBlock,
    ) -> Self {
        self.with_authority(PatternAuthority::Initialization(Box::new(
            InitializationAuthority {
                residual: residual.clone(),
                updates: artifacts.initialization.update_jacobian_v.clone(),
                implicit: artifacts.continuous.implicit_jacobian_v_scalar.clone(),
                update_targets: problem.initialization.update_targets().into(),
                algebraic_stages: problem.continuous.algebraic_projection_plan.blocks.clone(),
                solver_count: problem.solver_scalar_count(),
                rows: block.rows.as_slice().into(),
                unknowns: block.unknowns.as_slice().into(),
            },
        )))
    }
    pub(crate) fn owns_initialization_projection(
        &self,
        residual: &Self,
        problem: &SolveProblem,
        artifacts: &SolveArtifacts,
        block: &InitializationProjectionBlock,
    ) -> bool {
        self.conservative_full()
            || matches!(&self.owner.authority,PatternAuthority::Initialization(owner)
            if owner.residual.same_owner(residual)
            && match (&owner.updates,&artifacts.initialization.update_jacobian_v){(Some(a),Some(b))=>a.shares_program_owner(b),(None,None)=>true,_=>false}
            && owner.implicit.shares_program_owner(&artifacts.continuous.implicit_jacobian_v_scalar)
            && owner.update_targets.as_ref()==problem.initialization.update_targets()
            && owner.algebraic_stages.shares_stage_owner(&problem.continuous.algebraic_projection_plan.blocks)
            && owner.solver_count==problem.solver_scalar_count()
            && owner.rows.as_ref()==block.rows.as_slice() && owner.unknowns.as_ref()==block.unknowns.as_slice())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture_span() -> Span {
        Span::from_offsets(
            rumoca_core::SourceId::from_source_name("owned_sparsity.mo"),
            0,
            1,
        )
    }
    fn block() -> Arc<ComputeBlock> {
        Arc::new(ComputeBlock::from_scalar_program_block(
            ScalarProgramBlock::with_source_span(
                vec![vec![
                    LinearOp::LoadSeed { dst: 0, index: 0 },
                    LinearOp::StoreOutput { src: 0 },
                ]],
                fixture_span().require_provenance("owner fixture").unwrap(),
            )
            .unwrap(),
        ))
    }
    #[test]
    fn equal_but_foreign_jvp_cannot_reuse_an_omitting_pattern() {
        let source = block();
        let independent = block();
        let pattern =
            StructuralPattern::derive_from_owned_compute_jvp(&source, 1, 2, fixture_span())
                .unwrap();
        assert!(pattern.contains(0, 0));
        assert!(!pattern.contains(0, 1));
        assert!(pattern.owns_compute(&source.clone()));
        assert!(!pattern.owns_compute(&independent));
        let projection = pattern.project(&[0], &[0, 1]).unwrap();
        assert!(projection.owns_projection(&pattern, &[0], &[0, 1]));
        assert!(!projection.owns_projection(&pattern, &[0], &[1, 0]));
        let independently_derived =
            StructuralPattern::derive_from_owned_compute_jvp(&independent, 1, 2, fixture_span())
                .unwrap();
        assert_eq!(pattern, independently_derived);
        assert!(!projection.owns_projection(&independently_derived, &[0], &[0, 1]));
    }
}
