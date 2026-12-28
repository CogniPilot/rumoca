//! Action projections checked once for an immutable table and action inventory.

use super::*;

/// Projected actions depend on the complete value site and the immutable action
/// list. The caller must still validate the actual program, operation and site.
pub(super) struct AssertionActionIndex<'model> {
    pub(super) table: &'model SolvePureCallTable,
    pub(super) actions: &'model [SolveEventAction],
    by_owner: HashMap<SolvePureCallOwnerId, CheckedProjections<'model>>,
}

impl<'model> AssertionActionIndex<'model> {
    pub(super) fn new(
        table: &'model SolvePureCallTable,
        actions: &'model [SolveEventAction],
    ) -> Self {
        let mut sites = HashMap::new();
        let mut by_output: HashMap<_, Vec<usize>> = HashMap::new();
        for (index, action) in actions.iter().enumerate() {
            if let Some(recipe) = &action.assertion_projection
                && table.matches_site(recipe.site())
            {
                let owner = recipe.site().owner();
                sites.entry(owner).or_insert(recipe.site());
                by_output
                    .entry((owner, recipe.predicate_output()))
                    .or_default()
                    .push(index);
            }
        }
        let by_owner = sites
            .into_iter()
            .filter_map(|(owner, site)| {
                let projections = checked_projections(site, |output| {
                    by_output
                        .get(&(owner, output))
                        .into_iter()
                        .flatten()
                        .map(|&index| (index, &actions[index]))
                })?;
                Some((owner, projections))
            })
            .collect();
        Self {
            table,
            actions,
            by_owner,
        }
    }

    pub(super) fn projections(
        &self,
        site: &SolvePureCallSite,
    ) -> Option<CheckedProjections<'model>> {
        if !site
            .outputs()
            .iter()
            .any(|output| output.assertion_level().is_some())
        {
            return Some(Arc::default());
        }
        let projections = self.by_owner.get(&site.owner())?;
        // Owner ids only narrow the lookup. Only the exact complete site of the
        // checked group can consume it, even for independently reconstructed data.
        let recipe = projections.first()?.action.assertion_projection.as_ref()?;
        (recipe.site() == site).then(|| Arc::clone(projections))
    }
}

/// Construction scope for checking observation programs against one exact
/// pure-call table and its action list. It stores no execution results.
pub struct AssertionObservationChecker<'model> {
    table: &'model SolvePureCallTable,
    actions: &'model [SolveEventAction],
    index: Option<AssertionActionIndex<'model>>,
}

impl<'model> AssertionObservationChecker<'model> {
    pub fn new(table: &'model SolvePureCallTable, actions: &'model [SolveEventAction]) -> Self {
        Self {
            table,
            actions,
            index: None,
        }
    }

    /// A program without observations needs no witness. Otherwise check the
    /// register flow once and bind every observation, reporting the first
    /// owner whose invocation could not be checked.
    pub fn check_program(
        &mut self,
        program: &[LinearOp],
    ) -> Result<Option<AssertionProgramProof>, SolvePureCallOwnerId> {
        let mut observations = program
            .iter()
            .enumerate()
            .filter_map(|(operation, op)| {
                if let LinearOp::PureCallObservation { site, .. } = op {
                    Some((operation, site.value_site().owner()))
                } else {
                    None
                }
            })
            .peekable();
        let Some(&(_, first)) = observations.peek() else {
            return Ok(None);
        };
        let proof = AssertionProgramProof::derive(program).ok_or(first)?;
        let index = self
            .index
            .get_or_insert_with(|| AssertionActionIndex::new(self.table, self.actions));
        let checked = CheckedAssertionProgram { program };
        for (operation, owner) in observations {
            checked.indexed_invocation(operation, index).ok_or(owner)?;
        }
        Ok(Some(proof))
    }
}
