//! Greedy Cellier-style tearing for algebraic loops.
//!
//! Converts an N-equation algebraic loop into K iteration (tear) variables
//! plus (N-K) causally ordered steps, reducing the nonlinear solve dimension.
//!
//! # References
//!
//! Tearing an algebraic loop down to a small residual set solved by Newton,
//! with the remaining unknowns recovered by causal back-substitution, is H.
//! Elmqvist and M. Otter, "Methods for tearing systems of equations in
//! object-oriented modelling", Proceedings of ESM'94, European Simulation
//! Multiconference, Barcelona, 1994, pp. 326-332. The heuristic this module
//! implements, and the reason a minimum tear set is not required for
//! correctness, are F. E. Cellier and E. Kofman, "Continuous System
//! Simulation", Springer 2006, chapter 7. Choosing a minimum tear set is
//! NP-hard, which is why every implementation including this one is greedy.

mod causal_paths;
#[cfg(test)]
mod cost_tests;

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

/// Result of tearing an algebraic loop.
#[derive(Debug, Clone)]
pub struct TearingResult {
    /// Indices of tear (iteration) variables within the block's unknown list.
    pub tear_var_local_indices: Vec<usize>,
    /// Indices of residual equations within the block's equation list.
    /// Same count as `tear_var_local_indices`.
    pub residual_eq_local_indices: Vec<usize>,
    /// Causal steps: (equation local index, variable local index) in solve order.
    pub causal_sequence: Vec<(usize, usize)>,
}

/// Repeatedly find equations with exactly 1 remaining unknown and solve them causally.
///
/// When multiple equations can solve for the same variable, prefer the equation
/// with fewer total unknowns (less coupling, more likely to be well-conditioned).
fn resolve_causal_equations(
    remaining_eqs: &mut BTreeSet<usize>,
    remaining_unknowns: &mut BTreeSet<usize>,
    causal_sequence: &mut Vec<(usize, usize)>,
    eq_unknowns: &[HashSet<usize>],
    causal_candidates: &[HashSet<usize>],
) {
    let mut changed = true;
    while changed {
        changed = false;
        // Build map: variable → list of (equation, eq_total_unknowns)
        // This lets us resolve conflicts deterministically
        let mut var_to_eqs: BTreeMap<usize, Vec<(usize, usize)>> = BTreeMap::new();
        for &eq in remaining_eqs.iter() {
            if let Some(var) =
                unique_live_causal_candidate(eq, remaining_unknowns, eq_unknowns, causal_candidates)
            {
                var_to_eqs
                    .entry(var)
                    .or_default()
                    .push((eq, eq_unknowns[eq].len()));
            }
        }

        // For each variable that can be solved, pick the best equation:
        // prefer fewer total unknowns (simpler equation), then lower index (deterministic)
        for (var, mut candidates) in var_to_eqs {
            if !remaining_unknowns.contains(&var) {
                continue;
            }
            candidates.sort_by_key(|&(eq, total)| (total, eq));
            let (best_eq, _) = candidates[0];
            causal_sequence.push((best_eq, var));
            remaining_eqs.remove(&best_eq);
            remaining_unknowns.remove(&var);
            changed = true;
        }
    }
}

fn unique_live_causal_candidate(
    equation: usize,
    remaining_unknowns: &BTreeSet<usize>,
    equation_unknowns: &[HashSet<usize>],
    causal_candidates: &[HashSet<usize>],
) -> Option<usize> {
    let mut live = equation_unknowns[equation]
        .iter()
        .copied()
        .filter(|variable| remaining_unknowns.contains(variable));
    let variable = live.next()?;
    (live.next().is_none() && causal_candidates[equation].contains(&variable)).then_some(variable)
}

/// Count how many remaining equations reference each remaining unknown.
fn count_var_appearances(
    remaining_eqs: &BTreeSet<usize>,
    eq_unknowns: &[HashSet<usize>],
    remaining_unknowns: &BTreeSet<usize>,
) -> BTreeMap<usize, usize> {
    let mut var_count: BTreeMap<usize, usize> = BTreeMap::new();
    for &eq in remaining_eqs {
        for &v in &eq_unknowns[eq] {
            if remaining_unknowns.contains(&v) {
                *var_count.entry(v).or_insert(0) += 1;
            }
        }
    }
    var_count
}

/// The number of remaining equations that tearing `tear_var` leaves with exactly
/// one live unknown the equation can solve causally. [`UnlockCounts`] answers
/// this for every unknown in one pass; this direct count is its reference.
#[cfg(test)]
fn causal_steps_unlocked_by_tearing(
    tear_var: usize,
    remaining_eqs: &BTreeSet<usize>,
    remaining_unknowns: &BTreeSet<usize>,
    eq_unknowns: &[HashSet<usize>],
    causal_candidates: &[HashSet<usize>],
) -> usize {
    remaining_eqs
        .iter()
        .filter(|&&eq| {
            let mut live = eq_unknowns[eq]
                .iter()
                .copied()
                .filter(|var| remaining_unknowns.contains(var) && *var != tear_var);
            let Some(candidate) = live.next() else {
                return false;
            };
            live.next().is_none() && causal_candidates[eq].contains(&candidate)
        })
        .count()
}

/// [`causal_steps_unlocked_by_tearing`] for every remaining unknown from one pass
/// over the remaining equations. Tearing `v` removes it from each equation's live
/// unknowns, so an equation unlocks exactly when its live set without `v` is a
/// single causal candidate: a lone live candidate `c` unlocks for every `v` but
/// `c`, and a live pair `{a, b}` unlocks for `a` when `b` is a candidate and for
/// `b` when `a` is. Larger live sets never unlock.
struct UnlockCounts {
    lone: usize,
    lone_on: HashMap<usize, usize>,
    paired: HashMap<usize, usize>,
}

impl UnlockCounts {
    fn count(
        remaining_eqs: &BTreeSet<usize>,
        remaining_unknowns: &BTreeSet<usize>,
        eq_unknowns: &[HashSet<usize>],
        causal_candidates: &[HashSet<usize>],
    ) -> Self {
        let mut unlocks = Self {
            lone: 0,
            lone_on: HashMap::new(),
            paired: HashMap::new(),
        };
        for &eq in remaining_eqs {
            let mut live = eq_unknowns[eq]
                .iter()
                .copied()
                .filter(|var| remaining_unknowns.contains(var));
            let Some(first) = live.next() else {
                continue;
            };
            let candidates = &causal_candidates[eq];
            match (live.next(), live.next()) {
                (None, _) if candidates.contains(&first) => {
                    unlocks.lone += 1;
                    *unlocks.lone_on.entry(first).or_default() += 1;
                }
                (Some(second), None) => unlocks.count_pair(candidates, first, second),
                _ => {}
            }
        }
        unlocks
    }

    /// A live pair unlocks each member whose partner the equation can solve.
    fn count_pair(&mut self, candidates: &HashSet<usize>, first: usize, second: usize) {
        if candidates.contains(&second) {
            *self.paired.entry(first).or_default() += 1;
        }
        if candidates.contains(&first) {
            *self.paired.entry(second).or_default() += 1;
        }
    }

    fn for_tear(&self, tear_var: usize) -> usize {
        self.lone - self.lone_on.get(&tear_var).copied().unwrap_or(0)
            + self.paired.get(&tear_var).copied().unwrap_or(0)
    }
}

/// Apply greedy Cellier-style tearing to an algebraic loop.
///
/// Given equations `eq_indices` and unknowns `var_indices` of equal length N,
/// with `eq_unknowns[i]` giving the set of unknown local indices referenced
/// by equation i:
///
/// 1. Repeatedly find equations with exactly 1 remaining unknown → solve causally.
///    When multiple equations compete for the same variable, prefer the one
///    with fewer total unknowns (less coupling).
/// 2. When stuck, pick the unknown appearing in the most remaining equations
///    as a tear variable and remove it from the "remaining" set.
/// 3. Repeat until all equations are causal or assigned as residuals.
///
/// Returns `None` if tearing makes no progress (all equations reference all unknowns).
pub fn tear_algebraic_loop(n: usize, eq_unknowns: &[HashSet<usize>]) -> Option<TearingResult> {
    tear_algebraic_loop_with_causal_candidates(n, eq_unknowns, eq_unknowns)
}

/// Apply greedy Cellier-style tearing while restricting which equation/unknown
/// pairs may become exact causal assignments.
///
/// `causal_candidates[e]` contains the variables that equation `e` can solve
/// exactly. Genuinely implicit equations therefore remain tear residuals.
/// Compare the complete plans from immediate causal progress and variable
/// degree priorities; local connector progress can increase the final tear set.
/// A variable with no proven isolator must be a tear in every valid plan.
/// Seeding those tears can avoid unnecessary guesses earlier in the search.
/// Preserve a direct residual if seeding would leave every reduced
/// coefficient dependent on multiple indirect paths. Otherwise prefer
/// the smaller complete plan, retaining the earlier one on ties.
pub fn tear_algebraic_loop_with_causal_candidates(
    n: usize,
    eq_unknowns: &[HashSet<usize>],
    causal_candidates: &[HashSet<usize>],
) -> Option<TearingResult> {
    if n == 0 {
        return None;
    }
    if eq_unknowns.len() != n || causal_candidates.len() != n {
        return None;
    }

    let search = |seed: &[usize]| {
        let mut best = None;
        for priority in [TearPriority::CausalUnlocks, TearPriority::VariableDegree] {
            let candidate = tear_with_priority(n, eq_unknowns, causal_candidates, priority, seed);
            best = smaller_plan(best, candidate);
            if best
                .as_ref()
                .is_some_and(|p| p.tear_var_local_indices.len() == seed.len().max(1))
            {
                break;
            }
        }
        best
    };
    let ordinary = search(&[]);
    if ordinary
        .as_ref()
        .is_some_and(|p| p.tear_var_local_indices.len() == 1)
        || std::ptr::eq(eq_unknowns, causal_candidates)
    {
        return ordinary;
    }
    let mut must_tear = vec![false; n];
    for &variable in eq_unknowns.iter().flatten() {
        *must_tear.get_mut(variable)? = true;
    }
    for &variable in causal_candidates.iter().flatten() {
        *must_tear.get_mut(variable)? = false;
    }
    let required: Vec<_> = (0..n).filter(|&i| must_tear[i]).collect();
    if required.is_empty()
        || ordinary
            .as_ref()
            .is_some_and(|p| required.len() >= p.tear_var_local_indices.len())
    {
        return ordinary;
    }
    let seeded = search(&required);
    if let (Some(first), Some(next)) = (&ordinary, &seeded)
        && next.tear_var_local_indices.len() < first.tear_var_local_indices.len()
        && causal_paths::loses_direct_balance(first, next, eq_unknowns)
    {
        return ordinary;
    }
    smaller_plan(ordinary, seeded)
}

fn smaller_plan(
    first: Option<TearingResult>,
    second: Option<TearingResult>,
) -> Option<TearingResult> {
    first
        .into_iter()
        .chain(second)
        .min_by_key(|p| p.tear_var_local_indices.len())
}

#[derive(Clone, Copy)]
enum TearPriority {
    CausalUnlocks,
    VariableDegree,
}

impl TearPriority {
    fn score(
        self,
        unlocked: usize,
        degree: usize,
        variable: usize,
    ) -> (usize, usize, std::cmp::Reverse<usize>) {
        let (first, second) = match self {
            Self::CausalUnlocks => (unlocked, degree),
            Self::VariableDegree => (degree, unlocked),
        };
        (first, second, std::cmp::Reverse(variable))
    }
}

fn tear_with_priority(
    n: usize,
    eq_unknowns: &[HashSet<usize>],
    causal_candidates: &[HashSet<usize>],
    priority: TearPriority,
    seed: &[usize],
) -> Option<TearingResult> {
    let mut remaining_eqs: BTreeSet<usize> = (0..n).collect();
    let mut remaining_unknowns: BTreeSet<usize> = (0..n).collect();
    let mut causal_sequence: Vec<(usize, usize)> = Vec::new();
    let mut tear_vars = seed.to_vec();
    for variable in seed {
        remaining_unknowns.remove(variable);
    }

    loop {
        resolve_causal_equations(
            &mut remaining_eqs,
            &mut remaining_unknowns,
            &mut causal_sequence,
            eq_unknowns,
            causal_candidates,
        );

        if remaining_eqs.is_empty() {
            break;
        }

        let var_count = count_var_appearances(&remaining_eqs, eq_unknowns, &remaining_unknowns);
        let unlocks = UnlockCounts::count(
            &remaining_eqs,
            &remaining_unknowns,
            eq_unknowns,
            causal_candidates,
        );

        if var_count.is_empty() {
            // No progress possible
            break;
        }

        let &tear_var = var_count
            .iter()
            .max_by_key(|&(v, count)| priority.score(unlocks.for_tear(*v), *count, *v))
            .map(|(v, _)| v)
            .unwrap();

        tear_vars.push(tear_var);
        remaining_unknowns.remove(&tear_var);
        // Don't remove any equation — they become potential causal or residual
    }

    // The remaining equations are the residual equations (driven by LM)
    let mut residual_eqs: Vec<usize> = remaining_eqs.into_iter().collect();
    residual_eqs.sort_unstable();

    // Only useful if we actually reduced the dimension
    if tear_vars.is_empty() || tear_vars.len() >= n {
        return None;
    }

    // Sanity: residual count should equal tear var count
    if residual_eqs.len() != tear_vars.len() {
        return None;
    }

    Some(TearingResult {
        tear_var_local_indices: tear_vars,
        residual_eq_local_indices: residual_eqs,
        causal_sequence,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_tear_linear_chain() {
        // 3 equations: eq0 has {v0}, eq1 has {v0, v1}, eq2 has {v1, v2}
        // All can be solved causally: eq0→v0, eq1→v1, eq2→v2
        let eq_unknowns = vec![
            HashSet::from([0]),
            HashSet::from([0, 1]),
            HashSet::from([1, 2]),
        ];
        let result = tear_algebraic_loop(3, &eq_unknowns);
        // Fully causal — no tear vars needed, but our function returns None
        // when tear_vars is empty (meaning the block isn't really a loop).
        // `tear_algebraic_loop` returns `None` whenever `tear_vars` is empty,
        // so the second half of the old `is_none() || …tear_var_local_indices
        // .is_empty()` disjunction was unreachable and merely made the
        // assertion read as if it tolerated two outcomes.
        assert!(result.is_none(), "a fully causal chain is not a tear loop");
    }

    #[test]
    fn test_tear_simple_2x2_loop() {
        // 2 equations forming a loop: eq0 has {v0, v1}, eq1 has {v0, v1}
        let eq_unknowns = vec![HashSet::from([0, 1]), HashSet::from([0, 1])];
        let result = tear_algebraic_loop(2, &eq_unknowns);
        assert!(result.is_some());
        let r = result.unwrap();
        assert_eq!(r.tear_var_local_indices.len(), 1);
        assert_eq!(r.residual_eq_local_indices.len(), 1);
        assert_eq!(r.causal_sequence.len(), 1);
    }

    #[test]
    fn test_tear_3x3_with_one_tear() {
        // 3-equation loop where tearing one var makes the rest causal
        // eq0: {v0, v1}, eq1: {v1, v2}, eq2: {v0, v2}
        let eq_unknowns = vec![
            HashSet::from([0, 1]),
            HashSet::from([1, 2]),
            HashSet::from([0, 2]),
        ];
        let result = tear_algebraic_loop(3, &eq_unknowns);
        assert!(result.is_some());
        let r = result.unwrap();
        // Should need only 1 tear variable
        assert_eq!(r.tear_var_local_indices.len(), 1);
        assert_eq!(r.causal_sequence.len(), 2);
        assert_eq!(r.residual_eq_local_indices.len(), 1);
    }

    #[test]
    fn tearing_respects_exact_causal_candidates() {
        let eq_unknowns = vec![HashSet::from([0, 1]), HashSet::from([0, 1])];
        let candidates = vec![HashSet::from([0]), HashSet::new()];
        let result = tear_algebraic_loop_with_causal_candidates(2, &eq_unknowns, &candidates)
            .expect("one exact causal assignment should reduce the loop");

        assert_eq!(result.tear_var_local_indices, vec![1]);
        assert_eq!(result.residual_eq_local_indices, vec![1]);
        assert_eq!(result.causal_sequence, vec![(0, 0)]);
    }

    #[test]
    fn tearing_without_causal_assignments_does_not_claim_reduction() {
        let eq_unknowns = vec![HashSet::from([0, 1]), HashSet::from([0, 1])];
        let candidates = vec![HashSet::new(), HashSet::new()];

        assert!(tear_algebraic_loop_with_causal_candidates(2, &eq_unknowns, &candidates).is_none());
    }
}
