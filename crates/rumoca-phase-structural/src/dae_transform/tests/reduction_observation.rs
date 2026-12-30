//! Permanent focused regressions for the observation-only reduction seam.
//!
//! Both fixtures already exist for other reasons — the accumulated-holonomic
//! and accumulated-direct-demotion batteries — and are reused here rather
//! than duplicated, so a wave landing that changes an unrelated part of the
//! reducer cannot desynchronize two copies of the same model. Assertions
//! avoid exact residue/round counts and name matching for the same reason:
//! they check the shape the design proof guarantees (non-increasing residue,
//! a strict decrease somewhere, a terminal `Sorted`), not incidental current
//! numbers.

use super::equalities::independent_holonomic_model;
use super::*;

fn selected_residues(report: &ReductionReport, lane: ReductionLane) -> Vec<(usize, Option<usize>)> {
    report
        .records
        .iter()
        .filter_map(|record| match record {
            ReductionRecord::Selected {
                lane: record_lane,
                residue_before,
                residue_after,
                ..
            } if *record_lane == lane => Some((*residue_before, *residue_after)),
            _ => None,
        })
        .collect()
}

fn assert_monotonic_chain_to_sorted(residues: &[(usize, Option<usize>)]) {
    assert!(!residues.is_empty(), "at least one round must be accepted");
    let mut saw_strict_decrease = false;
    for window in residues.windows(2) {
        let (_, previous_after) = window[0];
        let (next_before, _) = window[1];
        assert_eq!(
            previous_after,
            Some(next_before),
            "one round's residue must hand off exactly to the next round's"
        );
    }
    for &(before, after) in residues {
        match after {
            Some(after) => {
                assert!(
                    after <= before,
                    "an accepted round must never raise the residue"
                );
                saw_strict_decrease |= after < before;
            }
            None => saw_strict_decrease = true,
        }
    }
    assert!(
        saw_strict_decrease,
        "the accumulation must strictly shrink the residue somewhere"
    );
    let (_, last_after) = *residues.last().expect("checked non-empty above");
    assert_eq!(
        last_after, None,
        "the last accepted round in a lane that alone resolves the system must fully match"
    );
}

#[test]
fn accepted_rounds_shrink_the_residue_monotonically() {
    let holonomic_model = independent_holonomic_model();
    let (result, report) = inspect_prepare_for_solve(&holonomic_model);
    assert!(
        result.is_ok(),
        "the two independent holonomic constraints must still accumulate to a regular system"
    );
    let holonomic_residues = selected_residues(&report, ReductionLane::Holonomic);
    assert_monotonic_chain_to_sorted(&holonomic_residues);
    assert!(
        holonomic_residues.len() >= 2,
        "each independent constraint contributes its own accepted holonomic round"
    );
    assert!(
        report.records.iter().any(|record| matches!(
            record,
            ReductionRecord::Candidates {
                lane: ReductionLane::Holonomic,
                group: ReductionCandidateGroup::Holonomic,
                discovered,
            } if *discovered >= 1
        )),
        "an accepted holonomic round must have discovered at least one candidate"
    );
    assert!(
        matches!(
            report.records.last(),
            Some(ReductionRecord::Stopped {
                outcome: ReductionStop::Sorted
            })
        ),
        "the report's last event must be the terminal disposition"
    );

    let direct_model = independent_constraint_model(false);
    let (result, report) = inspect_prepare_for_solve(&direct_model);
    assert!(
        result.is_ok(),
        "the two independently direct-defined states must still accumulate to a regular system"
    );
    let direct_residues = selected_residues(&report, ReductionLane::Direct);
    assert_monotonic_chain_to_sorted(&direct_residues);
    assert!(
        direct_residues.len() >= 2,
        "each independently direct-defined state contributes its own accepted round"
    );
    assert!(
        matches!(
            report.records.last(),
            Some(ReductionRecord::Stopped {
                outcome: ReductionStop::Sorted
            })
        ),
        "the report's last event must be the terminal disposition"
    );
}

pub(super) fn assert_prepared_dae_matches(plain: &PreparedDae<'_>, traced: &PreparedDae<'_>) {
    let PreparedDae::Transformed {
        dae: plain_dae,
        manifold: plain_manifold,
        pins: plain_pins,
        ..
    } = plain
    else {
        panic!("fixture requires index reduction");
    };
    let PreparedDae::Transformed {
        dae: traced_dae,
        manifold: traced_manifold,
        pins: traced_pins,
        ..
    } = traced
    else {
        panic!("fixture requires index reduction");
    };
    assert_eq!(
        serde_json::to_vec(&**plain_dae).expect("plain replacement serializes"),
        serde_json::to_vec(&**traced_dae).expect("traced replacement serializes"),
        "recording an observer must not change the prepared DAE"
    );
    assert_eq!(
        plain_manifold, traced_manifold,
        "recording an observer must not change the manifold"
    );
    assert_eq!(plain_pins.len(), traced_pins.len());
    for (plain, traced) in plain_pins.iter().zip(traced_pins.iter()) {
        assert_eq!(plain.coordinate, traced.coordinate);
        assert_eq!(plain.value, traced.value);
        assert_eq!(plain.role, traced.role);
        assert_eq!(plain.source, traced.source);
        assert_eq!(plain.provenance, traced.provenance);
    }
}

#[test]
fn recording_observer_is_inert() {
    let holonomic_model = independent_holonomic_model();
    let plain = prepare_for_solve(&holonomic_model).expect("the plain seam reduces the fixture");
    let (traced, _report) = inspect_prepare_for_solve(&holonomic_model);
    let traced = traced.expect("the traced seam reduces the same fixture the same way");
    assert_prepared_dae_matches(&plain, &traced);

    let direct_model = independent_constraint_model(false);
    let plain = prepare_for_solve(&direct_model).expect("the plain seam reduces the fixture");
    let (traced, _report) = inspect_prepare_for_solve(&direct_model);
    let traced = traced.expect("the traced seam reduces the same fixture the same way");
    assert_prepared_dae_matches(&plain, &traced);
}

#[test]
fn regular_inspection_records_a_borrowed_terminal() {
    let source = independent_constraint_model(false);
    let prepared = prepare_for_solve(&source).expect("fixture reduces to a regular system");
    let (result, report) = inspect_prepare_for_solve(prepared.as_dae());
    assert!(matches!(result, Ok(PreparedDae::Borrowed { .. })));
    assert!(matches!(
        report.records.last(),
        Some(ReductionRecord::Stopped {
            outcome: ReductionStop::Borrowed
        })
    ));
}

#[test]
fn source_backed_reducer_records_held_and_pristine_vacuous_rejection_end_to_end() {
    let source = constrained_state_model(
        false,
        FixtureFeatures {
            holonomic: true,
            ..FixtureFeatures::default()
        },
    )
    .0;
    let (result, report) = inspect_prepare_for_solve(&source);
    assert!(matches!(result, Err(StructuralError::Singular { .. })));

    let direct_held = report
        .records
        .iter()
        .position(|record| {
            matches!(
                record,
                ReductionRecord::Attempt {
                    lane: ReductionLane::Direct,
                    outcome: ReductionOutcome::Held { .. },
                    ..
                }
            )
        })
        .expect("the source-shaped direct demotion must hold its residue");
    let retry = report
        .records
        .iter()
        .position(|record| {
            matches!(
                record,
                ReductionRecord::RetriedPristine {
                    lane: ReductionLane::Holonomic
                }
            )
        })
        .expect("a stalled demoted holonomic pass must retry the pristine DAE");
    let pristine_rejected = report
        .records
        .iter()
        .enumerate()
        .skip(retry + 1)
        .find_map(|(index, record)| {
            matches!(
                record,
                ReductionRecord::Attempt {
                    lane: ReductionLane::Holonomic,
                    outcome: ReductionOutcome::WouldCreateVacuousResidual,
                    ..
                }
            )
            .then_some(index)
        })
        .expect("the pristine holonomic candidate must reject its vacuous replacement");
    assert!(direct_held < retry && retry < pristine_rejected);
    assert!(matches!(
        report.records.last(),
        Some(ReductionRecord::Stopped {
            outcome: ReductionStop::Singular { .. }
        })
    ));
}

#[test]
fn rare_observation_outcomes_keep_their_exact_owned_labels() {
    assert!(matches!(
        ReductionOutcome::from(refused_holonomic_outcome(4, 4)),
        ReductionOutcome::Held { residue: 4 }
    ));
    assert!(matches!(
        ReductionOutcome::from(refused_holonomic_outcome(6, 4)),
        ReductionOutcome::Raised { residue: 6 }
    ));

    let mut recorder = ReductionRecorder::default();
    recorder.observe(ReductionEvent::RetriedPristine {
        lane: Lane::Holonomic,
    });
    let error = StructuralError::EmptySystem;
    recorder.observe(ReductionEvent::Stopped {
        outcome: StoppedOutcome::Failure { error: &error },
    });
    assert!(matches!(
        recorder.finish(true).records.as_slice(),
        [
            ReductionRecord::RetriedPristine {
                lane: ReductionLane::Holonomic
            },
            ReductionRecord::Stopped {
                outcome: ReductionStop::Failure {
                    error: StructuralError::EmptySystem
                }
            }
        ]
    ));
}

#[test]
fn failed_inspection_retains_the_exact_stalled_dae_without_changing_failure() {
    let source = independent_constraint_model(true);
    let before = serde_json::to_vec(&source).expect("source serializes");
    let plain = prepare_for_solve(&source)
        .err()
        .expect("spare unknown remains");
    let (result, report) = inspect_prepare_for_solve(&source);
    let traced = result
        .err()
        .expect("inspection cannot repair missing equations");
    assert_eq!(format!("{plain:?}"), format!("{traced:?}"));
    assert_eq!(
        before,
        serde_json::to_vec(&source).expect("source serializes")
    );
    let snapshot = report
        .stalled
        .as_ref()
        .expect("accepted reductions stalled");
    let actual = snapshot
        .as_dae()
        .inspect(|view| sort(view).err())
        .expect("the retained DAE is still singular");
    assert_eq!(format!("{actual:?}"), format!("{:?}", snapshot.error()));
    assert!(unmatched_residue(&actual) < unmatched_residue(&plain));
    assert!(snapshot.observed_records() <= report.records.len());
    assert_ne!(
        before,
        serde_json::to_vec(snapshot.as_dae()).expect("snapshot serializes")
    );
}

/// `der(x) + der(y) = 3; der(x) - der(y) = 1` already determines both
/// derivatives, so each state constraint (`x*y = 1`, and with `circle` also
/// `x*x + y*y = 2`) holds the residue when replaced by its derivative. No
/// constraint defines a state, so no demotion preempts them, and no derivative
/// is defined explicitly, so a replacement keeps its unknowns.
fn rate_constrained_model(circle: bool) -> dae::Dae {
    let text = "Real x; Real y; equation der(x)+der(y)=3; der(x)-der(y)=1; x*y=1; x*x+y*y=2;";
    let mut sources = SourceMap::new();
    let source = sources.add("rate_constrained.mo", text);
    let at = source_provenance(source, text, text);
    dae::Dae::construct(sources, |model| {
        let scalar = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let (x, y) = model.variables(|variables| {
            Ok((
                variables.state(VarName::new("x"), scalar, at, Default::default())?,
                variables.state(VarName::new("y"), scalar, at, Default::default())?,
            ))
        })?;
        let residuals = model.expressions(|e| {
            let xv = e.at(at).coordinate(dae::CoordinateInput::State(x))?;
            let yv = e.at(at).coordinate(dae::CoordinateInput::State(y))?;
            let dx = e.at(at).coordinate(dae::CoordinateInput::Derivative(x))?;
            let dy = e.at(at).coordinate(dae::CoordinateInput::Derivative(y))?;
            let one = e.at(at).literal(dae::DaeLiteral::Real(1.0))?;
            let two = e.at(at).literal(dae::DaeLiteral::Real(2.0))?;
            let three = e.at(at).literal(dae::DaeLiteral::Real(3.0))?;
            let sum = e.at(at).binary(dae::BinaryOperator::Add, dx, dy)?;
            let difference = e.at(at).binary(dae::BinaryOperator::Subtract, dx, dy)?;
            let product = e.at(at).binary(dae::BinaryOperator::Multiply, xv, yv)?;
            let mut residuals = vec![
                e.at(at).binary(dae::BinaryOperator::Subtract, sum, three)?,
                e.at(at)
                    .binary(dae::BinaryOperator::Subtract, difference, one)?,
                e.at(at)
                    .binary(dae::BinaryOperator::Subtract, product, one)?,
            ];
            if circle {
                let xx = e.at(at).binary(dae::BinaryOperator::Multiply, xv, xv)?;
                let yy = e.at(at).binary(dae::BinaryOperator::Multiply, yv, yv)?;
                let squares = e.at(at).binary(dae::BinaryOperator::Add, xx, yy)?;
                residuals.push(
                    e.at(at)
                        .binary(dae::BinaryOperator::Subtract, squares, two)?,
                );
            }
            Ok(residuals)
        })?;
        model.continuous(|continuous| {
            for residual in residuals {
                continuous.value_equation(at, residual)?;
            }
            Ok(())
        })
    })
    .unwrap()
}

/// `x*y = 1`'s holonomic residue bound proves it cannot reduce before any
/// rebuild, so the pass defers it and rebuilds it only to find the held
/// fallback: the report records the deferral before the held attempt.
#[test]
fn holonomic_pass_defers_a_candidate_its_residue_bound_proves_cannot_reduce() {
    let (_, report) = inspect_prepare_for_solve(&rate_constrained_model(false));
    let holonomic = |record: &ReductionRecord| match record {
        ReductionRecord::Attempt {
            lane: ReductionLane::Holonomic,
            outcome,
            ..
        } => Some(outcome.clone()),
        _ => None,
    };
    let outcomes: Vec<_> = report.records.iter().filter_map(holonomic).collect();
    let deferred = outcomes
        .iter()
        .position(|outcome| matches!(outcome, ReductionOutcome::CannotReduce { .. }))
        .expect("the residue bound defers the holding candidate");
    assert!(
        outcomes[deferred..]
            .iter()
            .any(|outcome| matches!(outcome, ReductionOutcome::Held { .. })),
        "the deferred candidate is rebuilt only as the held fallback"
    );
}

/// The held fallback is the first holding candidate in order: when both are
/// attempted in the loop, and when the earlier one was deferred and the later
/// one held first, so that `finish` rebuilds the deferred one and keeps it.
#[test]
fn a_deferred_candidate_stays_the_held_fallback_over_a_later_one() {
    let model = rate_constrained_model(true);
    let source = ReductionSource::new(&model);
    let (error, base) = structural_analysis_capturing(&model, None, None);
    let base = base.expect("the fixture builds its incidence");
    let Err(error) = error else {
        panic!("the constraints are singular");
    };
    let residue = unmatched_residue(&error).expect("an ordinary singularity");
    let screen = demotion_screen::DemotionScreen::new(&base, &source.demotion_rows);
    let stated = model.inspect(stated_initial_variables);
    let [first, later] = <[HolonomicConstraint; 2]>::try_from(
        source.inspect(constraints::index_reduction_constraints),
    )
    .unwrap_or_else(|candidates| panic!("expected two candidates, got {}", candidates.len()));
    let first_residual = first.proof.residual;
    let attempt = |constraint: &HolonomicConstraint| {
        attempt_holonomic_candidate(
            &source,
            residue,
            &[],
            &stated,
            constraint.clone(),
            Some(&base),
            &mut (),
        )
        .unwrap()
    };
    let finish = |choice: holonomic_choice::HolonomicChoice| {
        let pass = choice
            .finish(
                &source,
                (residue, &[], &stated, Some(&base)),
                &mut BTreeSet::new(),
                &mut (),
            )
            .unwrap();
        let (held, ..) = pass.held.expect("a holding candidate is the fallback");
        held.proof.residual
    };

    let mut attempted = holonomic_choice::HolonomicChoice::default();
    assert!(attempted.record(0, residue, attempt(&first)).is_none());
    assert!(attempted.record(1, residue, attempt(&later)).is_none());
    assert_eq!(
        finish(attempted),
        first_residual,
        "of two attempted holding candidates, the first in order is the fallback"
    );

    let mut choice = holonomic_choice::HolonomicChoice::default();
    let deferred = choice.defer_if_bounded((&source, Some(&screen)), (0, first), residue, &mut ());
    assert!(deferred.is_none(), "the earlier candidate is deferred");
    let later = attempt(&later);
    assert!(
        matches!(later, HolonomicAttempt::Accepted { residue: next, .. } if next >= residue),
        "the later candidate holds"
    );
    assert!(choice.record(1, residue, later).is_none());
    assert_eq!(
        finish(choice),
        first_residual,
        "a deferred earlier holding candidate stays the fallback"
    );
}

/// The over-determined part is the rows reachable by alternating paths from
/// the unmatched rows, and a matching with an augmenting path is refused
/// rather than searched: its set would be too small.
#[test]
fn the_overdetermined_part_follows_alternating_paths_and_refuses_a_non_maximum_matching() {
    // r0 and r1 read c0 only, r2 reads c1: one of r0, r1 stays unmatched.
    let mut rows = crate::incidence::rows::IncidenceRowsBuilder::with_row_capacity(3);
    for columns in [[0].as_slice(), &[0], &[1]] {
        rows.push_canonical_row(columns);
    }
    let rows = rows.finish();
    let maximum = [Some(0), None, Some(1)];
    assert_eq!(
        demotion_screen::overdetermined_part(&rows, &maximum, &[Some(0), Some(2)]),
        Some(demotion_screen::OverdeterminedPart {
            rows: vec![true, true, false],
            columns: vec![true, false],
        }),
        "r1 is unmatched, reaches r0 through c0, and r2 and c1 are outside",
    );
    let not_maximum = [Some(0), None, None];
    assert_eq!(
        demotion_screen::overdetermined_part(&rows, &not_maximum, &[Some(0), None]),
        None,
        "r2 reaches the unmatched c1: an augmenting path",
    );
}

/// An owner is bounded by the over-determined part only when every one of its
/// rows lies outside it. Unknowns `u`, `v`, `w`; owners `u = 1`,
/// `{v, u} = {3, 4}` and `w = 5`. The two rows that read only `u` make up the
/// part, so the vector owner has one row in it and one outside.
#[test]
fn an_owner_with_a_row_in_the_overdetermined_part_is_not_bounded_by_it() {
    let rows = crate::incidence::rows::IncidenceRows::from_sorted_rows([
        vec![0],
        vec![1],
        vec![0],
        vec![2],
    ]);
    let base = crate::incidence::ReusableIncidence::from_owner_rows(rows, vec![0, 1, 3, 4]);
    let bounds = crate::dae_transform::demotion_bounds::DemotionRowBounds::with_unknown_count(3);
    let screen = demotion_screen::DemotionScreen::new(&base, &bounds);
    assert_eq!(
        screen.outside_overdetermined_bound(0),
        None,
        "`u = 1` is in the part"
    );
    assert_eq!(
        screen.outside_overdetermined_bound(1),
        None,
        "the vector owner's `u` row is in the part"
    );
    assert_eq!(
        screen.outside_overdetermined_bound(2),
        Some(1),
        "`w = 5` lies outside the part: bounded at the residue, one unmatched row"
    );
}

/// A holonomic candidate whose rows lie outside the over-determined part is
/// bounded at the current residue, whatever its order, and does not reduce;
/// one that reduces lies inside it and is not bounded this way. The fixture's
/// two halves are independent: reducing one half's second-order constraint
/// leaves that half regular, so its other candidate lies outside the part
/// while the other half's candidates stay inside.
#[test]
fn only_a_candidate_outside_the_overdetermined_part_is_bounded_by_it() {
    let pristine = super::equalities::independent_holonomic_model();
    let model = {
        let source = ReductionSource::new(&pristine);
        let (error, base) = structural_analysis_capturing(&pristine, None, None);
        let Err(error) = error else {
            panic!("the constraints are singular");
        };
        let residue = unmatched_residue(&error).expect("an ordinary singularity");
        let stated = pristine.inspect(stated_initial_variables);
        let first_half = source
            .inspect(constraints::index_reduction_constraints)
            .into_iter()
            .find(|constraint| constraint.proof.maximum_order == 2)
            .expect("each half has a second-order constraint");
        match attempt_holonomic_candidate(
            &source,
            residue,
            &[],
            &stated,
            first_half,
            base.as_ref(),
            &mut (),
        )
        .expect("the constraint rebuilds")
        {
            holonomic_attempt::HolonomicAttempt::Accepted { step, .. } => match *step {
                HolonomicStep::Reduced { dae, .. } => dae,
                HolonomicStep::Sorted { .. } => panic!("the other half stays singular"),
            },
            _ => panic!("the second-order constraint reduces its half"),
        }
    };
    let source = ReductionSource::new(&model);
    let (error, base) = structural_analysis_capturing(&model, None, None);
    let base = base.expect("the reduced model builds its incidence");
    let Err(error) = error else {
        panic!("one half is still singular");
    };
    let residue = unmatched_residue(&error).expect("an ordinary singularity");
    let screen = demotion_screen::DemotionScreen::new(&base, &source.demotion_rows);
    let stated = model.inspect(stated_initial_variables);
    let (mut outside, mut reducing) = (0, 0);
    for constraint in source.inspect(constraints::index_reduction_constraints) {
        let bound = screen.outside_overdetermined_bound(constraint.owner_ordinal);
        let attempt = attempt_holonomic_candidate(
            &source,
            residue,
            &[],
            &stated,
            constraint,
            Some(&base),
            &mut (),
        )
        .expect("the fixture's candidates rebuild");
        let reduces = match attempt {
            holonomic_attempt::HolonomicAttempt::Sorted { .. } => true,
            holonomic_attempt::HolonomicAttempt::Accepted { residue: after, .. } => after < residue,
            _ => false,
        };
        if let Some(bound) = bound {
            assert_eq!(bound, residue, "the bound is the current residue");
            assert!(!reduces, "a candidate outside the part cannot reduce");
            outside += 1;
        }
        if reduces {
            assert_eq!(bound, None, "a reducing candidate lies inside the part");
            reducing += 1;
        }
    }
    assert!(
        outside > 0 && reducing > 0,
        "the fixture has both kinds: {outside} outside, {reducing} reducing"
    );
}
