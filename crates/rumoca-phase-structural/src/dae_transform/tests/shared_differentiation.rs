use super::*;

#[test]
fn selection_collects_facts_once_for_each_distinct_reduction_source() {
    let model = independent_constraint_model(false);
    constraints::FACT_COLLECTIONS.set(0);
    let source = SourceStructuralAnalysis::of(&model);
    assert!(source.is_singular());
    assert!(!source.holds_redundant_loop_closure());
    assert_eq!(constraints::FACT_COLLECTIONS.get(), 1);

    let (prepared, tally) =
        prepare_for_solve_from_source_tallied(source, &mut || ControlFlow::Continue(()));
    prepared.expect("independent constraints both reduce");
    assert_eq!((tally.direct_rounds, tally.direct_steps), (2, 2));
    assert_eq!(
        constraints::FACT_COLLECTIONS.get(),
        2,
        "the equality screen and first direct round share the loop-closure facts, then the demoted system needs fresh facts"
    );
}

#[test]
fn closure_query_agrees_with_full_reduction_after_excluding_defining_owners() {
    let model = super::equalities::independent_holonomic_model();
    ReductionSource::new(&model).inspect(|view, facts| {
        let candidates = constraints::index_reduction_constraints(view, facts);
        let owners = candidates
            .iter()
            .filter(|row| row.lifted_algebraic.is_none() && row.proof.maximum_order == 2)
            .map(|row| row.owner)
            .collect::<Vec<_>>();
        assert_eq!(owners.len(), 2);
        assert_ne!(owners[0], owners[1]);
        for excluded in [vec![], vec![owners[0]], vec![owners[1]], owners.clone()] {
            let defining = excluded.into_iter().collect();
            assert_eq!(
                constraints::has_redundant_loop_closure(view, facts, &defining),
                owners.iter().any(|owner| !defining.contains(owner))
            );
        }
    });
}

#[test]
fn candidate_reconstructions_share_facts_only_within_their_source_round() {
    let model = independent_constraint_model(false);
    let error = structural_analysis(&model).err().unwrap();
    let residue = unmatched_residue(&error).unwrap();
    constraints::FACT_COLLECTIONS.set(0);
    let round =
        demote_direct_state_with_observer(&model, residue, &[], true, None, &mut ()).unwrap();
    let Some(DemotionStep::Reduced { dae, residue, .. }) = round.step else {
        panic!("one of two independent constraints must remain singular");
    };
    assert_eq!(
        constraints::FACT_COLLECTIONS.get(),
        1,
        "one immutable source proof per round"
    );
    let next = demote_direct_state_with_observer(&dae, residue, &[], true, None, &mut ()).unwrap();
    assert!(matches!(next.step, Some(DemotionStep::Sorted { .. })));
    assert_eq!(
        constraints::FACT_COLLECTIONS.get(),
        2,
        "the changed source needs fresh facts"
    );
}

#[test]
fn holonomic_candidates_reuse_the_causal_definitions_of_their_facts() {
    let model = shared_constraint_model(4, vec![]);
    model.inspect(|view| {
        crate::causal_definitions::CAUSAL_DERIVATIONS.set(0);
        let facts = constraints::DifferentiationFacts::collect(view);
        let candidates = constraints::index_reduction_constraints(view, &facts);
        assert!(
            !candidates.is_empty(),
            "the constraint x = f(y) is holonomic"
        );
        assert_eq!(
            crate::causal_definitions::CAUSAL_DERIVATIONS.get(),
            1,
            "the candidates read the causal definitions their facts derived"
        );
    });
}

#[test]
fn index_reduction_preserves_shared_expression_growth() {
    for dimensions in [vec![], vec![3]] {
        let counts = [4, 8].map(|depth| {
            let model = shared_constraint_model(depth, dimensions.clone());
            let prepared = prepare_for_solve(&model).expect("shared smooth constraint reduces");
            prepared.as_dae().inspect(|view| {
                assert!(sort(view).is_ok());
                assert_eq!(view.variable_count(), 3);
                assert_eq!(view.continuous_owners().count(), 3);
                view.expression_count()
            })
        });
        assert!(
            counts[1] <= 3 * counts[0],
            "doubling shared expression depth must grow linearly: {counts:?}"
        );
    }
}

fn shared_constraint_model(depth: usize, dimensions: Vec<u32>) -> dae::Dae {
    let text = "Real x; Real y; Real a; equation x=f(y); der(y)=a; der(x)=1;";
    let mut sources = SourceMap::new();
    let source = sources.add("shared_constraint.mo", text);
    let at = source_provenance(source, text, text);
    dae::Dae::construct(sources, |model| {
        let ty = model.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Real, dimensions.clone()),
                at,
            )
        })?;
        let (x, y, a) = model.variables(|variables| {
            Ok((
                variables.state(VarName::new("x"), ty, at, Default::default())?,
                variables.state(VarName::new("y"), ty, at, Default::default())?,
                variables.algebraic(VarName::new("a"), ty, at, Default::default())?,
            ))
        })?;
        let residuals = model.expressions(|expressions| {
            let x_value = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::State(x))?;
            let y_value = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::State(y))?;
            let mut rhs = y_value;
            for _ in 0..depth {
                let sum = expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Add, rhs, rhs)?;
                rhs = expressions.at(at).builtin(dae::PureBuiltin::Sin, [sum])?;
            }
            let constraint =
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Subtract, x_value, rhs)?;
            let dx = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Derivative(x))?;
            let dy = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Derivative(y))?;
            let a = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Algebraic(a))?;
            let one = fixture_ones(expressions, at, &dimensions)?;
            Ok([
                constraint,
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Subtract, dy, a)?,
                expressions
                    .at(at)
                    .binary(dae::BinaryOperator::Subtract, dx, one)?,
            ])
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

fn fixture_ones<'dae>(
    expressions: &mut dae::Expressions<'_, 'dae>,
    at: dae::DaeProvenance,
    dimensions: &[u32],
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    if dimensions.is_empty() {
        return expressions.at(at).literal(dae::DaeLiteral::Real(1.0));
    }
    let sizes = dimensions
        .iter()
        .map(|&d| {
            expressions
                .at(at)
                .literal(dae::DaeLiteral::Integer(i64::from(d)))
        })
        .collect::<Result<Vec<_>, _>>()?;
    expressions.at(at).builtin(dae::PureBuiltin::Ones, sizes)
}

/// Facts are reused only while the current model stays the same: replacing
/// the model and falling back to the original both collect again.
#[test]
fn the_current_models_facts_are_reused_only_until_the_model_changes() {
    let original = independent_constraint_model(false);
    let error = structural_analysis(&original).err().unwrap();
    let residue = unmatched_residue(&error).unwrap();
    let round =
        demote_direct_state_with_observer(&original, residue, &[], true, None, &mut ()).unwrap();
    let Some(DemotionStep::Reduced { dae: reduced, .. }) = round.step else {
        panic!("one of two independent constraints must remain singular");
    };
    let variables = |source: &ReductionSource<'_>| source.inspect(|view, _| view.variable_count());
    let mut current = current_model::CurrentModel::new(None, None);
    constraints::FACT_COLLECTIONS.set(0);
    let collections = |expected: usize, why: &str| {
        assert_eq!(constraints::FACT_COLLECTIONS.get(), expected, "{why}");
    };

    let original_variables = current.with_source(&original, |source, _| variables(source));
    collections(1, "the first pass collects");
    current.with_source(&original, |source, _| variables(source));
    collections(1, "a second pass over the same model reuses the facts");

    let reduced_variables = reduced.inspect(|view| view.variable_count());
    current.replace(reduced, None);
    assert_eq!(
        current.with_source(&original, |source, _| variables(source)),
        reduced_variables
    );
    collections(2, "a replaced model collects its own facts");
    current.with_source(&original, |source, _| variables(source));
    collections(2, "and reuses them while it stays current");

    let taken = current.take_reduced();
    assert!(taken.is_some() && !current.is_reduced());
    assert_eq!(
        current.with_source(&original, |source, _| variables(source)),
        original_variables
    );
    collections(
        3,
        "falling back to the original never reuses the reduced model's facts",
    );
}
