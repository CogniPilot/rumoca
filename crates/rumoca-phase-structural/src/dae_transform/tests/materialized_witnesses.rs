use super::*;

const CHAIN: usize = 48;

#[test]
fn shared_witnesses_prove_each_definition_once_and_match_one_shot_proofs() {
    let (model, roots) = definition_chain();
    model.inspect(|view| {
        let facts = constraints::DifferentiationFacts::collect(view);
        let expected = roots
            .iter()
            .map(|&root| facts.materialized_state_anchors(view, root))
            .collect::<Vec<_>>();
        assert!(
            expected
                .iter()
                .all(|anchors| anchors.as_deref() == Some(&[0][..]))
        );
        let before = constraints::witness_proofs();
        let mut anchors = constraints::MaterializedAnchors::new(&facts);
        let shared = roots
            .iter()
            .rev()
            .map(|&root| anchors.state_anchors(view, root))
            .collect::<Vec<_>>();
        let proofs = constraints::witness_proofs() - before;
        assert_eq!(
            shared.into_iter().rev().collect::<Vec<_>>(),
            expected,
            "a shared witness proves exactly what a one-shot walk proves"
        );
        assert_eq!(
            proofs,
            CHAIN - 1,
            "every chained definition is proved once for all roots, not once per root"
        );
    });
}

#[test]
fn a_resumed_table_reproves_exactly_the_witnesses_that_read_a_changed_slot() {
    let (model, roots) = definition_chain();
    model.inspect(|view| {
        let facts = constraints::DifferentiationFacts::collect(view);
        let root = roots[CHAIN - 1];
        let mut anchors = constraints::MaterializedAnchors::new(&facts);
        let expected = anchors.state_anchors(view, root);
        assert_eq!(expected.as_deref(), Some(&[0][..]));
        let changed = linked_algebraic(view, roots[CHAIN / 4]);

        let before = constraints::witness_proofs();
        let (mut resumed, _) =
            constraints::MaterializedAnchors::resume(&facts, anchors.into_carried(), |read| {
                read == constraints::FactRead::Algebraic(changed)
            });
        assert_eq!(resumed.state_anchors(view, root), expected);
        assert_eq!(
            constraints::witness_proofs() - before,
            CHAIN - CHAIN / 4,
            "the changed link and every link that reads it, directly or through a reused \
             witness, are proved again; the links below it are kept"
        );

        let before = constraints::witness_proofs();
        let (mut unchanged, _) =
            constraints::MaterializedAnchors::resume(&facts, resumed.into_carried(), |_| false);
        assert_eq!(unchanged.state_anchors(view, root), expected);
        assert_eq!(
            constraints::witness_proofs() - before,
            0,
            "a pass whose facts did not change reuses every witness"
        );
    });
}

/// The algebraic `a[k-1]` that the next definition reads.
fn predecessor(view: dae::DaeView<'_>, definition: u32) -> dae::ExprId<'_> {
    let definition = view.expression_id(definition as usize).unwrap();
    let dae::ExpressionOperation::Binary { lhs, .. } =
        view.expression(definition).unwrap().operation()
    else {
        panic!("a chained definition is binary");
    };
    lhs
}

fn linked_algebraic(view: dae::DaeView<'_>, definition: u32) -> u32 {
    let lhs = predecessor(view, definition);
    let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(algebraic)) =
        view.expression(lhs).unwrap().operation()
    else {
        panic!("a chained definition reads its predecessor");
    };
    algebraic.index()
}

#[test]
fn shared_witnesses_do_not_depend_on_the_root_order() {
    let (chain, _) = definition_chain();
    for model in [
        chain,
        super::alternative_definitions::alternative_definitions(vec![], true),
    ] {
        model.inspect(assert_root_order_independent);
    }
}

fn assert_root_order_independent(view: dae::DaeView<'_>) {
    let facts = constraints::DifferentiationFacts::collect(view);
    let roots = (0..view.expression_count() as u32).collect::<Vec<_>>();
    let expected = roots
        .iter()
        .map(|&root| facts.materialized_state_anchors(view, root))
        .collect::<Vec<_>>();
    for order in [roots.clone(), roots.iter().rev().copied().collect()] {
        let mut anchors = constraints::MaterializedAnchors::new(&facts);
        let proved = order
            .iter()
            .map(|&root| (root, anchors.state_anchors(view, root)))
            .collect::<Vec<_>>();
        for (root, anchors) in proved {
            assert_eq!(
                anchors, expected[root as usize],
                "a witness does not depend on the root that first reached it"
            );
        }
    }
}

/// `a[0] = x + x` and
/// `a[k] = a[k-1] + a[k-1]`; returns the right-hand side of every definition.
pub(in crate::dae_transform) fn definition_chain() -> (dae::Dae, Vec<u32>) {
    chain(
        CHAIN,
        dae::BinaryOperator::Add,
        "Real x; Real a[n]; equation a[1] = x + x; a[k] = a[k-1] + a[k-1];",
        Seed::State,
    )
}

enum Seed {
    State,
    Zero,
    ZeroCycle,
}

fn chain(
    length: usize,
    operator: dae::BinaryOperator,
    text: &str,
    seed: Seed,
) -> (dae::Dae, Vec<u32>) {
    let mut sources = SourceMap::new();
    let source = sources.add("materialized_witnesses.mo", text);
    let at = source_provenance(source, text, text);
    let mut roots = Vec::new();
    let model = dae::Dae::construct(sources, |model| {
        let real = model
            .types(|types| types.derived(dae::ValueType::array(dae::ScalarType::Real, []), at))?;
        let x = model.variables(|v| v.state(VarName::new("x"), real, at, Default::default()))?;
        let links = (0..length)
            .map(|k| {
                model.variables(|v| {
                    v.algebraic(VarName::new(format!("a{k}")), real, at, Default::default())
                })
            })
            .collect::<Result<Vec<_>, _>>()?;
        let rows = model.expressions(|e| {
            let mut rows = Vec::new();
            let mut operand = match seed {
                Seed::ZeroCycle => dae::CoordinateInput::Algebraic(links[1]),
                _ => dae::CoordinateInput::State(x),
            };
            let mut first_rhs = match seed {
                Seed::State => None,
                _ => Some(e.at(at).literal(dae::DaeLiteral::Real(0.0))?),
            };
            for link in links {
                let lhs = e.at(at).coordinate(operand)?;
                let rhs = match first_rhs.take() {
                    Some(zero) => zero,
                    None => e.at(at).coordinate(operand)?,
                };
                let value = e.at(at).binary(operator, lhs, rhs)?;
                roots.push(value.index());
                operand = dae::CoordinateInput::Algebraic(link);
                let link = e.at(at).coordinate(operand)?;
                rows.push(
                    e.at(at)
                        .binary(dae::BinaryOperator::Subtract, link, value)?,
                );
            }
            Ok(rows)
        })?;
        model.continuous(|c| {
            for row in rows {
                c.value_equation(at, row)?;
            }
            Ok(())
        })
    })
    .unwrap();
    (model, roots)
}

#[test]
fn a_zero_product_records_its_transitive_reads_even_without_state_anchors() {
    let (model, roots) = chain(
        6,
        dae::BinaryOperator::Multiply,
        "Real x; Real a[n]; equation a[1] = x * 0; a[k] = a[k-1] * a[k-1];",
        Seed::Zero,
    );
    model.inspect(|view| {
        let mut facts = constraints::DifferentiationFacts::collect(view);
        let mut table = constraints::MaterializedAnchors::new(&facts);
        let root = view.expression_id(roots[5] as usize).unwrap();
        let (states, reads) = table.state_anchors_with_reads(view, root, &Default::default());
        assert_eq!(states, Some(vec![]));
        let carried = table.into_carried();
        // Removing the first definition takes away the only proof of zero.
        let first = linked_algebraic(view, roots[1]);
        assert!(facts.algebraic_definitions[first as usize].take().is_some());
        let (mut resumed, valid) =
            constraints::MaterializedAnchors::resume(&facts, carried, |read| {
                read == constraints::FactRead::Algebraic(first)
            });
        assert!(!valid.holds(&reads));
        assert_eq!(facts.materialized_state_anchors(view, roots[5]), None);
        assert_eq!(resumed.state_anchors(view, roots[5]), None);
    });
}

#[test]
fn a_cycle_cut_cannot_hide_a_zero_witness_found_in_the_other_factor() {
    let (model, roots) = chain(
        3,
        dae::BinaryOperator::Multiply,
        "Real a[3]; equation a[1] = a[2] * 0; a[k] = a[k-1] * a[k-1];",
        Seed::ZeroCycle,
    );
    model.inspect(|view| {
        let facts = constraints::DifferentiationFacts::collect(view);
        for order in [[1, 2], [2, 1]] {
            let mut table = constraints::MaterializedAnchors::new(&facts);
            for k in order {
                let variable = predecessor(view, roots[k]);
                assert!(facts.expression_is_zero(view, variable, &Default::default()));
                assert!(table.expression_is_zero(view, variable, &Default::default()));
            }
        }
    });
}

fn product_chain(length: usize) -> (dae::Dae, Vec<u32>) {
    chain(
        length,
        dae::BinaryOperator::Multiply,
        "Real x; Real a[n]; equation a[1] = x * x; a[k] = a[k-1] * a[k-1];",
        Seed::State,
    )
}

#[test]
fn shared_zero_tests_follow_a_product_chain_once_and_resume_from_the_changed_link() {
    const N: usize = 10;
    let (model, roots) = product_chain(N);
    model.inspect(|view| {
        let facts = constraints::DifferentiationFacts::collect(view);
        let changed = linked_algebraic(view, roots[4]);
        let mut table = constraints::MaterializedAnchors::new(&facts);
        let check = |table: &mut constraints::MaterializedAnchors<'_>, expected| {
            constraints::ZERO_PROOFS.set(0);
            for &root in roots.iter().rev() {
                assert_eq!(table.state_anchors(view, root), Some(vec![0]));
            }
            assert_eq!(constraints::ZERO_PROOFS.get(), expected);
        };
        check(&mut table, N - 1);
        let (mut resumed, _) =
            constraints::MaterializedAnchors::resume(&facts, table.into_carried(), |read| {
                read == constraints::FactRead::Algebraic(changed)
            });
        check(&mut resumed, N - 4);
        let (mut same, _) =
            constraints::MaterializedAnchors::resume(&facts, resumed.into_carried(), |_| false);
        check(&mut same, 0);
    });
}

#[test]
fn loop_closure_does_not_prove_first_order_algebraic_lifts() {
    let (model, _) = product_chain(10);
    let source = SourceStructuralAnalysis::of(&model);
    assert!(source.is_singular());
    let _ = source.reduction();
    let before = constraints::witness_proofs();
    assert!(!source.holds_redundant_loop_closure());
    assert_eq!(constraints::witness_proofs(), before);
}

#[test]
fn reduction_skips_lift_proofs_outside_the_overdetermined_block() {
    let (model, _) = product_chain(10);
    let source = ReductionSource::new(&model);
    let before = constraints::witness_proofs();
    let candidates = holonomic_candidates(&source, &BTreeSet::new(), &mut |_| {}, None).unwrap();
    assert!(candidates.is_empty());
    assert_eq!(constraints::witness_proofs(), before);
}

#[test]
fn eligible_lifts_keep_their_full_dependency_chains() {
    let (model, _) = product_chain(10);
    let source = ReductionSource::new(&model);
    source.inspect(|view, facts| {
        let all = constraints::index_reduction_constraints(view, facts);
        let last = all.last().unwrap();
        let selected = last.lifted_algebraic.unwrap();
        let candidates = constraints::index_reduction_candidates(view, facts, |v| v == selected);
        let [only] = candidates.as_slice() else {
            panic!("the last lift must still see every preceding definition");
        };
        assert!(only.owner_key() == last.owner_key());
        assert_eq!(only.proof.anchored_states, last.proof.anchored_states);
    });
}

#[test]
fn index_reduction_shares_value_proofs_across_lifted_definitions() {
    const LENGTH: usize = 10;
    let (model, _) = product_chain(LENGTH);
    model.inspect(|view| {
        let facts = constraints::DifferentiationFacts::collect(view);
        let before = constraints::witness_proofs();
        let candidates = constraints::index_reduction_constraints(view, &facts);
        let proved = constraints::witness_proofs() - before;
        assert_eq!(candidates.len(), LENGTH, "each definition admits a lift");
        assert_eq!(proved, LENGTH - 1, "only the final link has no reader");
    });
}
