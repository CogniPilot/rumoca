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

/// The algebraic `a[k-1]` that the definition `a[k-1] + a[k-1]` reads.
fn linked_algebraic(view: dae::DaeView<'_>, definition: u32) -> u32 {
    let definition = view.expression_id(definition as usize).unwrap();
    let dae::ExpressionOperation::Binary { lhs, .. } =
        view.expression(definition).unwrap().operation()
    else {
        panic!("a chained definition is a sum");
    };
    let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(algebraic)) =
        view.expression(lhs).unwrap().operation()
    else {
        panic!("a chained definition sums its predecessor");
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
fn definition_chain() -> (dae::Dae, Vec<u32>) {
    chain(
        CHAIN,
        dae::BinaryOperator::Add,
        "Real x; Real a[n]; equation a[1] = x + x; a[k] = a[k-1] + a[k-1];",
    )
}

fn chain(length: usize, operator: dae::BinaryOperator, text: &str) -> (dae::Dae, Vec<u32>) {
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
            for k in 0..length {
                let operand = match k {
                    0 => dae::CoordinateInput::State(x),
                    _ => dae::CoordinateInput::Algebraic(links[k - 1]),
                };
                let lhs = e.at(at).coordinate(operand)?;
                let rhs = e.at(at).coordinate(operand)?;
                let value = e.at(at).binary(operator, lhs, rhs)?;
                roots.push(value.index());
                let link = e
                    .at(at)
                    .coordinate(dae::CoordinateInput::Algebraic(links[k]))?;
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
fn index_reduction_shares_value_proofs_across_lifted_definitions() {
    const LENGTH: usize = 10;
    let (model, _) = chain(
        LENGTH,
        dae::BinaryOperator::Multiply,
        "Real x; Real a[n]; equation a[1] = x * x; a[k] = a[k-1] * a[k-1];",
    );
    model.inspect(|view| {
        let facts = constraints::DifferentiationFacts::collect(view);
        let before = constraints::witness_proofs();
        let candidates = constraints::index_reduction_constraints(view, &facts);
        let proved = constraints::witness_proofs() - before;
        assert_eq!(candidates.len(), LENGTH, "each definition admits a lift");
        assert_eq!(proved, LENGTH - 1, "only the final link has no reader");
    });
}
