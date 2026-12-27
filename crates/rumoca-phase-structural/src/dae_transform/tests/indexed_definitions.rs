//! MLS §10.5. Element definitions can be projected only after every source
//! array is fully defined, including arrays defined later in source order.

use super::*;
use crate::dae_transform::{
    component_projection::projected_element, constraints::DifferentiationFacts,
};
use crate::residual_normalization::equation_sides;
use crate::{CausalDefinitions, causal_seeds};

#[derive(Clone, Copy, PartialEq)]
enum Source {
    Constant,
    Continuous,
    Missing,
    Duplicate,
    Cycle,
}

fn model(source: Source) -> dae::Dae {
    let mut sources = SourceMap::new();
    let text = "Real b[1,2], a[1,2]; equation b[1,1]=a[1,2]+1; b[1,2]=2; a[1,1]=1; a[1,2]=time;";
    let file = sources.add("indexed-definitions.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(file, 0, text.len())).unwrap();
    dae::Dae::construct(sources, |model| {
        let array = model.types(|types| {
            types.intern(
                TypeId::new(0),
                dae::ValueType::array(dae::ScalarType::Real, [1, 2]),
                at,
            )
        })?;
        let (b, a) = model.variables(|variables| {
            Ok((
                variables.algebraic(VarName::new("b"), array, at, Default::default())?,
                variables.algebraic(VarName::new("a"), array, at, Default::default())?,
            ))
        })?;
        let residuals = model.expressions(|expressions| {
            let [b1, b2] = cells(expressions, b, at)?;
            let [a1, a2] = cells(expressions, a, at)?;
            let one = expressions.at(at).literal(dae::DaeLiteral::Real(1.0))?;
            let two = expressions.at(at).literal(dae::DaeLiteral::Real(2.0))?;
            let read_a = expressions
                .at(at)
                .binary(dae::BinaryOperator::Add, a2, one)?;
            let mut pairs = vec![(b1, read_a), (b2, two), (a1, one)];
            match source {
                Source::Constant => pairs.push((a2, two)),
                Source::Continuous => pairs.push((
                    a2,
                    expressions.at(at).coordinate(dae::CoordinateInput::Time)?,
                )),
                Source::Missing => {}
                Source::Duplicate => pairs.push((a1, two)),
                Source::Cycle => pairs.push((
                    a2,
                    expressions
                        .at(at)
                        .binary(dae::BinaryOperator::Add, b1, two)?,
                )),
            }
            pairs
                .into_iter()
                .map(|(lhs, rhs)| {
                    expressions
                        .at(at)
                        .binary(dae::BinaryOperator::Subtract, lhs, rhs)
                })
                .collect::<Result<Vec<_>, _>>()
        })?;
        model.continuous(|continuous| {
            for residual in residuals {
                continuous.equation(at, |equation| equation.residual(residual))?;
            }
            Ok(())
        })
    })
    .unwrap()
}

fn cells<'dae>(
    expressions: &mut dae::Expressions<'_, 'dae>,
    variable: dae::AlgebraicId<'dae>,
    at: dae::DaeProvenance,
) -> Result<[dae::ExprId<'dae>; 2], dae::DaeConstructionError> {
    let base = expressions
        .at(at)
        .coordinate(dae::CoordinateInput::Algebraic(variable))?;
    let mut cell = |column| {
        let mut subscripts = Vec::new();
        for index in [1, column] {
            let expression = expressions
                .at(at)
                .literal(dae::DaeLiteral::Integer(index))?;
            subscripts.push(dae::Subscript::Index {
                expression,
                provenance: at,
            });
        }
        expressions.at(at).index(base, subscripts)
    };
    Ok([cell(1)?, cell(2)?])
}

fn assert_projections(view: dae::DaeView<'_>) {
    let facts = DifferentiationFacts::collect(view);
    for owner in view.continuous_owners() {
        let dae::ContinuousOwnerView::Residual { equation, .. } = owner else {
            unreachable!()
        };
        let (lhs, rhs) = equation_sides(view, equation.residual()).unwrap();
        assert_eq!(projected_element(view, &facts, lhs), Some(rhs));
    }
}

#[test]
fn dependent_arrays_project_in_dependency_order_and_inherit_time_variation() {
    for source in [Source::Continuous, Source::Constant] {
        model(source).inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            assert_eq!(proof.remaining_owner_count(), 0);
            assert_eq!(
                proof
                    .order()
                    .iter()
                    .map(|id| id.index())
                    .collect::<Vec<_>>(),
                [1, 0]
            );
            for (id, _) in view.variables() {
                assert!(proof.fully_defines_variable(id));
                assert_eq!(proof.event_holds_variable(id), source == Source::Constant);
            }
            let seeds = causal_seeds(view);
            assert_eq!(seeds.len(), 2);
            for (seed, &target) in seeds.iter().zip(proof.order()) {
                assert_eq!(seed.target(), target);
                assert!(!seed.is_whole());
                assert!(seed.domain().is_none());
                assert_eq!(seed.values().len(), 2);
                assert_eq!(Some(seed.values()), proof.indexed_definition(target.into()));
            }
            assert_projections(view);
        });
    }
}

#[test]
fn partial_duplicate_and_cyclic_arrays_keep_every_owner_including_their_dependents() {
    for source in [Source::Missing, Source::Duplicate, Source::Cycle] {
        model(source).inspect(|view| {
            let proof = CausalDefinitions::derive(view);
            assert_eq!(
                proof.remaining_owner_count(),
                view.continuous_owners().count()
            );
            assert!(proof.order().is_empty());
            assert!(causal_seeds(view).is_empty());
            let facts = DifferentiationFacts::collect(view);
            for (id, _) in view.variables() {
                assert!(facts.component_definitions[id.index() as usize].is_none());
                assert!(!proof.fully_defines_variable(id));
                assert!(!proof.event_holds_variable(id));
                assert!(proof.scalar_definition_for_variable(id, 0).is_none());
            }
        });
    }
}
