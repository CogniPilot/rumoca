use super::*;
use rumoca_core::{SourceMap, VarName};

fn bound_coefficient(value: f64) -> dae::Dae {
    let mut sources = SourceMap::new();
    let equation = format!("x = {value}");
    let source = sources.add("coefficient.mo", &equation);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, equation.len())).unwrap();
    dae::Dae::construct(sources, |model| {
        let real = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let x = model.variables(|variables| {
            variables.algebraic(VarName::new("x"), real, at, Default::default())
        })?;
        let residual = model.expressions(|expressions| {
            let lhs = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Algebraic(x))?;
            let rhs = expressions.at(at).literal(dae::DaeLiteral::Real(value))?;
            expressions
                .at(at)
                .binary(dae::BinaryOperator::Subtract, lhs, rhs)
        })?;
        model.continuous(|continuous| continuous.value_equation(at, residual))
    })
    .unwrap()
}

#[test]
fn programs_share_lazy_declaration_indexes_and_prove_zeros_independently() {
    for value in [0.0, 1.0] {
        bound_coefficient(value).inspect(|view| {
            let bindings = Arc::new(ZeroCoefficientBindings::default());
            let mut first = bindings.proofs();
            let mut second = bindings.proofs();
            assert!(bindings.literals.get().is_none());
            let literal = first.literal_binding(view, 0).unwrap();
            assert!(bindings.owners.get().is_none());
            let access = bindings.literals.get().unwrap()[0].unwrap().access;
            assert_eq!(second.owner_binding(view, 0), Some(literal));
            assert_eq!(bindings.owners.get().unwrap()[0].unwrap().access, access);
            assert_eq!(first.omits_term(view, access, access, 0, 0), value == 0.0);
            assert!(!first.values.is_empty());
            assert!(second.values.is_empty());
            assert_eq!(second.omits_term(view, access, access, 0, 0), value == 0.0);
        });
    }
}
