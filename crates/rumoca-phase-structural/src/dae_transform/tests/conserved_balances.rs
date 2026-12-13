//! A hidden scalar constraint recovered from a complete vector balance.

use super::*;

fn current_balance(offset: f64) -> dae::Dae {
    let text = format!("Real x; Real a[2], b[2]; equation x = sum(a); a = b; sum(b) = {offset};");
    let mut sources = SourceMap::new();
    let source = sources.add("conserved_balance.mo", &text);
    let at = |equation| source_provenance(source, &text, equation);
    dae::Dae::construct(sources, |model| {
        let declared = at("Real x");
        let (scalar, vector) = model.types(|types| {
            Ok((
                types.derived(dae::ValueType::scalar(dae::ScalarType::Real), declared)?,
                types.derived(dae::ValueType::array(dae::ScalarType::Real, [2]), declared)?,
            ))
        })?;
        let (x, a, b) = model.variables(|vars| {
            Ok((
                vars.state(VarName::new("x"), scalar, declared, Default::default())?,
                vars.algebraic(VarName::new("a"), vector, declared, Default::default())?,
                vars.algebraic(VarName::new("b"), vector, declared, Default::default())?,
            ))
        })?;
        let spans = [at("x = sum(a)"), at("a = b"), at("sum(b) =")];
        let rows = model.expressions(|expressions| {
            use dae::{BinaryOperator::Subtract, CoordinateInput as C, PureBuiltin::Sum};
            let x = expressions.at(spans[0]).coordinate(C::State(x))?;
            let a = expressions.at(spans[0]).coordinate(C::Algebraic(a))?;
            let sum_a = expressions.at(spans[0]).builtin(Sum, [a])?;
            let state_row = expressions.at(spans[0]).binary(Subtract, x, sum_a)?;
            let b = expressions.at(spans[1]).coordinate(C::Algebraic(b))?;
            let vector_row = expressions.at(spans[1]).binary(Subtract, a, b)?;
            let sum_b = expressions.at(spans[2]).builtin(Sum, [b])?;
            let offset = expressions
                .at(spans[2])
                .literal(dae::DaeLiteral::Real(offset))?;
            let pin_row = expressions.at(spans[2]).binary(Subtract, sum_b, offset)?;
            Ok([state_row, vector_row, pin_row])
        })?;
        model.continuous(|continuous| {
            for (provenance, residual) in spans.into_iter().zip(rows) {
                continuous.value_equation(provenance, residual)?;
            }
            Ok(())
        })
    })
    .expect("checked current balance")
}

#[test]
fn a_complete_tensor_balance_exposes_the_zero_state_at_the_original_owner() {
    let model = current_balance(0.0);
    let exposed = expose_conserved_balance(&model)
        .expect("reconstruct the source")
        .expect("the complete vector sum proves the state is zero");
    exposed.inspect(|view| {
        assert_eq!(view.continuous_owners().count(), 3);
        let dae::ContinuousOwnerView::Structured { family, .. } = view.continuous_owner(1).unwrap()
        else {
            panic!("the tensor balance remains a whole owner");
        };
        assert_eq!(family.scalar_rows(), 2);
        let row = view.continuous_equation(0).unwrap();
        assert_eq!(view.source_text(row.provenance()), Some("x = sum(a)"));
        let mut reads = Vec::new();
        rumoca_eval_dae::for_each_scalar_coordinate(view, row.residual(), 0, None, |id, _| {
            reads.push((matches!(id, dae::CoordinateView::State(_)), id));
        })
        .expect("read the isolated state");
        assert_eq!(reads.len(), 1);
        assert!(reads[0].0);
    });
}

#[test]
fn a_nonzero_tensor_balance_does_not_justify_replacing_the_state_owner() {
    assert!(
        expose_conserved_balance(&current_balance(1.0))
            .expect("check the source")
            .is_none()
    );
}
