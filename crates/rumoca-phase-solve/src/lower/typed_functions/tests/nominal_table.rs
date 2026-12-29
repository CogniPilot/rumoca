//! A nominal interpolation must agree with the native read through both
//! boundary tangents and every interior knot.

use std::num::NonZeroU64;

use rumoca_core::{
    ExternalTableData, SourceId, Span,
    table_runtime::{TableQuantity, akima::Column},
};
use rumoca_eval_solve::{TypedValue, eval_pure_call};
use rumoca_ir_solve as solve;

use super::super::nominal_table::interpolate;

fn descriptor() -> ExternalTableData {
    ExternalTableData {
        id: 9,
        data: [-2., 0., 1., 1.5, 3.]
            .into_iter()
            .zip([3., 7., 8., 1., -4.])
            .map(|(x, y)| vec![x, -5., y])
            .collect(),
        columns: vec![3, 2],
        smoothness: 2,
        extrapolation: 2,
        axis: rumoca_core::TableAxis::Abscissa,
    }
}

#[test]
fn active_piece_and_tangents_match_the_native_column() {
    let tables = [descriptor()];
    let column = Column::snapshot(9., 1., &tables).unwrap();
    let at = Span::from_offsets(SourceId::from_source_name("nominal_table.mo"), 0, 1);
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
    );
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
    let calls = solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![real.clone()],
            vec![solve::SolvePureCallOutput::result(real.clone())],
            at,
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], at)?;
                let y = interpolate(builder, &column, x, at)?;
                builder.store(outputs[0], y, at)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let value = |x: f64| {
        TypedValue::construct(
            real.clone(),
            vec![solve::SolveValueKind::Real64(x.to_bits())],
        )
        .unwrap()
    };
    for x in [-5., -2., -0.5, 0., 0.75, 1., 1.25, 1.5, 2.5, 3., 5.] {
        let expected = TableQuantity::Value.evaluate(9., 1., x, &tables).unwrap();
        let computed = eval_pure_call(&calls, calls.owners()[0].id(), &[value(x)]).unwrap();
        assert_eq!(computed, [value(expected)], "abscissa {x}");
    }
}

#[test]
fn snapshot_requires_a_valid_column_and_supported_full_domain() {
    let mut tables = [descriptor()];
    assert!(Column::snapshot(9., 3., &tables).is_none());
    assert!(Column::snapshot(8., 1., &tables).is_none());
    tables[0].extrapolation = 3;
    assert!(Column::snapshot(9., 1., &tables).is_none());
    tables[0].extrapolation = 2;
    tables[0].data[2][0] = 0.;
    assert!(Column::snapshot(9., 1., &tables).is_none());
}
