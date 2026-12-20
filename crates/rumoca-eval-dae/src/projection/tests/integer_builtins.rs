//! MLS §3.7.1 and §3.7.2: Integer builtins give a subscript an exact value.
use super::*;

/// `x[div(7, 2)]`, `x[div(-7, 2) + 4]`, `x[mod(-7, 3) + 1]`, `x[rem(-7, 3) + 4]`, `x[abs(-4)]`,
/// `x[sign(-7) + 2]`, `x[min(5, 2)]`, `x[max(1, 3)]`, `x[div(7, runtimeIndex)]` and
/// `x[abs(runtimeIndex)]` over `Real x[4]`. A literal zero divisor is refused
/// when the DAE is built, so it never reaches projection.
fn builtin_index_model() -> (dae::Dae, Vec<u32>) {
    let mut sources = SourceMap::new();
    let source = sources.add(
        "integer_builtins.mo",
        "Real x[4]; input Integer runtimeIndex;",
    );
    let at = provenance(source, 0, 10);
    let mut indexed = Vec::new();
    let model = dae::Dae::construct(sources, |model| {
        let (real_array, integer) = model.types(|types| {
            Ok((
                types.derived(dae::ValueType::array(dae::ScalarType::Real, [4]), at)?,
                types.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at)?,
            ))
        })?;
        let (x, runtime_index) = model.variables(|variables| {
            Ok((
                variables.algebraic(
                    VarName::new("x"),
                    real_array,
                    at,
                    dae::VariableAttributes::default(),
                )?,
                variables.input(
                    VarName::new("runtimeIndex"),
                    integer,
                    dae::InputVariability::Discrete,
                    at,
                    dae::VariableAttributes::default(),
                )?,
            ))
        })?;
        indexed = model.expressions(|e| {
            let [seven, two, minus_seven, three, one, four, minus_four, five] =
                integer_literals(e, at, [7, 2, -7, 3, 1, 4, -4, 5])?;
            let runtime = e
                .at(at)
                .coordinate(dae::CoordinateInput::Input(runtime_index))?;
            let base = e.at(at).coordinate(dae::CoordinateInput::Algebraic(x))?;
            let modulo = e
                .at(at)
                .builtin(dae::PureBuiltin::Mod, [minus_seven, three])?;
            let remainder = e
                .at(at)
                .builtin(dae::PureBuiltin::Rem, [minus_seven, three])?;
            let sign = e.at(at).builtin(dae::PureBuiltin::Sign, [minus_seven])?;
            let subscripts = [
                e.at(at).builtin(dae::PureBuiltin::Div, [seven, two])?,
                {
                    let quotient = e
                        .at(at)
                        .builtin(dae::PureBuiltin::Div, [minus_seven, two])?;
                    e.at(at).binary(dae::BinaryOperator::Add, quotient, four)?
                },
                e.at(at).binary(dae::BinaryOperator::Add, modulo, one)?,
                e.at(at).binary(dae::BinaryOperator::Add, remainder, four)?,
                e.at(at).builtin(dae::PureBuiltin::Abs, [minus_four])?,
                e.at(at).binary(dae::BinaryOperator::Add, sign, two)?,
                e.at(at).builtin(dae::PureBuiltin::Min, [five, two])?,
                e.at(at).builtin(dae::PureBuiltin::Max, [one, three])?,
                e.at(at).builtin(dae::PureBuiltin::Div, [seven, runtime])?,
                e.at(at).builtin(dae::PureBuiltin::Abs, [runtime])?,
            ];
            let mut ids = Vec::new();
            for expression in subscripts {
                let subscript = dae::Subscript::Index {
                    expression,
                    provenance: at,
                };
                ids.push(e.at(at).index(base, [subscript])?.index());
            }
            Ok(ids)
        })?;
        Ok(())
    })
    .unwrap();
    (model, indexed)
}

#[test]
fn integer_builtin_subscripts_select_one_scalar() {
    let (model, indexed) = builtin_index_model();
    model.inspect(|view| {
        let id = |raw: u32| view.expression_id(raw as usize).unwrap();
        let selected = indexed[..8]
            .iter()
            .map(|&raw| project_indexed_scalar(view, id(raw), 0, None).map(|(_, scalar)| scalar))
            .collect::<Vec<_>>();
        // div(7, 2) = 3; div(-7, 2) + 4 = 1 (div truncates); mod(-7, 3) + 1 = 3
        // (mod floors); rem(-7, 3) + 4 = 3 (rem truncates); abs(-4) = 4;
        // sign(-7) + 2 = 1; min(5, 2) = 2; max(1, 3) = 3.
        assert_eq!(
            selected,
            [Ok(2), Ok(0), Ok(2), Ok(2), Ok(3), Ok(0), Ok(1), Ok(2)]
        );
    });
}

#[test]
fn a_run_time_operand_keeps_an_integer_builtin_subscript_dynamic() {
    let (model, indexed) = builtin_index_model();
    model.inspect(|view| {
        for &raw in &indexed[8..] {
            let indexed = view.expression_id(raw as usize).unwrap();
            assert!(matches!(
                project_indexed_scalar(view, indexed, 0, None),
                Err(StaticProjectionError::Projection(
                    ProjectionError::DynamicSubscript { .. }
                ))
            ));
        }
    });
}
