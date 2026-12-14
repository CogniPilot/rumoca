use super::*;
use rumoca_eval_solve::{TypedValue, eval_pure_call};
use solve::SolveValueKind::Integer;

#[test]
fn runtime_tensor_size_returns_all_extents_in_axis_order() {
    let calls = lower_root_call(&runtime_matrix_shape());
    let owner = &calls.owners()[0];
    for rows in [2, 0, 5] {
        let input = TypedValue::construct(owner.inputs()[0].clone(), vec![Integer(rows)]).unwrap();
        let extent = eval_pure_call(&calls, owner.id(), &[input]).unwrap();
        assert_eq!(extent[0].value_type().dimensions(), [2]);
        assert_eq!(extent[0].elements(), [Integer(rows), Integer(3)]);
    }
}

fn runtime_matrix_shape() -> dae::Dae {
    let mut sources = SourceMap::new();
    let statement = "dims := size(fill(1.0, rows, 3));";
    let source = sources.add("shape.mo", statement);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, statement.len())).unwrap();
    dae::Dae::construct(sources, |model| {
        let (integer, dimensions) = model.types(|types| {
            Ok((
                types.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at)?,
                types.derived(dae::ValueType::array(dae::ScalarType::Integer, [2]), at)?,
            ))
        })?;
        let (function, ()) = model.function(
            dae::FunctionSignature::new(VarName::new("matrixShape"), [integer], [dimensions], at),
            |model, reservation| {
                let (rows, dims) = model.functions(|functions| {
                    Ok((
                        functions.parameter(&reservation, VarName::new("rows"), 0, at)?,
                        functions.output(&reservation, VarName::new("dims"), 0, at)?,
                    ))
                })?;
                let shape = model.expressions(|expressions| {
                    let rows = expressions.at(at).function_parameter(rows)?;
                    let columns = expressions.at(at).literal(dae::DaeLiteral::Integer(3))?;
                    let element = expressions.at(at).literal(dae::DaeLiteral::Real(1.0))?;
                    let tensor = expressions
                        .at(at)
                        .builtin(dae::PureBuiltin::Fill, [element, rows, columns])?;
                    expressions.at(at).builtin(dae::PureBuiltin::Size, [tensor])
                })?;
                let mut body = model.functions(|functions| functions.begin(reservation, at))?;
                model.functions(|functions| {
                    functions.assign(&mut body, dims, shape, at)?;
                    functions.define(body, at)
                })
            },
        )?;
        let rows = model.variables(|variables| {
            variables.input(
                VarName::new("rows"),
                integer,
                dae::InputVariability::Discrete,
                at,
                dae::VariableAttributes::default(),
            )
        })?;
        model.expressions(|expressions| {
            let rows = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Input(rows))?;
            expressions.at(at).call(function, 0, [rows])
        })?;
        Ok(())
    })
    .unwrap()
}
