//! Array-valued branches are evaluated together when the whole value is needed.
use super::*;

fn selected_vector() -> dae::Dae {
    let source = TestSource::new(
        "parameter Real p[4]; parameter Integer i; Real x[4] = if time > 0 then p/(i*i) else p;",
    );
    let at = source.at(0, 58);
    dae::Dae::construct(source.map, |model| {
        let vector = model
            .types(|types| types.derived(dae::ValueType::array(dae::ScalarType::Real, [4]), at))?;
        let integer = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at))?;
        let (p, i, x) = model.variables(|variables| {
            Ok((
                variables.parameter(VarName::new("p"), vector, at, Default::default())?,
                variables.parameter(VarName::new("i"), integer, at, Default::default())?,
                variables.algebraic(VarName::new("x"), vector, at, Default::default())?,
            ))
        })?;
        let residual = model.expressions(|expressions| {
            let p = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Parameter(p))?;
            let x = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Algebraic(x))?;
            let t = expressions.at(at).coordinate(dae::CoordinateInput::Time)?;
            let zero = expressions.at(at).literal(dae::DaeLiteral::Real(0.0))?;
            let guard = expressions
                .at(at)
                .binary(dae::BinaryOperator::Greater, t, zero)?;
            let i = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Parameter(i))?;
            let divisor = expressions
                .at(at)
                .binary(dae::BinaryOperator::Multiply, i, i)?;
            let scaled = expressions
                .at(at)
                .binary(dae::BinaryOperator::Divide, p, divisor)?;
            let selected = expressions.at(at).conditional([(guard, scaled)], p)?;
            expressions
                .at(at)
                .binary(dae::BinaryOperator::Subtract, x, selected)
        })?;
        model.continuous(|continuous| continuous.value_equation(at, residual))
    })
    .unwrap()
}

#[test]
fn a_whole_array_receiver_uses_one_lazy_selected_arm() {
    let solve = lower_solve_problem(&selected_vector()).unwrap();
    let [ComputeNode::ScalarPrograms(rows)] = solve.continuous.residual.nodes.as_slice() else {
        panic!("one vector residual block expected");
    };
    let widths = rows
        .programs()
        .iter()
        .flatten()
        .filter_map(|op| match op {
            LinearOp::FunctionConditional { program, .. } => Some(program.result_count),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(widths, [4]);
    // Integer overflow in the unselected branch must never execute.
    for (time, index, expected) in [
        (0.0, 1e11, [2.0, 4.0, 6.0, 8.0]),
        (2.0, 2.0, [0.5, 1.0, 1.5, 2.0]),
    ] {
        let p = [2.0, 4.0, 6.0, 8.0, index];
        let mut result = [0.0; 4];
        rumoca_eval_solve::eval_scalar_program_block(rows, &[0.0; 4], &p, time, None, &mut result)
            .unwrap();
        assert_eq!(result, expected.map(|value| -value));
    }
}
