use rumoca_core::{SourceMap, Span, StateSelect, VarName};
use rumoca_ir_dae as dae;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

#[test]
fn a_varying_linear_solve_preserves_its_second_derivative() {
    for theta0 in [0.2_f64, 2.0] {
        let model = inverse_motion(theta0);
        for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
            check_inverse_motion(&model, theta0, solver_mode);
        }
    }
}

/// Two independent varying solves reduce in separate rounds. Each rebuild
/// issues one `linear_solve` helper per extent, and a source copy of an
/// earlier round's helper maps onto it, so rounds never accumulate copies.
#[test]
fn reduction_rounds_keep_one_linear_solve_helper_per_extent() {
    let model = inverse_motions(0.2, 2);
    let prepared = rumoca_phase_structural::prepare_for_solve(&model).unwrap();
    let functions = prepared.as_dae().inspect(|view| {
        (0..view.function_count())
            .map(|index| view.function(view.function_id(index).unwrap()).unwrap())
            .map(|function| function.name().to_string())
            .collect::<Vec<_>>()
    });
    assert_eq!(functions, ["$linear_solve_1"]);
}

fn check_inverse_motion(model: &dae::Dae, theta0: f64, solver_mode: SimSolverMode) {
    let result = simulate_dae_with_diagnostics(
        model,
        &SimOptions {
            t_end: 0.1,
            dt: Some(0.01),
            solver_mode,
            ..Default::default()
        },
    )
    .unwrap();
    for (row, &time) in result.times.iter().enumerate() {
        let theta = theta0 + time;
        let inverse = 1.0 / (1.0 + theta);
        for (name, expected) in [
            ("theta", theta),
            ("x", inverse - 1.0),
            ("v", -inverse * inverse),
            ("a", 2.0 * inverse * inverse * inverse),
        ] {
            let column = result.names.iter().position(|value| value == name).unwrap();
            let actual = result.data[column][row];
            assert!(
                (actual - expected).abs() < 1e-6,
                "{solver_mode:?} {name}({time}): {actual} != {expected}"
            );
        }
    }
}

fn inverse_motion(theta0: f64) -> dae::Dae {
    inverse_motions(theta0, 1)
}

/// `chains` independent motions `x_k + 1 = solve([k + theta], {1})[1]`; the
/// first keeps the unsuffixed names `x`, `v` and `a`.
fn inverse_motions(theta0: f64, chains: usize) -> dae::Dae {
    let text = "der(theta)=1; der(x)=v; der(v)=a; x+1=solve([k+theta],{1})[1];";
    let mut sources = SourceMap::new();
    let source = sources.add("inverse_motion.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
    dae::Dae::construct(sources, |model| {
        let real = model.types(|t| t.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let theta_start = model.expressions(|e| e.at(at).literal(dae::DaeLiteral::Real(theta0)))?;
        let starts = (1..=chains)
            .map(|k| model.expressions(|e| motion_starts(e, at, k as f64 + theta0)))
            .collect::<Result<Vec<_>, _>>()?;
        let (theta, motions) = model.variables(|variables| {
            let theta = variables.state(
                VarName::new("theta"),
                real,
                at,
                dae::VariableAttributes {
                    start: Some(theta_start),
                    fixed: Some(vec![true]),
                    state_select: StateSelect::Always,
                    ..Default::default()
                },
            )?;
            let motions = starts
                .iter()
                .enumerate()
                .map(|(k, starts)| declare_motion(variables, real, at, k, starts))
                .collect::<Result<Vec<_>, _>>()?;
            Ok((theta, motions))
        })?;
        let residuals = model.expressions(|e| {
            let theta_value = e.at(at).coordinate(dae::CoordinateInput::State(theta))?;
            let one = e.at(at).literal(dae::DaeLiteral::Real(1.0))?;
            let mut residuals = Vec::with_capacity(1 + 3 * chains);
            let mut derivatives = vec![(theta, one)];
            for (k, &(x, v, a)) in motions.iter().enumerate() {
                residuals.push(solve_constraint(e, at, theta_value, x, k)?);
                let v_value = e.at(at).coordinate(dae::CoordinateInput::State(v))?;
                let a_value = e.at(at).coordinate(dae::CoordinateInput::Algebraic(a))?;
                derivatives.extend([(x, v_value), (v, a_value)]);
            }
            for (state, rhs) in derivatives {
                let derivative = e
                    .at(at)
                    .coordinate(dae::CoordinateInput::Derivative(state))?;
                residuals.push(
                    e.at(at)
                        .binary(dae::BinaryOperator::Subtract, derivative, rhs)?,
                );
            }
            Ok(residuals)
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

/// Exact starts of `x`, `v` and a zero start for `a`, at `1 / denominator`.
fn motion_starts<'dae>(
    e: &mut dae::Expressions<'_, 'dae>,
    at: dae::DaeProvenance,
    denominator: f64,
) -> Result<Vec<dae::ExprId<'dae>>, dae::DaeConstructionError> {
    let inverse = 1.0 / denominator;
    [inverse - 1.0, -inverse * inverse, 0.0]
        .map(|value| e.at(at).literal(dae::DaeLiteral::Real(value)))
        .into_iter()
        .collect()
}

fn declare_motion<'dae>(
    variables: &mut dae::Variables<'_, 'dae>,
    real: dae::ValueTypeId<'dae>,
    at: dae::DaeProvenance,
    k: usize,
    starts: &[dae::ExprId<'dae>],
) -> Result<
    (
        dae::StateId<'dae>,
        dae::StateId<'dae>,
        dae::AlgebraicId<'dae>,
    ),
    dae::DaeConstructionError,
> {
    let suffix = if k == 0 {
        String::new()
    } else {
        (k + 1).to_string()
    };
    let attributes = |start, state_select| dae::VariableAttributes {
        start: Some(start),
        fixed: Some(vec![false]),
        state_select,
        ..Default::default()
    };
    let x = variables.state(
        VarName::new(format!("x{suffix}")),
        real,
        at,
        attributes(starts[0], StateSelect::Default),
    )?;
    let v = variables.state(
        VarName::new(format!("v{suffix}")),
        real,
        at,
        attributes(starts[1], StateSelect::Default),
    )?;
    let a = variables.algebraic(
        VarName::new(format!("a{suffix}")),
        real,
        at,
        attributes(starts[2], StateSelect::default()),
    )?;
    Ok((x, v, a))
}

/// `x + 1 - solve([k + 1 + theta], {1})[1]`.
fn solve_constraint<'dae>(
    e: &mut dae::Expressions<'_, 'dae>,
    at: dae::DaeProvenance,
    theta: dae::ExprId<'dae>,
    x: dae::StateId<'dae>,
    k: usize,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let x_value = e.at(at).coordinate(dae::CoordinateInput::State(x))?;
    let one = e.at(at).literal(dae::DaeLiteral::Real(1.0))?;
    let offset = e.at(at).literal(dae::DaeLiteral::Real((k + 1) as f64))?;
    let coefficient = e.at(at).binary(dae::BinaryOperator::Add, offset, theta)?;
    let matrix_row = e.at(at).array([coefficient])?;
    let matrix = e.at(at).array([matrix_row])?;
    let rhs = e.at(at).array([one])?;
    let value = e
        .at(at)
        .builtin(dae::PureBuiltin::LinearSolve, [matrix, rhs])?;
    let index = e.at(at).literal(dae::DaeLiteral::Integer(1))?;
    let value = e.at(at).index(
        value,
        [dae::Subscript::Index {
            expression: index,
            provenance: at,
        }],
    )?;
    let lhs = e.at(at).binary(dae::BinaryOperator::Add, x_value, one)?;
    e.at(at).binary(dae::BinaryOperator::Subtract, lhs, value)
}
