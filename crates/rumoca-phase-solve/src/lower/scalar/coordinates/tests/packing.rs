//! Whole TensorLoad/register/cache equality against the original range loop.
use super::*;

fn model() -> dae::Dae {
    let mut sources = rumoca_core::SourceMap::new();
    let source = sources.add("tensor_load.mo", "Real x[14400]; parameter Real p[14400];");
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, 38)).unwrap();
    dae::Dae::construct(sources, |model| {
        let vector = model.types(|types| {
            types.derived(dae::ValueType::array(dae::ScalarType::Real, [14400]), at)
        })?;
        let (state, parameter) = model.variables(|variables| {
            Ok((
                variables.state(
                    rumoca_core::VarName::new("x"),
                    vector,
                    at,
                    Default::default(),
                )?,
                variables.parameter(
                    rumoca_core::VarName::new("p"),
                    vector,
                    at,
                    dae::VariableAttributes {
                        is_tunable: true,
                        ..Default::default()
                    },
                )?,
            ))
        })?;
        model.expressions(|expressions| {
            expressions
                .at(at)
                .coordinate(dae::CoordinateInput::State(state))?;
            expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Parameter(parameter))?;
            expressions
                .at(at)
                .coordinate(dae::CoordinateInput::PreState(state))?;
            Ok(())
        })
    })
    .unwrap()
}

fn reference_pack<'dae>(
    compiler: &mut ScalarCompiler<'_, 'dae>,
    coordinate: dae::CoordinateView<'dae>,
    span: Span,
) -> solve::Reg {
    let (variable, pre_variable) = if let Some(variable) = coordinate_variable(coordinate) {
        (variable, false)
    } else {
        (pre_coordinate_variable(coordinate).unwrap(), true)
    };
    let sampled_base = if !pre_variable && compiler.sampled_source {
        compiler.layout.pre_variables[variable as usize]
    } else {
        None
    };
    let first = compiler
        .coordinate_scalar_slot(variable, 0, pre_variable, sampled_base, span)
        .unwrap();
    let (input, input_start) = match first {
        solve::ScalarSlot::Y { index, .. } => (solve::TensorInputKind::Y, index),
        solve::ScalarSlot::P { index, .. } => (solve::TensorInputKind::P, index),
        _ => unreachable!(),
    };
    original_loop(
        compiler,
        CoordinateExtent {
            variable,
            count: 14400,
            pre_variable,
            sampled_base,
            input_start,
        },
        span,
    )
    .unwrap();
    let dst_start = compiler.next_register;
    for _ in 0..14400 {
        compiler.register(span).unwrap();
    }
    compiler
        .emit(solve::LinearOp::TensorLoad {
            dst_start,
            input,
            input_start,
            count: 14400,
            seed_start: None,
            lanes: 1,
        })
        .unwrap();
    compiler.tensor_load_cache.insert(
        super::super::super::TensorLoadKey {
            context: compiler.context_id,
            input,
            input_start,
            count: 14400,
        },
        dst_start,
    );
    dst_start
}

#[test]
fn previous_array_is_one_load_only_on_the_owning_clock() {
    let mut sources = rumoca_core::SourceMap::new();
    let source = sources.add("history.mo", "discrete Real buf[4000];");
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, 23)).unwrap();
    let model = dae::Dae::construct(sources, |model| {
        let vector = model.types(|types| {
            types.derived(dae::ValueType::array(dae::ScalarType::Real, [4000]), at)
        })?;
        let buffer = model.variables(|variables| {
            variables.discrete_real(
                rumoca_core::VarName::new("buf"),
                vector,
                at,
                Default::default(),
            )
        })?;
        let clock = model.clocks(|clocks| {
            let interval = rumoca_core::ClockLattice::from_interval_counter(1, 10).unwrap();
            let clock = clocks.periodic(interval, at)?;
            clocks.own_discrete_real(clock.into(), buffer, at)?;
            clocks.periodic(
                rumoca_core::ClockLattice::from_interval_counter(1, 5).unwrap(),
                at,
            )?;
            Ok(clock)
        })?;
        let id = model.temporal(|t| t.previous_discrete_real(clock.into(), buffer, at))?;
        model.expressions(|e| e.at(at).coordinate(dae::CoordinateInput::Previous(id)))?;
        Ok(())
    })
    .unwrap();
    model.inspect(|view| {
        let layout = crate::layout::lower_layout(view).unwrap();
        let mut compiler = ScalarCompiler::new(view, &layout, None);
        let expression = view.expression_id(0).unwrap();
        let (id, previous) = view.previous_values().next().unwrap();
        let coordinate = dae::CoordinateView::Previous(id);
        compiler.active_clock = Some(previous.clock());
        for _ in 0..2 {
            assert_eq!(
                compiler
                    .pack_coordinate(expression, coordinate, at.span())
                    .unwrap(),
                Some(0)
            );
        }
        assert_eq!(
            compiler.ops,
            [solve::LinearOp::TensorLoad {
                dst_start: 0,
                input: solve::TensorInputKind::P,
                input_start: layout.previous_values[id.index() as usize],
                count: 4000,
                seed_start: None,
                lanes: 1,
            }]
        );
        for clock in [None, Some(view.clocks().nth(1).unwrap().0)] {
            compiler.active_clock = clock;
            let error = compiler
                .pack_coordinate(expression, coordinate, at.span())
                .unwrap_err();
            assert!(error.to_string().contains("owning clock"), "{error}");
        }
        assert_eq!(compiler.next_register, 4000);
        assert_eq!(compiler.ops.len(), 1);
    });
}

#[test]
fn full_capacity_tensor_load_program_and_cache_equal_original_loop() {
    let model = model();
    model.inspect(|view| {
        let mut layout = crate::layout::lower_layout(view).unwrap();
        layout.pre_variables[0] = Some(14400);
        compare_expressions(view, &layout);
    });
}

fn compare_expressions<'dae>(view: dae::DaeView<'dae>, layout: &LoweredLayout<'dae>) {
    for sampled in [false, true] {
        compare_sampled(view, layout, sampled);
    }
}

fn compare_sampled<'dae>(view: dae::DaeView<'dae>, layout: &LoweredLayout<'dae>, sampled: bool) {
    for index in 0..view.expression_count() {
        let expression = view.expression_id(index).unwrap();
        let node = view.expression(expression).unwrap();
        let dae::ExpressionOperation::Coordinate(coordinate) = node.operation() else {
            unreachable!()
        };
        let span = node.provenance().span();
        let mut actual = ScalarCompiler::new(view, layout, None);
        actual.sampled_source = sampled;
        let mut reference = ScalarCompiler::new(view, layout, None);
        reference.sampled_source = sampled;
        let expected = reference_pack(&mut reference, coordinate, span);
        assert_eq!(
            actual
                .pack_coordinate(expression, coordinate, span)
                .unwrap(),
            Some(expected)
        );
        assert_eq!(actual.ops, reference.ops);
        assert_eq!(actual.next_register, reference.next_register);
        assert_eq!(actual.tensor_load_cache, reference.tensor_load_cache);
        let before = actual.ops.clone();
        assert_eq!(
            actual
                .pack_coordinate(expression, coordinate, span)
                .unwrap(),
            Some(expected)
        );
        assert_eq!(actual.ops, before);
        assert_eq!(actual.next_register, 14400);
    }
}

#[test]
fn register_overflow_does_not_publish_tensor_load_or_cache() {
    let model = model();
    model.inspect(|view| {
        let layout = crate::layout::lower_layout(view).unwrap();
        let mut compiler = ScalarCompiler::new(view, &layout, None);
        let expression = view.expression_id(0).unwrap();
        let node = view.expression(expression).unwrap();
        let dae::ExpressionOperation::Coordinate(coordinate) = node.operation() else {
            unreachable!()
        };
        compiler.next_register = solve::Reg::MAX - 1;
        let error = compiler
            .pack_coordinate(expression, coordinate, node.provenance().span())
            .unwrap_err();
        assert!(error.to_string().contains("Solve register index overflow"));
        assert_eq!(error.source_span(), Some(node.provenance().span()));
        assert_eq!(compiler.next_register, solve::Reg::MAX - 1);
        assert!(compiler.ops.is_empty());
        assert!(compiler.tensor_load_cache.is_empty());
    });
}
