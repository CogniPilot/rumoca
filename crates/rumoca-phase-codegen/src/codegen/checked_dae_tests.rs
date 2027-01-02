use rumoca_core::{ClockLattice, ClockRational, SourceMap, Span, TypeId, VarName};

use super::*;

fn empty_checked_dae() -> dae::Dae {
    dae::Dae::construct(SourceMap::new(), |_| Ok(())).expect("empty checked DAE is valid")
}

#[test]
fn dae_template_context_is_a_semantic_projection_not_wire_storage() {
    let dae = empty_checked_dae();
    let json = dae_template_json(&dae).expect("checked DAE projects");

    assert_eq!(
        json.pointer("/schema/name")
            .and_then(serde_json::Value::as_str),
        Some("rumoca.checked-dae-template")
    );
    assert_eq!(
        json.pointer("/schema/version")
            .and_then(serde_json::Value::as_u64),
        Some(u64::from(dae_backend::TEMPLATE_SCHEMA_VERSION))
    );
    assert!(json.get("variables").is_some());
    assert!(json.get("expressions").is_some());
    assert!(json.get("systems").is_some());
    assert!(json.get("source_map").is_none());
    assert!(json.get("storage").is_none());
}

#[test]
fn dae_template_retains_loaded_external_table_descriptors() {
    let table = rumoca_core::ExternalTableData {
        id: 9_007_199_254_740_993,
        data: vec![vec![0.0, 10.0, 20.0], vec![1.0, 12.0, 24.0]].into(),
        columns: vec![3, 2],
        smoothness: 1,
        extrapolation: 2,
        axis: rumoca_core::TableAxis::Abscissa,
    };
    let model = dae::Dae::construct_with_metadata(
        SourceMap::new(),
        dae::DaeRootKind::Complete { span: None },
        vec![table],
        |_| Ok(()),
    )
    .unwrap();
    let projected = dae_template_json(&model).expect("table descriptors project");
    assert_eq!(
        projected["external_tables"],
        serde_json::json!(model.external_tables())
    );
    let rendered = render_template(
        &model,
        "{% for table in dae.external_tables %}{{ table.id }}:{{ table.columns|tojson }}{% endfor %}",
    ).expect("table descriptors render without Solve lowering");
    assert_eq!(rendered, "9007199254740993:[3,2]");
    assert_eq!(
        dae_template_json(&empty_checked_dae()).unwrap()["external_tables"],
        serde_json::json!([])
    );
}

#[test]
fn dae_render_context_accepts_only_a_finalized_checked_root() {
    let dae = empty_checked_dae();
    let rendered = render_template(&dae, "{{ ir_kind }}:{{ dae.schema.version }}")
        .expect("checked DAE render succeeds");

    assert_eq!(
        rendered,
        format!("dae:{}", dae_backend::TEMPLATE_SCHEMA_VERSION)
    );
}

#[test]
fn dae_template_targets_retain_aggregate_identity_and_selected_offsets() {
    let text = "Boolean m[2]; m[1] = true; m[2] = false;";
    let mut sources = SourceMap::new();
    let source = sources.add("SelectedTargets.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
    let model = dae::Dae::construct(sources, |model| {
        let ty = model.types(|types| {
            types.derived(dae::ValueType::array(dae::ScalarType::Boolean, [2]), at)
        })?;
        let variable = model.variables(|variables| {
            variables.discrete_value(
                VarName::new("m"),
                ty,
                at,
                dae::VariableAttributes::default(),
            )
        })?;
        let targets = [
            model.discrete_value_element(variable, &[1], at)?,
            model.discrete_value_element(variable, &[2], at)?,
        ];
        let value = model.expressions(|expressions| {
            expressions.at(at).literal(dae::DaeLiteral::Boolean(true))
        })?;
        model.b1c_selected(targets, |topology| {
            topology.selected_owner(at, targets, |owner| owner.always(at, [(value, at); 2]))?;
            Ok(())
        })
    })
    .unwrap();
    let json = dae_template_json(&model).unwrap();
    assert_eq!(json["variables"].as_array().unwrap().len(), 1);
    assert_eq!(
        json.pointer("/systems/discrete_values/owners/0/targets")
            .unwrap(),
        &serde_json::json!([
            {"variable": 0, "scalar_selection": 0}, {"variable": 0, "scalar_selection": 1},
        ])
    );
}

#[test]
fn dae_modelica_retains_initial_parameter_definitions_without_numeric_rows() {
    let text = "parameter Boolean branch(fixed=false); initial equation branch = true;";
    let mut sources = SourceMap::new();
    let source = sources.add("InitialParameter.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
    let model = dae::Dae::construct(sources, |model| {
        let boolean = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Boolean), at))?;
        let branch = model.variables(|variables| {
            variables.parameter(
                VarName::new("branch"),
                boolean,
                at,
                dae::VariableAttributes {
                    fixed: Some(vec![false]),
                    ..Default::default()
                },
            )
        })?;
        let value = model.expressions(|expressions| {
            expressions.at(at).literal(dae::DaeLiteral::Boolean(true))
        })?;
        model.initialization(|initialization| {
            initialization.parameter_initial_value(branch, value, at)?;
            Ok(())
        })
    })
    .unwrap();
    let template =
        crate::templates::builtin_template_source("dae-modelica", "dae_modelica.mo.jinja").unwrap();
    let rendered = render_template_with_name(&model, template, "InitialParameter").unwrap();
    assert!(
        rendered.contains("parameter Boolean branch(fixed = false);"),
        "{rendered}"
    );
    assert!(rendered.contains("initial equation"), "{rendered}");
    assert!(rendered.contains("branch = true;"), "{rendered}");
}

#[test]
fn dae_template_preserves_rank_three_transpose_axis_semantics() {
    let text = "input Real x[2,3,4]; transpose(x)";
    let mut source_map = SourceMap::new();
    let source = source_map.add("transpose.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
    let dae = dae::Dae::construct(source_map, |dae| {
        let tensor = dae.types(|types| {
            types.intern(
                TypeId::new(0),
                dae::ValueType::array(dae::ScalarType::Real, [2, 3, 4]),
                at,
            )
        })?;
        let input = dae.variables(|variables| {
            variables.input(
                VarName::new("x"),
                tensor,
                dae::InputVariability::Continuous,
                at,
                dae::VariableAttributes::default(),
            )
        })?;
        dae.expressions(|expressions| {
            let input = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Input(input))?;
            expressions
                .at(at)
                .builtin(dae::PureBuiltin::Transpose, [input])?;
            Ok(())
        })
    })
    .unwrap();

    let projected = dae_template_json(&dae).unwrap();
    let expressions = projected["expressions"].as_array().unwrap();
    assert_eq!(
        expressions[0]["value_type"]["dimensions"],
        serde_json::json!([2, 3, 4])
    );
    assert_eq!(
        expressions[1]["value_type"]["dimensions"],
        serde_json::json!([3, 2, 4])
    );
    assert_eq!(expressions[1]["operation"]["builtin"], "transpose");
    assert_eq!(
        expressions[1]["operation"]["arguments"],
        serde_json::json!([0])
    );
}

#[test]
fn checked_modelica_distinguishes_omitted_and_explicit_unit_range_steps() {
    let source = "parameter Integer a[3] = 1:3; parameter Integer b[3] = 4:1:6;";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("ranges.mo", source);
    let at = |snippet: &str, occurrence: usize| {
        let start = source
            .match_indices(snippet)
            .nth(occurrence)
            .map(|(start, _)| start)
            .unwrap();
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .unwrap()
    };
    let dae = dae::Dae::construct(source_map, |model| {
        let integers = model.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Integer, [3]),
                at("Integer a[3]", 0),
            )
        })?;
        let omitted = model.expressions(|expressions| {
            let start = expressions
                .at(at("1", 0))
                .literal(dae::DaeLiteral::Integer(1))?;
            let stop = expressions
                .at(at("3", 1))
                .literal(dae::DaeLiteral::Integer(3))?;
            expressions.at(at("1:3", 0)).range(start, None, stop)
        })?;
        let explicit = model.expressions(|expressions| {
            let start = expressions
                .at(at("4", 0))
                .literal(dae::DaeLiteral::Integer(4))?;
            let step = expressions
                .at(at("1", 1))
                .literal(dae::DaeLiteral::Integer(1))?;
            let stop = expressions
                .at(at("6", 0))
                .literal(dae::DaeLiteral::Integer(6))?;
            expressions
                .at(at("4:1:6", 0))
                .range(start, Some(step), stop)
        })?;
        model.variables(|variables| {
            variables.parameter(
                VarName::new("a"),
                integers,
                at("parameter Integer a[3]", 0),
                dae::VariableAttributes {
                    binding: Some(omitted),
                    ..dae::VariableAttributes::default()
                },
            )?;
            variables.parameter(
                VarName::new("b"),
                integers,
                at("parameter Integer b[3]", 0),
                dae::VariableAttributes {
                    binding: Some(explicit),
                    ..dae::VariableAttributes::default()
                },
            )?;
            Ok(())
        })
    })
    .unwrap();

    let projected = dae_template_json(&dae).unwrap();
    let ranges = projected["expressions"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|expression| {
            (expression["operation"]["kind"] == "range").then_some(&expression["operation"])
        })
        .collect::<Vec<_>>();
    assert_eq!(ranges.len(), 2);
    assert_eq!(ranges[0]["start"]["value"], 1);
    assert!(ranges[0]["explicit_step"].is_null());
    assert_eq!(ranges[0]["stop"]["value"], 3);
    assert_eq!(ranges[1]["explicit_step"]["value"], 1);
    assert!(ranges[0].get("step").is_none());
    for bound in [&ranges[0]["start"], &ranges[0]["stop"]] {
        assert!(bound["expression"].is_u64());
        assert!(bound["provenance"]["span"].is_object());
    }

    let template =
        crate::templates::builtin_template_source("dae-modelica", "dae_modelica.mo.jinja").unwrap();
    let rendered = render_template_with_name(&dae, template, "Ranges").unwrap();
    assert!(rendered.contains("parameter Integer a[3] = 1:3;"));
    assert!(rendered.contains("parameter Integer b[3] = 4:1:6;"));
}

#[test]
fn dae_modelica_target_walks_the_checked_expression_arena() {
    let source = "model M parameter Real p = 2; Real x; equation der(x) = p; end M;";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("M.mo", source);
    let at = |snippet: &str| {
        let start = source.find(snippet).expect("fixture snippet exists");
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    };
    let equation_parameter = {
        let start = source.rfind("= p;").expect("equation parameter exists") + 2;
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + 1))
            .expect("equation parameter provenance is exact")
    };
    let dae = dae::Dae::construct(source_map, |dae| {
        let real = dae.types(|types| {
            types.intern(
                TypeId::new(0),
                dae::ValueType::scalar(dae::ScalarType::Real),
                at("Real p"),
            )
        })?;
        let two = dae.expressions(|expressions| {
            expressions.at(at("2")).literal(dae::DaeLiteral::Real(2.0))
        })?;
        let parameter = dae.variables(|variables| {
            variables.parameter(
                VarName::new("p"),
                real,
                at("parameter Real p = 2"),
                dae::VariableAttributes {
                    binding: Some(two),
                    ..dae::VariableAttributes::default()
                },
            )
        })?;
        let state = dae.variables(|variables| {
            variables.state(
                VarName::new("x"),
                real,
                at("Real x"),
                dae::VariableAttributes::default(),
            )
        })?;
        let residual = dae.expressions(|expressions| {
            let derivative = expressions
                .at(at("der(x)"))
                .coordinate(dae::CoordinateInput::Derivative(state))?;
            let parameter = expressions
                .at(equation_parameter)
                .coordinate(dae::CoordinateInput::Parameter(parameter))?;
            expressions.at(at("der(x) = p")).binary(
                dae::BinaryOperator::Subtract,
                derivative,
                parameter,
            )
        })?;
        dae.continuous(|continuous| continuous.value_equation(at("der(x) = p"), residual))
    })
    .expect("checked fixture constructs");
    let template =
        crate::templates::builtin_template_source("dae-modelica", "dae_modelica.mo.jinja")
            .expect("checked DAE Modelica template exists");

    let rendered =
        render_template_with_name(&dae, template, "M").expect("checked DAE target renders");

    assert!(rendered.contains("parameter Real p = 2.0;"));
    assert!(rendered.contains("Real x;"));
    assert!(rendered.contains("0.0 = (der(x) - p);"));
    assert!(!rendered.contains("dae.x"));
    assert_eq!(
        dae_template_json(&dae).unwrap()["schema"]["name"],
        "rumoca.checked-dae-template"
    );
}

#[test]
fn dae_modelica_target_renders_typed_periodic_clock_interval() {
    let source = "model M Real y; equation y = interval(u); end M;";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("clock_interval.mo", source);
    let at = |snippet: &str| {
        let start = source.find(snippet).expect("fixture snippet exists");
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    };
    let interval_at = at("interval(u)");
    let dae = dae::Dae::construct(source_map, |dae| {
        let real = dae.types(|types| {
            types.intern(
                TypeId::new(0),
                dae::ValueType::scalar(dae::ScalarType::Real),
                at("Real y"),
            )
        })?;
        let y = dae.variables(|variables| {
            variables.algebraic(
                VarName::new("y"),
                real,
                at("Real y"),
                dae::VariableAttributes::default(),
            )
        })?;
        let clock = dae.clocks(|clocks| {
            clocks.periodic(
                ClockLattice::new(
                    ClockRational::new(1, 8).expect("fixture period is exact"),
                    ClockRational::ZERO,
                )
                .expect("fixture lattice is valid"),
                at("u"),
            )
        })?;
        let residual = dae.expressions(|expressions| {
            let y = expressions
                .at(at("y = interval(u)"))
                .coordinate(dae::CoordinateInput::Algebraic(y))?;
            let interval = expressions
                .at(interval_at)
                .coordinate(dae::CoordinateInput::ClockInterval(clock))?;
            expressions
                .at(at("y = interval(u)"))
                .binary(dae::BinaryOperator::Subtract, y, interval)
        })?;
        dae.continuous(|continuous| continuous.value_equation(at("y = interval(u)"), residual))
    })
    .expect("checked periodic interval fixture constructs");

    let projected = dae_template_json(&dae).expect("checked DAE projects");
    let interval = projected["expressions"]
        .as_array()
        .expect("expressions are dense")
        .iter()
        .find(|expression| {
            expression["operation"]["kind"] == "coordinate"
                && expression["operation"]["coordinate"]["kind"] == "clock_interval"
        })
        .expect("periodic interval coordinate is projected");
    assert_eq!(
        interval["provenance"],
        serde_json::to_value(interval_at).expect("provenance serializes")
    );

    let template =
        crate::templates::builtin_template_source("dae-modelica", "dae_modelica.mo.jinja")
            .expect("checked DAE Modelica template exists");
    let rendered =
        render_template_with_name(&dae, template, "M").expect("periodic interval renders");
    assert!(rendered.contains("0.0 = (y - interval());"));
    assert!(!rendered.contains("unsupported-feature:dae-modelica-coordinate:clock_interval"));
}

#[test]
fn dae_modelica_target_fails_closed_on_unowned_array_update() {
    let source = "parameter Integer a[2] = {1, 2};";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("array_update.mo", source);
    let at = |snippet: &str| {
        let start = source.find(snippet).expect("fixture snippet exists");
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    };
    let dae = dae::Dae::construct(source_map, |dae| {
        let integers = dae.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Integer, [2]),
                at("Integer a[2]"),
            )
        })?;
        let update = dae.expressions(|expressions| {
            let one = expressions
                .at(at("1"))
                .literal(dae::DaeLiteral::Integer(1))?;
            let two = expressions
                .at(at("2"))
                .literal(dae::DaeLiteral::Integer(2))?;
            let base = expressions.at(at("{1, 2}")).array([one, two])?;
            expressions.at(at("{1, 2}")).array_update(
                base,
                two,
                [dae::Subscript::Index {
                    expression: one,
                    provenance: at("1"),
                }],
            )
        })?;
        dae.variables(|variables| {
            variables.parameter(
                VarName::new("a"),
                integers,
                at("parameter Integer a[2]"),
                dae::VariableAttributes {
                    binding: Some(update),
                    ..dae::VariableAttributes::default()
                },
            )
        })?;
        Ok(())
    })
    .expect("checked DAE accepts the typed array update");
    let template =
        crate::templates::builtin_template_source("dae-modelica", "dae_modelica.mo.jinja").unwrap();

    let error = render_template_with_name(&dae, template, "M")
        .expect_err("the Modelica target must reject an unowned array update")
        .to_string();

    assert!(error.contains("unsupported-feature:dae-modelica-expression:array_update"));
}

#[test]
fn dae_modelica_target_rejects_nonprimary_function_output() {
    let source = "function pair output Real a; output Real b; algorithm a := 1.0; b := 2.0; end pair; parameter Real p = pair();";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("multi_output.mo", source);
    let at = |snippet: &str| {
        let start = source.find(snippet).expect("fixture snippet exists");
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    };
    let dae = dae::Dae::construct(source_map, |dae| {
        let real = dae.types(|types| {
            types.derived(
                dae::ValueType::scalar(dae::ScalarType::Real),
                at("function pair"),
            )
        })?;
        let signature = dae::FunctionSignature::new(
            VarName::new("pair"),
            [],
            [real, real],
            at("function pair"),
        );
        let function = dae
            .function(signature, |dae, reservation| {
                let first = dae.functions(|functions| {
                    functions.output(&reservation, VarName::new("a"), 0, at("output Real a"))
                })?;
                let second = dae.functions(|functions| {
                    functions.output(&reservation, VarName::new("b"), 1, at("output Real b"))
                })?;
                let mut body =
                    dae.functions(|functions| functions.begin(reservation, at("function pair")))?;
                let one = dae.expressions(|expressions| {
                    expressions
                        .at(at("1.0"))
                        .literal(dae::DaeLiteral::Real(1.0))
                })?;
                let two = dae.expressions(|expressions| {
                    expressions
                        .at(at("2.0"))
                        .literal(dae::DaeLiteral::Real(2.0))
                })?;
                dae.functions(|functions| {
                    functions.assign(&mut body, first, one, at("a := 1.0"))?;
                    functions.assign(&mut body, second, two, at("b := 2.0"))?;
                    functions.define(body, at("function pair"))
                })
            })?
            .0;
        let selected_second =
            dae.expressions(|expressions| expressions.at(at("pair()")).call(function, 1, []))?;
        dae.variables(|variables| {
            variables.parameter(
                VarName::new("p"),
                real,
                at("parameter Real p"),
                dae::VariableAttributes {
                    binding: Some(selected_second),
                    ..dae::VariableAttributes::default()
                },
            )
        })?;
        Ok(())
    })
    .expect("checked DAE preserves the selected function output");
    let template =
        crate::templates::builtin_template_source("dae-modelica", "dae_modelica.mo.jinja").unwrap();

    let error = render_template_with_name(&dae, template, "M")
        .expect_err("the Modelica target must not substitute output zero")
        .to_string();

    assert!(error.contains("unsupported-feature:dae-modelica-call-output:1"));
}

#[test]
fn dae_modelica_target_rejects_mismatched_array_update_base() {
    let template =
        crate::templates::builtin_template_source("dae-modelica", "dae_modelica.mo.jinja").unwrap();
    let dae = checked_array_update_owner_fixture(false)
        .expect("a current definition of another target is constructible");
    let error = render_template_with_name(&dae, template, "M")
        .expect_err("the Modelica target must reject an unproved update base")
        .to_string();
    assert!(error.contains("unsupported-feature:dae-modelica-array-update-owner"));

    let stale = checked_array_update_owner_fixture(true)
        .expect_err("checked function ownership rejects a stale same-target definition");
    assert!(matches!(
        stale,
        dae::DaeConstructionError::InvalidFunctionValueRead { .. }
    ));
}

fn checked_array_update_owner_fixture(
    stale_same_target: bool,
) -> Result<dae::Dae, dae::DaeConstructionError> {
    let source = "function f output Real a[2]; output Real b[2]; algorithm a := {1.0, 2.0}; b := {3.0, 4.0}; b := b; b := a; b[1] := 5.0; end f;";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("array_update_owner.mo", source);
    let at = |snippet: &str| {
        let start = source.find(snippet).expect("fixture snippet exists");
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    };
    let rhs_at = |statement: &str| {
        let start = source.find(statement).unwrap() + "b := ".len();
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + 1)).unwrap()
    };
    let index_start = source.find("b[1]").unwrap() + "b[".len();
    let index_at =
        dae::DaeProvenance::source(Span::from_offsets(source_id, index_start, index_start + 1))
            .unwrap();
    dae::Dae::construct(source_map, |dae| {
        let reals = dae.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Real, [2]),
                at("function f"),
            )
        })?;
        let signature =
            dae::FunctionSignature::new(VarName::new("f"), [], [reals, reals], at("function f"));
        dae.function(signature, |dae, reservation| {
            let first = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("a"), 0, at("output Real a[2]"))
            })?;
            let second = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("b"), 1, at("output Real b[2]"))
            })?;
            let mut body =
                dae.functions(|functions| functions.begin(reservation, at("function f")))?;
            let first_value = dae.expressions(|expressions| {
                let one = expressions
                    .at(at("1.0"))
                    .literal(dae::DaeLiteral::Real(1.0))?;
                let two = expressions
                    .at(at("2.0"))
                    .literal(dae::DaeLiteral::Real(2.0))?;
                expressions.at(at("{1.0, 2.0}")).array([one, two])
            })?;
            let second_value = dae.expressions(|expressions| {
                let three = expressions
                    .at(at("3.0"))
                    .literal(dae::DaeLiteral::Real(3.0))?;
                let four = expressions
                    .at(at("4.0"))
                    .literal(dae::DaeLiteral::Real(4.0))?;
                expressions.at(at("{3.0, 4.0}")).array([three, four])
            })?;
            dae.functions(|functions| {
                functions.assign(&mut body, first, first_value, at("a := {1.0, 2.0}"))?;
                functions.assign(&mut body, second, second_value, at("b := {3.0, 4.0}"))
            })?;
            let stale_base =
                dae.functions(|functions| functions.read(&body, second, rhs_at("b := b")))?;
            dae.functions(|functions| {
                functions.assign(&mut body, second, stale_base, at("b := b"))
            })?;
            let different_base =
                dae.functions(|functions| functions.read(&body, first, rhs_at("b := a")))?;
            dae.functions(|functions| {
                functions.assign(&mut body, second, different_base, at("b := a"))
            })?;
            let base = if stale_same_target {
                stale_base
            } else {
                different_base
            };
            let update = dae.expressions(|expressions| {
                let index = expressions
                    .at(index_at)
                    .literal(dae::DaeLiteral::Integer(1))?;
                let value = expressions
                    .at(at("5.0"))
                    .literal(dae::DaeLiteral::Real(5.0))?;
                expressions.at(at("b[1] := 5.0")).array_update(
                    base,
                    value,
                    [dae::Subscript::Index {
                        expression: index,
                        provenance: index_at,
                    }],
                )
            })?;
            dae.functions(|functions| {
                functions.assign(&mut body, second, update, at("b[1] := 5.0"))?;
                functions.define(body, at("function f"))
            })
        })?;
        Ok(())
    })
}

#[test]
fn checked_dae_rejects_record_coordinate_before_codegen() {
    let source = "record Pair Real left; Real right; end Pair; parameter Pair p = Pair(1.0, 2.0);";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("record_variable.mo", source);
    let at = |snippet: &str| {
        let start = source.find(snippet).expect("fixture snippet exists");
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    };
    let error = dae::Dae::construct(source_map, |dae| {
        let real = dae.types(|types| {
            types.derived(
                dae::ValueType::scalar(dae::ScalarType::Real),
                at("Real left"),
            )
        })?;
        let pair = dae.types(|types| {
            types.record(
                VarName::new("Pair"),
                [(VarName::new("left"), real), (VarName::new("right"), real)],
                at("record Pair"),
            )
        })?;
        let binding = dae.expressions(|expressions| {
            let one = expressions
                .at(at("1.0"))
                .literal(dae::DaeLiteral::Real(1.0))?;
            let two = expressions
                .at(at("2.0"))
                .literal(dae::DaeLiteral::Real(2.0))?;
            expressions
                .at(at("Pair(1.0, 2.0)"))
                .record(pair, [one, two])
        })?;
        dae.variables(|variables| {
            variables.parameter(
                VarName::new("p"),
                pair,
                at("parameter Pair p"),
                dae::VariableAttributes {
                    binding: Some(binding),
                    ..dae::VariableAttributes::default()
                },
            )
        })?;
        Ok(())
    })
    .expect_err("record aggregates cannot masquerade as parameter coordinates");

    assert!(matches!(
        error,
        dae::DaeConstructionError::InvalidVariableType {
            name,
            role: dae::VariableRole::Parameter,
            found: dae::ScalarType::Record,
            span,
        } if name.as_str() == "p" && span == at("parameter Pair p").span()
    ));
}

#[test]
fn dae_modelica_target_renders_checked_function_values_and_statements() {
    let source = "function f input Real u; output Real y; protected Real z; algorithm z := u + 1.0; y := z; end f;";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("f.mo", source);
    let at = |snippet: &str, occurrence: usize| {
        let start = source
            .match_indices(snippet)
            .nth(occurrence)
            .map(|(start, _)| start)
            .unwrap();
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .unwrap()
    };
    let dae = dae::Dae::construct(source_map, |dae| {
        let real = dae.types(|types| {
            types.derived(
                dae::ValueType::scalar(dae::ScalarType::Real),
                at("function f", 0),
            )
        })?;
        let signature =
            dae::FunctionSignature::new(VarName::new("f"), [real], [real], at("function f", 0));
        dae.function(signature, |dae, reservation| {
            let parameter = dae.functions(|functions| {
                functions.parameter(&reservation, VarName::new("u"), 0, at("input Real u", 0))
            })?;
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("y"), 0, at("output Real y", 0))
            })?;
            let local = dae.functions(|functions| {
                functions.local(&reservation, VarName::new("z"), real, at("Real z", 0))
            })?;
            let parameter = dae.expressions(|expressions| {
                expressions.at(at("u", 1)).function_parameter(parameter)
            })?;
            let one = dae.expressions(|expressions| {
                expressions
                    .at(at("1.0", 0))
                    .literal(dae::DaeLiteral::Real(1.0))
            })?;
            let local_definition = dae.expressions(|expressions| {
                expressions
                    .at(at("u + 1.0", 0))
                    .binary(dae::BinaryOperator::Add, parameter, one)
            })?;
            let mut body =
                dae.functions(|functions| functions.begin(reservation, at("function f", 0)))?;
            dae.functions(|functions| {
                functions.assign(&mut body, local, local_definition, at("z := u + 1.0", 0))
            })?;
            let local_use = dae.functions(|functions| functions.read(&body, local, at("z", 2)))?;
            dae.functions(|functions| {
                functions.assign(&mut body, output, local_use, at("y := z", 0))
            })?;
            dae.functions(|functions| functions.define(body, at("function f", 0)))
        })?;
        Ok(())
    })
    .unwrap();
    let template =
        crate::templates::builtin_template_source("dae-modelica", "dae_modelica.mo.jinja").unwrap();
    let rendered = render_template_with_name(&dae, template, "M").unwrap();

    assert!(rendered.contains("function f"));
    assert!(rendered.contains("input Real u;"));
    assert!(rendered.contains("output Real y;"));
    assert!(rendered.contains("Real z;"));
    assert!(rendered.contains("z := (u + 1.0);"));
    assert!(rendered.contains("y := z;"));
}

#[test]
fn dae_template_preserves_distinct_definitions_with_one_rhs() {
    let source =
        "function f output Real y; protected Real z; algorithm z := 1; z := 1; y := z; end f;";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("same_rhs.mo", source);
    let at = |snippet: &str, occurrence: usize| {
        let start = source
            .match_indices(snippet)
            .nth(occurrence)
            .map(|(start, _)| start)
            .expect("fixture snippet occurrence exists");
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    };
    let dae = dae::Dae::construct(source_map, |dae| {
        let real = dae.types(|types| {
            types.derived(
                dae::ValueType::scalar(dae::ScalarType::Real),
                at("function f", 0),
            )
        })?;
        let signature =
            dae::FunctionSignature::new(VarName::new("f"), [], [real], at("function f", 0));
        dae.function(signature, |dae, reservation| {
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("y"), 0, at("output Real y", 0))
            })?;
            let local = dae.functions(|functions| {
                functions.local(&reservation, VarName::new("z"), real, at("Real z", 0))
            })?;
            let rhs = dae.expressions(|expressions| {
                expressions
                    .at(at("1", 0))
                    .literal(dae::DaeLiteral::Real(1.0))
            })?;
            let mut body =
                dae.functions(|functions| functions.begin(reservation, at("function f", 0)))?;
            dae.functions(|functions| {
                functions.assign(&mut body, local, rhs, at("z := 1", 0))?;
                functions.assign(&mut body, local, rhs, at("z := 1", 1))
            })?;
            let local_use = dae.functions(|functions| functions.read(&body, local, at("z", 3)))?;
            dae.functions(|functions| {
                functions.assign(&mut body, output, local_use, at("y := z", 0))?;
                functions.define(body, at("function f", 0))
            })
        })
        .map(|_| ())
    })
    .expect("same-RHS checked function constructs");

    let projected = dae_template_json(&dae).expect("same-RHS DAE projects");
    let function = &projected["functions"][0];
    let definitions = function["definitions"]
        .as_array()
        .expect("canonical definition table is an array");
    assert_eq!(definitions.len(), 3);
    assert_eq!(definitions[0]["ordinal"], 0);
    assert_eq!(definitions[1]["ordinal"], 1);
    assert_eq!(definitions[0]["target"], definitions[1]["target"]);
    assert_eq!(definitions[0]["rhs"], definitions[1]["rhs"]);
    assert!(definitions[0]["previous_target_definition"].is_null());
    assert_eq!(definitions[1]["previous_target_definition"], 0);
    assert_ne!(definitions[0]["ordinal"], definitions[1]["ordinal"]);
    assert_ne!(definitions[0]["provenance"], definitions[1]["provenance"]);
    assert_eq!(function["statements"][0]["definition"], 0);
    assert_eq!(function["statements"][1]["definition"], 1);
    assert!(function["statements"][0].get("target").is_none());
    assert!(function["statements"][0].get("value").is_none());
    assert_eq!(function["results"][0], 2);

    let function_use = projected["expressions"]
        .as_array()
        .expect("expression projection is an array")
        .iter()
        .find(|expression| expression["operation"]["kind"] == "function_value")
        .expect("output RHS retains its function-value occurrence");
    assert_eq!(function_use["operation"]["definition"], 1);
}

const FOLD_SOURCE: &str =
    "function f output Real x; algorithm x := 0; for k in 1:2 loop x := x + k; end for; end f;";

#[derive(Clone, Copy)]
struct FoldSource {
    id: rumoca_core::SourceId,
}

impl FoldSource {
    fn attach() -> (Self, SourceMap) {
        let mut source_map = SourceMap::new();
        let id = source_map.add("fold.mo", FOLD_SOURCE);
        (Self { id }, source_map)
    }

    fn at(self, snippet: &str, occurrence: usize) -> dae::DaeProvenance {
        let start = FOLD_SOURCE
            .match_indices(snippet)
            .nth(occurrence)
            .map(|(start, _)| start)
            .expect("fixture snippet occurrence exists");
        dae::DaeProvenance::source(Span::from_offsets(self.id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    }

    fn generated_fold(self) -> dae::DaeProvenance {
        dae::DaeProvenance::generated(
            dae::DaeGeneration::FunctionLoopLowering,
            self.at("for k in 1:2 loop", 0).span(),
        )
        .expect("generated fold provenance has an exact owner")
    }
}

fn checked_fold_fixture() -> (dae::Dae, FoldSource) {
    let (source, source_map) = FoldSource::attach();
    let at = |snippet: &str, occurrence: usize| source.at(snippet, occurrence);
    let dae = dae::Dae::construct(source_map, |dae| {
        let real = dae.types(|types| {
            types.derived(
                dae::ValueType::scalar(dae::ScalarType::Real),
                at("function f", 0),
            )
        })?;
        let signature =
            dae::FunctionSignature::new(VarName::new("f"), [], [real], at("function f", 0));
        dae.function(signature, |dae, reservation| {
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("x"), 0, at("output Real x", 0))
            })?;
            let mut body =
                dae.functions(|functions| functions.begin(reservation, at("function f", 0)))?;
            let zero = dae.expressions(|expressions| {
                expressions
                    .at(at("0", 0))
                    .literal(dae::DaeLiteral::Real(0.0))
            })?;
            dae.functions(|functions| functions.assign(&mut body, output, zero, at("x := 0", 0)))?;
            let domain = dae.domains(|domains| {
                domains.structured(
                    rumoca_core::StructuredIndexDomain {
                        binders: vec![rumoca_core::StructuredIndexBinder {
                            provenance: rumoca_core::IndexBinderProvenance::Generated,
                            id: 0,
                            display_name: "k".to_owned(),
                            lower: 1,
                            upper: 2,
                            step: 1,
                        }],
                    },
                    at("for k in 1:2 loop", 0),
                )
            })?;
            let binder = dae.domains(|domains| domains.binder(domain, 0, at("k", 1)))?;
            let mut loop_body = dae.functions(|functions| {
                functions.begin_loop(body, domain, [output], at("for k in 1:2 loop", 0))
            })?;
            let current =
                dae.functions(|functions| functions.read(loop_body.body(), output, at("x", 3)))?;
            let index = dae.expressions(|expressions| expressions.at(at("k", 1)).binder(binder))?;
            let update = dae.expressions(|expressions| {
                expressions
                    .at(at("x + k", 0))
                    .binary(dae::BinaryOperator::Add, current, index)
            })?;
            dae.functions(|functions| {
                functions.assign_loop(&mut loop_body, output, update, at("x := x + k", 0))
            })?;
            let body = dae.functions(|functions| {
                functions.finish_loop(loop_body, at("for k in 1:2 loop", 0))
            })?;
            dae.functions(|functions| functions.define(body, at("function f", 0)))
        })
        .map(|_| ())
    })
    .expect("checked fold fixture constructs");
    (dae, source)
}

fn assert_fold_definition_links(function: &serde_json::Value, source: FoldSource) {
    let generated = source.generated_fold();
    let at = |snippet: &str, occurrence: usize| source.at(snippet, occurrence);

    assert_eq!(function["folds"][0]["ordinal"], 0);
    assert_eq!(function["folds"][0]["targets"], serde_json::json!([0]));
    assert_eq!(
        function["folds"][0]["parameter_definitions"],
        serde_json::json!([1])
    );
    assert_eq!(
        function["folds"][0]["initial_definitions"],
        serde_json::json!([0])
    );
    assert_eq!(
        function["folds"][0]["update_definitions"],
        serde_json::json!([2])
    );
    assert_eq!(
        function["folds"][0]["output_definitions"],
        serde_json::json!([3])
    );
    assert_eq!(function["statements"][1]["kind"], "for");
    assert_eq!(function["statements"][1]["fold"], 0);
    assert_eq!(function["statements"][1]["statements"][0]["definition"], 2);
    assert_eq!(function["results"], serde_json::json!([3]));

    let definitions = function["definitions"]
        .as_array()
        .expect("definition projection is an array");
    let expected = [
        (0, 0, at("x := 0", 0)),
        (0, 1, generated),
        (0, 4, at("x := x + k", 0)),
        (0, 5, generated),
    ];
    for (definition, (target, rhs, provenance)) in definitions.iter().zip(expected) {
        assert_eq!(definition["target"], target);
        assert_eq!(definition["rhs"], rhs);
        assert_eq!(
            definition["provenance"],
            serde_json::to_value(provenance).unwrap()
        );
    }
    assert!(definitions[0]["previous_target_definition"].is_null());
    assert_eq!(definitions[1]["previous_target_definition"], 0);
    assert_eq!(definitions[2]["previous_target_definition"], 1);
    assert_eq!(definitions[3]["previous_target_definition"], 0);
    assert_eq!(
        function["folds"][0]["provenance"],
        serde_json::to_value(at("for k in 1:2 loop", 0)).unwrap()
    );
}

fn assert_fold_expression_links(projected: &serde_json::Value, generated: dae::DaeProvenance) {
    let expressions = projected["expressions"]
        .as_array()
        .expect("expression projection is an array");
    assert_eq!(
        expressions[1]["operation"],
        serde_json::json!({
            "kind": "function_fold_parameter",
            "function": 0,
            "fold": 0,
            "carried": 0,
            "definition": 1,
        })
    );
    assert_eq!(
        expressions[5]["operation"],
        serde_json::json!({
            "kind": "function_fold_output",
            "function": 0,
            "fold": 0,
            "carried": 0,
            "definition": 3,
        })
    );
    assert_eq!(
        expressions[1]["provenance"],
        serde_json::to_value(generated).unwrap()
    );
    assert_eq!(
        expressions[5]["provenance"],
        serde_json::to_value(generated).unwrap()
    );
}

#[test]
fn dae_template_projects_function_folds_by_definition_identity() {
    let (dae, source) = checked_fold_fixture();
    let projected = dae_template_json(&dae).expect("checked fold projects");
    let function = &projected["functions"][0];

    assert_fold_definition_links(function, source);
    assert_fold_expression_links(&projected, source.generated_fold());
}

#[test]
fn symbolic_ode_targets_use_checked_declarations_and_solve_programs() {
    let dae = empty_checked_dae();
    let problem = solve::SolveProblem::default();
    let artifacts = solve::SolveArtifacts::default();

    for (target, template_name, marker) in [
        ("casadi-ode", "casadi_ode.py.jinja", "import casadi as ca"),
        ("jax-ode", "jax_ode.py.jinja", "import jax"),
    ] {
        let template = crate::templates::builtin_template_source(target, template_name)
            .expect("checked Solve template exists");
        let rendered = SolveTemplateRenderer::new_with_dae(&problem, &artifacts, &dae)
            .expect("checked Solve context constructs")
            .render(template)
            .expect("checked Solve target renders");

        assert!(rendered.contains(marker));
        assert!(rendered.contains("PARAM_NAMES = []"));
        assert!(!template.contains("dae.p"));
    }
}

#[test]
fn dae_template_projects_clock_transfer_by_exact_conversion_and_clock_identity() {
    let source = "discrete Real u; discrete Real y; y = shiftSample(u, 2);";
    let mut source_map = SourceMap::new();
    let source_id = source_map.add("clock_transfer.mo", source);
    let at = |snippet: &str| {
        let start = source.find(snippet).expect("fixture snippet exists");
        dae::DaeProvenance::source(Span::from_offsets(source_id, start, start + snippet.len()))
            .expect("fixture provenance is exact")
    };
    let transfer_at = at("shiftSample(u, 2)");
    let dae = dae::Dae::construct(source_map, |dae| {
        let real = dae.types(|types| {
            types.intern(
                TypeId::new(0),
                dae::ValueType::scalar(dae::ScalarType::Real),
                at("discrete Real u"),
            )
        })?;
        let (u, y) = dae.variables(|variables| {
            Ok((
                variables.discrete_real(
                    VarName::new("u"),
                    real,
                    at("discrete Real u"),
                    dae::VariableAttributes::default(),
                )?,
                variables.discrete_real(
                    VarName::new("y"),
                    real,
                    at("discrete Real y"),
                    dae::VariableAttributes::default(),
                )?,
            ))
        })?;
        let condition = dae.conditions(|conditions| conditions.reserve(transfer_at))?;
        let tick = dae.expressions(|expressions| {
            expressions
                .at(transfer_at)
                .literal(dae::DaeLiteral::Boolean(true))
        })?;
        dae.conditions(|conditions| {
            conditions.define(condition, dae::ConditionInput::Discrete(tick), transfer_at)
        })?;
        let (base, shifted) = dae.clocks(|clocks| {
            let base = clocks.triggered(condition, transfer_at)?;
            let shifted = clocks.shifted(base, 2, condition, transfer_at)?;
            clocks.own_discrete_real(base, u, at("discrete Real u"))?;
            clocks.own_discrete_real(shifted, y, at("discrete Real y"))?;
            Ok((base, shifted))
        })?;
        dae.expressions(|expressions| {
            let value = expressions
                .at(transfer_at)
                .coordinate(dae::CoordinateInput::DiscreteReal(u))?;
            expressions.at(transfer_at).clock_transfer(
                dae::ClockTransferKind::ShiftSample {
                    counter: 2,
                    resolution: 1,
                },
                value,
                base,
                shifted,
            )
        })?;
        Ok(())
    })
    .expect("a whole-tick shift of an event clock constructs");

    let projected = dae_template_json(&dae).expect("checked DAE projects");
    let expressions = projected["expressions"]
        .as_array()
        .expect("expressions are dense");
    let transfer = expressions
        .iter()
        .find(|expression| expression["operation"]["kind"] == "clock_transfer")
        .expect("the clock transfer is projected");
    let operation = &transfer["operation"];
    assert_eq!(
        operation["conversion"],
        serde_json::json!({ "shift_sample": { "counter": 2, "resolution": 1 } })
    );
    assert_eq!(operation["source_clock"], 0);
    assert_eq!(operation["target_clock"], 1);
    let source = operation["source"].as_u64().expect("source is an index") as usize;
    assert_eq!(expressions[source]["operation"]["kind"], "coordinate");
    assert_eq!(
        transfer["provenance"],
        serde_json::to_value(transfer_at).expect("provenance serializes")
    );
}
