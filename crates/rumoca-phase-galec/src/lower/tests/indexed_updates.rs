use rumoca_core::{SourceMap, Span, VarName};

use crate::lower::*;

fn indexed_real_update<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    base: dae::ExprId<'dae>,
    index: i64,
    provenance: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let (subscript, value) = dae.expressions(|expressions| {
        Ok((
            expressions
                .at(provenance)
                .literal(dae::DaeLiteral::Integer(index))?,
            expressions
                .at(provenance)
                .literal(dae::DaeLiteral::Real(index as f64))?,
        ))
    })?;
    dae.expressions(|expressions| {
        expressions.at(provenance).array_update(
            base,
            value,
            [dae::Subscript::Index {
                expression: subscript,
                provenance,
            }],
        )
    })
}

fn real_literal<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    value: f64,
    provenance: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    dae.expressions(|expressions| {
        expressions
            .at(provenance)
            .literal(dae::DaeLiteral::Real(value))
    })
}

fn integer_literal<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    value: i64,
    provenance: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    dae.expressions(|expressions| {
        expressions
            .at(provenance)
            .literal(dae::DaeLiteral::Integer(value))
    })
}

fn assign_function_value<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    body: &mut dae::FunctionBody<'dae>,
    output: dae::FunctionValueId<'dae>,
    value: dae::ExprId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    dae.functions(|functions| functions.assign(body, output, value, provenance))
}

fn read_function_value<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    body: &dae::FunctionBody<'dae>,
    output: dae::FunctionValueId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    dae.functions(|functions| functions.read(body, output, provenance))
}

fn define_array_update_function<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    name: &'static str,
    vector: dae::ValueTypeId<'dae>,
    provenance: dae::DaeProvenance,
    nested_updates: bool,
) -> Result<(), dae::DaeConstructionError> {
    let _ = dae.function(
        dae::FunctionSignature::new(VarName::new(name), [], [vector], provenance),
        |dae, reservation| {
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("q"), 0, provenance)
            })?;
            let mut body = dae.functions(|functions| functions.begin(reservation, provenance))?;
            let zero = dae.expressions(|expressions| {
                expressions
                    .at(provenance)
                    .literal(dae::DaeLiteral::Real(0.0))
            })?;
            let zeros = dae.expressions(|expressions| {
                expressions.at(provenance).array([zero, zero, zero, zero])
            })?;
            assign_function_value(dae, &mut body, output, zeros, provenance)?;

            let mut update = read_function_value(dae, &body, output, provenance)?;
            for index in 1..=4 {
                update = indexed_real_update(dae, update, index, provenance)?;
                if !nested_updates {
                    assign_function_value(dae, &mut body, output, update, provenance)?;
                    update = read_function_value(dae, &body, output, provenance)?;
                }
            }
            if nested_updates {
                assign_function_value(dae, &mut body, output, update, provenance)?;
            }
            dae.functions(|functions| functions.define(body, provenance))
        },
    )?;
    Ok(())
}

fn define_fresh_array_update_function<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    let _ = dae.function(
        dae::FunctionSignature::new(VarName::new("fresh"), [], [vector], provenance),
        |dae, reservation| {
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("q"), 0, provenance)
            })?;
            let mut body = dae.functions(|functions| functions.begin(reservation, provenance))?;
            let values = dae.expressions(|expressions| {
                [30.0, 40.0, 50.0, 60.0]
                    .into_iter()
                    .map(|value| {
                        expressions
                            .at(provenance)
                            .literal(dae::DaeLiteral::Real(value))
                    })
                    .collect::<Result<Vec<_>, _>>()
            })?;
            let base = dae.expressions(|expressions| expressions.at(provenance).array(values))?;
            let update = indexed_real_update(dae, base, 1, provenance)?;
            assign_function_value(dae, &mut body, output, update, provenance)?;
            dae.functions(|functions| functions.define(body, provenance))
        },
    )?;
    Ok(())
}

fn define_reaching_definition_update_function<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    let _ = dae.function(
        dae::FunctionSignature::new(VarName::new("dependent"), [], [vector], provenance),
        |dae, reservation| {
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("q"), 0, provenance)
            })?;
            let mut body = dae.functions(|functions| functions.begin(reservation, provenance))?;
            let values = dae.expressions(|expressions| {
                [30.0, 40.0, 50.0, 60.0]
                    .into_iter()
                    .map(|value| {
                        expressions
                            .at(provenance)
                            .literal(dae::DaeLiteral::Real(value))
                    })
                    .collect::<Result<Vec<_>, _>>()
            })?;
            let initial =
                dae.expressions(|expressions| expressions.at(provenance).array(values))?;
            assign_function_value(dae, &mut body, output, initial, provenance)?;
            let base = read_function_value(dae, &body, output, provenance)?;
            let first = indexed_real_update(dae, base, 1, provenance)?;
            let one = dae.expressions(|expressions| {
                expressions
                    .at(provenance)
                    .literal(dae::DaeLiteral::Integer(1))
            })?;
            let prior_first = dae.expressions(|expressions| {
                expressions.at(provenance).index(
                    base,
                    [dae::Subscript::Index {
                        expression: one,
                        provenance,
                    }],
                )
            })?;
            let second = indexed_update_with_value(dae, first, prior_first, 2, provenance)?;
            assign_function_value(dae, &mut body, output, second, provenance)?;
            dae.functions(|functions| functions.define(body, provenance))
        },
    )?;
    Ok(())
}

fn define_conditional_array_update_function<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    predicate: dae::FunctionId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    let _ = dae.function(
        dae::FunctionSignature::new(VarName::new("conditional"), [], [vector], provenance),
        |dae, reservation| {
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("q"), 0, provenance)
            })?;
            let mut body = dae.functions(|functions| functions.begin(reservation, provenance))?;
            let zero = dae.expressions(|expressions| {
                expressions
                    .at(provenance)
                    .literal(dae::DaeLiteral::Real(0.0))
            })?;
            let zeros = dae.expressions(|expressions| {
                expressions.at(provenance).array([zero, zero, zero, zero])
            })?;
            assign_function_value(dae, &mut body, output, zeros, provenance)?;
            let base = read_function_value(dae, &body, output, provenance)?;
            let first = indexed_real_update(dae, base, 1, provenance)?;
            let condition =
                dae.expressions(|expressions| expressions.at(provenance).call(predicate, 0, []))?;
            let conditional = dae.expressions(|expressions| {
                expressions
                    .at(provenance)
                    .conditional([(condition, first)], base)
            })?;
            let second = indexed_real_update(dae, conditional, 2, provenance)?;
            assign_function_value(dae, &mut body, output, second, provenance)?;
            dae.functions(|functions| functions.define(body, provenance))
        },
    )?;
    Ok(())
}

fn define_true_predicate<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    boolean: dae::ValueTypeId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    let (predicate, ()) = dae.function(
        dae::FunctionSignature::new(VarName::new("predicate"), [], [boolean], provenance),
        |dae, reservation| {
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("value"), 0, provenance)
            })?;
            let mut body = dae.functions(|functions| functions.begin(reservation, provenance))?;
            let value = dae.expressions(|expressions| {
                expressions
                    .at(provenance)
                    .literal(dae::DaeLiteral::Boolean(true))
            })?;
            assign_function_value(dae, &mut body, output, value, provenance)?;
            dae.functions(|functions| functions.define(body, provenance))
        },
    )?;
    Ok(predicate)
}

fn define_identity_function<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    real: dae::ValueTypeId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    let (function, ()) = dae.function(
        dae::FunctionSignature::new(VarName::new("identity"), [real], [real], provenance),
        |dae, reservation| {
            let input = dae.functions(|functions| {
                functions.parameter(&reservation, VarName::new("u"), 0, provenance)
            })?;
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("y"), 0, provenance)
            })?;
            let mut body = dae.functions(|functions| functions.begin(reservation, provenance))?;
            let value = dae
                .expressions(|expressions| expressions.at(provenance).function_parameter(input))?;
            assign_function_value(dae, &mut body, output, value, provenance)?;
            dae.functions(|functions| functions.define(body, provenance))
        },
    )?;
    Ok(function)
}

fn indexed_update_with_value<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    base: dae::ExprId<'dae>,
    value: dae::ExprId<'dae>,
    index: i64,
    provenance: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let subscript = dae.expressions(|expressions| {
        expressions
            .at(provenance)
            .literal(dae::DaeLiteral::Integer(index))
    })?;
    dae.expressions(|expressions| {
        expressions.at(provenance).array_update(
            base,
            value,
            [dae::Subscript::Index {
                expression: subscript,
                provenance,
            }],
        )
    })
}

fn collect_indexed_q_assignments(
    statements: &[gast::Spanned<gast::Statement>],
    indices: &mut Vec<i64>,
) {
    for statement in statements {
        match &statement.node {
            gast::Statement::Assignment {
                target: gast::Reference::Local(target),
                ..
            } => {
                if let ("q", [gast::Expression::Integer(index)]) =
                    (target.name.lexeme(), target.subscripts.as_slice())
                {
                    indices.push(*index);
                }
            }
            gast::Statement::If(value) => {
                for branch in &value.branches {
                    collect_indexed_q_assignments(&branch.body, indices);
                }
                if let Some(else_body) = &value.else_body {
                    collect_indexed_q_assignments(else_body, indices);
                }
            }
            _ => {}
        }
    }
}

fn indexed_q_assignments(statements: &[gast::Spanned<gast::Statement>]) -> Vec<i64> {
    let mut indices = Vec::new();
    collect_indexed_q_assignments(statements, &mut indices);
    indices
}

/// The one whole-target loop a diverted chain lowers to: `for i in 1:extent`
/// writing `q[i]` as its last body statement.
///
/// The write is checked at the END of the body rather than as the whole body,
/// because a diverted chain may have to materialize per-element work — a
/// guarded call, a nested selection — ahead of the write it feeds.
fn is_whole_target_loop(statement: Option<&gast::Spanned<gast::Statement>>, extent: i64) -> bool {
    let Some(gast::Spanned {
        node: gast::Statement::For(loop_),
        ..
    }) = statement
    else {
        return false;
    };
    matches!(loop_.stop, gast::Expression::Integer(stop) if stop == extent)
        && matches!(
            loop_.body.last().map(|statement| &statement.node),
            Some(gast::Statement::Assignment {
                target: gast::Reference::Local(target),
                ..
            }) if target.name.lexeme() == "q"
        )
}

/// The four update-chain shapes whose lowering is settled, checked through the
/// element writes each one leaves behind.
///
/// A chain of `ArrayUpdate` nodes is peeled whole and replayed as an in-place
/// element sequence only when the root it peels down to is the target's own
/// value or a generated aggregate seed; any other root is a real whole-value
/// assignment that the element writes cannot stand in for, so the chain is
/// diverted to the aggregate path and lowers as one loop over the whole target.
///
/// * `nested` — four writes stacked into ONE definition. Every one must
///   survive; replaying only the outermost is the erasure the chain-peel fix
///   removed.
/// * `sequential` — the same four writes as four definitions. Same result, so
///   the peel does not depend on how the definitions are cut.
/// * `conditional` — a write stacked on a conditional's join value. The join
///   is neither the target's value nor a seed, so the chain diverts: no
///   in-place writes, one whole-target loop.
/// * `fresh` — a write stacked on a fresh array literal. Emitting the write
///   alone would drop the literal, so this diverts too.
#[test]
fn function_array_updates_preserve_nested_writes_without_replaying_prior_definitions() {
    let mut sources = SourceMap::new();
    let source = sources.add("nested-array-updates.mo", "nested and sequential updates");
    let provenance = dae::DaeProvenance::source(Span::from_offsets(source, 0, 29)).unwrap();
    let model = dae::Dae::construct(sources, |dae| {
        let vector = dae.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Real, [4]),
                provenance,
            )
        })?;
        let boolean = dae.types(|types| {
            types.derived(dae::ValueType::scalar(dae::ScalarType::Boolean), provenance)
        })?;
        define_array_update_function(dae, "nested", vector, provenance, true)?;
        define_array_update_function(dae, "sequential", vector, provenance, false)?;
        let predicate = define_true_predicate(dae, boolean, provenance)?;
        define_conditional_array_update_function(dae, vector, predicate, provenance)?;
        define_fresh_array_update_function(dae, vector, provenance)?;
        define_reaching_definition_update_function(dae, vector, provenance)
    })
    .unwrap();

    model.inspect(|view| {
        // Function 2 is the `predicate` helper and function 5 is the
        // reaching-definition shape, which has its own test below.
        for function_index in [0, 1, 3, 4] {
            let function = view
                .function(view.function_id(function_index).unwrap())
                .unwrap();
            let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
            let lowered = user_functions::lower_reachable(
                view,
                &definitions,
                HashSet::from([function.id().index()]),
                EmissionFacts::structured(),
            )
            .unwrap();
            let name = function.name().as_str();
            let diverted = name == "conditional" || name == "fresh";
            let expected: &[i64] = if diverted { &[] } else { &[1, 2, 3, 4] };
            let function_statements = &lowered
                .iter()
                .find(|lowered| lowered.name.lexeme() == name)
                .unwrap()
                .statements;
            assert_eq!(
                indexed_q_assignments(function_statements),
                expected,
                "{name}"
            );
            if diverted {
                assert!(
                    is_whole_target_loop(function_statements.last(), 4),
                    "`{name}` peels down to a root the element writes may not \
                     stand in for, so it must lower as one complete \
                     four-element loop that materializes root and writes \
                     together"
                );
            }
        }
    });
}

/// A write whose VALUE reads the chain's root aggregate must not be replayed
/// against storage an earlier write of the same chain has already changed.
///
/// `dependent` builds `q := {30, 40, 50, 60}` and then, in ONE definition,
/// `q[1] := 1.0` followed by `q[2] := <the root's element 1>`. The root is the
/// target's own value, so the root guard alone admits an in-place replay — and
/// the `q[2] := q[1]` that replay emits reads 1.0, where the DAE value it came
/// from names the root's element 1, which is 30.0.
///
/// Proving the ROOT is a value the element sequence may run against is not the
/// same as proving no write VALUE reads that root where storage no longer holds
/// it. The second question is now asked too: element 1 is written before it is
/// read, so the chain is handed to the aggregate path, which materializes the
/// root separately from the updates and lowers as one whole-target loop.
///
/// The shape is not reachable from Modelica as far as probing has established —
/// the natural spelling (`t := y[1]; y[1] := u; y[2] := t;`) keeps `t` as its
/// own function local, so the value read is the local and not the aggregate.
/// It is asserted here as correctness rather than as a recorded gap because the
/// divert path it now takes is executed and proven, so the assertion says what
/// the lowering must do and not merely what it happens to do.
#[test]
fn a_write_reading_the_chain_root_diverts_instead_of_replaying_in_place() {
    let mut sources = SourceMap::new();
    let source = sources.add("reaching-definition-update.mo", "root-reading update");
    let provenance = dae::DaeProvenance::source(Span::from_offsets(source, 0, 19)).unwrap();
    let model = dae::Dae::construct(sources, |dae| {
        let vector = dae.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Real, [4]),
                provenance,
            )
        })?;
        define_reaching_definition_update_function(dae, vector, provenance)
    })
    .unwrap();

    model.inspect(|view| {
        let function = view.function(view.function_id(0).unwrap()).unwrap();
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        let lowered = user_functions::lower_reachable(
            view,
            &definitions,
            HashSet::from([function.id().index()]),
            EmissionFacts::structured(),
        )
        .unwrap();
        let statements = &lowered
            .iter()
            .find(|lowered| lowered.name.lexeme() == "dependent")
            .unwrap()
            .statements;
        assert_eq!(
            indexed_q_assignments(statements),
            [] as [i64; 0],
            "the second write reads element 1 after the first write stored it, \
             so no part of the chain may replay in place:\n{statements:#?}"
        );
        assert!(
            is_whole_target_loop(statements.last(), 4),
            "the diverted chain materializes root and updates together, as one \
             complete four-element loop:\n{statements:#?}"
        );
    });
}

/// Count the materialized calls a statement tree reaches without passing
/// through a conditional branch. A loop does not guard anything, so it is
/// walked at the same guard depth as its enclosing body.
fn count_calls(statements: &[gast::Spanned<gast::Statement>], guarded: bool, want: bool) -> usize {
    statements
        .iter()
        .map(|statement| match &statement.node {
            gast::Statement::MultiAssignment { .. } => usize::from(guarded == want),
            gast::Statement::For(loop_statement) => {
                count_calls(&loop_statement.body, guarded, want)
            }
            gast::Statement::If(conditional) => {
                conditional
                    .branches
                    .iter()
                    .map(|branch| count_calls(&branch.body, true, want))
                    .sum::<usize>()
                    + conditional
                        .else_body
                        .as_ref()
                        .map_or(0, |body| count_calls(body, true, want))
            }
            _ => 0,
        })
        .sum()
}

fn unguarded_calls(statements: &[gast::Spanned<gast::Statement>]) -> usize {
    count_calls(statements, false, false)
}

fn guarded_calls(statements: &[gast::Spanned<gast::Statement>]) -> usize {
    count_calls(statements, false, true)
}

/// Project one element out of `call` at the already-lowered `expression` ordinal.
fn index_element<'dae>(
    expressions: &mut dae::Expressions<'_, 'dae>,
    call: dae::ExprId<'dae>,
    expression: dae::ExprId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    expressions.at(provenance).index(
        call,
        [dae::Subscript::Index {
            expression,
            provenance,
        }],
    )
}

/// One vector-valued call feeding three scalar projections, used to check the
/// call is materialized once rather than per projection.
fn aggregate_call_fixture() -> dae::Dae {
    let mut sources = SourceMap::new();
    let source = sources.add(
        "aggregate-call.mo",
        "one vector call feeds three projections",
    );
    let provenance = dae::DaeProvenance::source(Span::from_offsets(source, 0, 38)).unwrap();
    dae::Dae::construct(sources, |dae| {
        let (vector3, vector5) = dae.types(|types| {
            Ok((
                types.derived(
                    dae::ValueType::array(dae::ScalarType::Real, [3]),
                    provenance,
                )?,
                types.derived(
                    dae::ValueType::array(dae::ScalarType::Real, [5]),
                    provenance,
                )?,
            ))
        })?;
        let (producer, ()) = dae.function(
            dae::FunctionSignature::new(VarName::new("producer"), [], [vector3], provenance),
            |dae, reservation| {
                let output = dae.functions(|functions| {
                    functions.output(&reservation, VarName::new("value"), 0, provenance)
                })?;
                let mut body =
                    dae.functions(|functions| functions.begin(reservation, provenance))?;
                let mut values = Vec::new();
                for value in [1.0, 2.0, 3.0] {
                    values.push(real_literal(dae, value, provenance)?);
                }
                let value =
                    dae.expressions(|expressions| expressions.at(provenance).array(values))?;
                assign_function_value(dae, &mut body, output, value, provenance)?;
                dae.functions(|functions| functions.define(body, provenance))
            },
        )?;
        dae.function(
            dae::FunctionSignature::new(VarName::new("consumer"), [], [vector5], provenance),
            |dae, reservation| {
                let output = dae.functions(|functions| {
                    functions.output(&reservation, VarName::new("result"), 0, provenance)
                })?;
                let mut body =
                    dae.functions(|functions| functions.begin(reservation, provenance))?;
                let call = dae
                    .expressions(|expressions| expressions.at(provenance).call(producer, 0, []))?;
                let mut ordinals = Vec::new();
                for index in 1..=3 {
                    ordinals.push(integer_literal(dae, index, provenance)?);
                }
                let projected = dae.expressions(|expressions| {
                    ordinals
                        .into_iter()
                        .map(|expression| index_element(expressions, call, expression, provenance))
                        .collect::<Result<Vec<_>, _>>()
                })?;
                let zero = dae.expressions(|expressions| {
                    expressions
                        .at(provenance)
                        .literal(dae::DaeLiteral::Real(0.0))
                })?;
                let result = dae.expressions(|expressions| {
                    expressions.at(provenance).array(
                        [zero, zero]
                            .into_iter()
                            .chain(projected)
                            .collect::<Vec<_>>(),
                    )
                })?;
                assign_function_value(dae, &mut body, output, result, provenance)?;
                dae.functions(|functions| functions.define(body, provenance))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn aggregate_call_is_materialized_once_before_scalar_projection() {
    let model = aggregate_call_fixture();

    model.inspect(|view| {
        let consumer = view.function(view.function_id(1).unwrap()).unwrap();
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        let lowered = user_functions::lower_reachable(
            view,
            &definitions,
            HashSet::from([consumer.id().index()]),
            EmissionFacts::structured(),
        )
        .expect("aggregate projections should lower from one materialized call");
        let statements = &lowered
            .iter()
            .find(|function| function.name.lexeme() == "consumer")
            .unwrap()
            .statements;
        assert_eq!(
            count_calls(statements, false, false),
            1,
            "one eager aggregate call must precede the scalar projection loop: {statements:#?}"
        );
        assert!(matches!(
            statements.first().map(|statement| &statement.node),
            Some(gast::Statement::MultiAssignment { .. })
        ));
    });
}

/// A call materialized under a runtime guard stays under it when the chain
/// that reads it diverts to the aggregate path.
///
/// `guardedUpdate` calls `identity` once and uses that one value both inside a
/// conditional branch and in a write stacked on the join. The chain peels down
/// to the join, which is neither the target's value nor a seed, so it diverts:
/// the whole conditional becomes a per-element selection inside one aggregate
/// loop rather than a statement-level `if`. The call is then materialized
/// inside the selection arms that use it — which is the property that matters,
/// because a materialization hoisted out of its arm would execute on a path
/// the conditional did not select. Note the cost this shape carries: the
/// materialization is per element, so the call is emitted once per arm rather
/// than once for the function.
#[test]
fn a_diverted_conditional_update_keeps_each_materialized_call_inside_its_guard() {
    let mut sources = SourceMap::new();
    let source = sources.add(
        "conditional-update-call.mo",
        "branch-local call and outer update",
    );
    let provenance = dae::DaeProvenance::source(Span::from_offsets(source, 0, 34)).unwrap();
    let model = dae::Dae::construct(sources, |dae| {
        let (real, vector) = dae.types(|types| {
            Ok((
                types.derived(dae::ValueType::scalar(dae::ScalarType::Real), provenance)?,
                types.derived(
                    dae::ValueType::array(dae::ScalarType::Real, [2]),
                    provenance,
                )?,
            ))
        })?;
        let identity = define_identity_function(dae, real, provenance)?;
        let _ = dae.function(
            dae::FunctionSignature::new(VarName::new("guardedUpdate"), [], [vector], provenance),
            |dae, reservation| {
                let output = dae.functions(|functions| {
                    functions.output(&reservation, VarName::new("q"), 0, provenance)
                })?;
                let mut body =
                    dae.functions(|functions| functions.begin(reservation, provenance))?;
                let (zero, argument, condition) = dae.expressions(|expressions| {
                    Ok((
                        expressions
                            .at(provenance)
                            .literal(dae::DaeLiteral::Real(0.0))?,
                        expressions
                            .at(provenance)
                            .literal(dae::DaeLiteral::Real(7.0))?,
                        expressions
                            .at(provenance)
                            .literal(dae::DaeLiteral::Boolean(false))?,
                    ))
                })?;
                let zeros =
                    dae.expressions(|expressions| expressions.at(provenance).array([zero, zero]))?;
                assign_function_value(dae, &mut body, output, zeros, provenance)?;
                let base = read_function_value(dae, &body, output, provenance)?;
                let call = dae.expressions(|expressions| {
                    expressions.at(provenance).call(identity, 0, [argument])
                })?;
                let first = indexed_update_with_value(dae, base, call, 1, provenance)?;
                let conditional = dae.expressions(|expressions| {
                    expressions
                        .at(provenance)
                        .conditional([(condition, first)], base)
                })?;
                let second = indexed_update_with_value(dae, conditional, call, 2, provenance)?;
                assign_function_value(dae, &mut body, output, second, provenance)?;
                dae.functions(|functions| functions.define(body, provenance))
            },
        )?;
        Ok(())
    })
    .unwrap();

    model.inspect(|view| {
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        let lowered = user_functions::lower_reachable(
            view,
            &definitions,
            HashSet::from([1]),
            EmissionFacts::structured(),
        )
        .unwrap();
        let function = lowered
            .iter()
            .find(|function| function.name.lexeme() == "guardedUpdate")
            .unwrap();
        assert!(
            function
                .statements
                .iter()
                .all(|statement| matches!(statement.node, gast::Statement::For(_))),
            "a chain rooted in a conditional join diverts, so the body is the \
             seed loop and the aggregate loop and nothing else:\n{:#?}",
            function.statements
        );
        assert_eq!(
            unguarded_calls(&function.statements),
            0,
            "every materialized call must sit inside the guard that selects \
             it: a call hoisted out of its guard would run on the path the \
             conditional did not take:\n{:#?}",
            function.statements
        );
        assert!(
            guarded_calls(&function.statements) > 0,
            "the guarded call must survive lowering:\n{:#?}",
            function.statements
        );
    });
}

// MLS §10.6.13 and SPEC_0042 T5: projecting an Integer update of a
// Real array must keep the array type, even when a constant index selects
// only the updated value rather than constructing a conditional selection.
#[test]
fn integer_update_keeps_the_real_array_element_type() {
    let mut sources = SourceMap::new();
    let text = "Real q[2] = {0.25, 0.5}; q[1] := 0;";
    let source = sources.add("integer-array-update.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
    let model = dae::Dae::construct(sources, |dae| {
        dae.expressions(|expressions| {
            let left = expressions.at(at).literal(dae::DaeLiteral::Real(0.25))?;
            let right = expressions.at(at).literal(dae::DaeLiteral::Real(0.5))?;
            let base = expressions.at(at).array([left, right])?;
            let zero = expressions.at(at).literal(dae::DaeLiteral::Integer(0))?;
            let index = expressions.at(at).literal(dae::DaeLiteral::Integer(1))?;
            expressions.at(at).array_update(
                base,
                zero,
                [dae::Subscript::Index {
                    expression: index,
                    provenance: at,
                }],
            )?;
            Ok(())
        })
    })
    .unwrap();
    model.inspect(|view| {
        let update = view.expression_id(view.expression_count() - 1).unwrap();
        let variables = HashMap::new();
        let previous = HashMap::new();
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        let mut lowerer =
            ExpressionLowerer::with_do_step_effects(view, &definitions, &variables, &previous);
        let selected = lowerer
            .lower_at(update, &[gast::Expression::Integer(1)])
            .unwrap();
        assert_eq!(selected.scalar_type, gast::ScalarType::Real);
        assert!(
            matches!(selected.expression, gast::Expression::Call(ref call)
            if call.function.lexeme() == "real")
        );
        let index = gast::Name::ident("i");
        lowerer.loop_index_bounds.push(LoopIndexBound {
            name: index.clone(),
            minimum: 1,
            maximum: 2,
        });
        let selected = lowerer
            .lower_at(
                update,
                &[gast::Expression::Ref(gast::Reference::local(index))],
            )
            .unwrap();
        assert_eq!(selected.scalar_type, gast::ScalarType::Real);
        let gast::Expression::If(selection) = selected.expression else {
            panic!("the dynamic index must select between update and base")
        };
        assert!(
            matches!(selection.branches[0].1, gast::Expression::Call(ref call)
            if call.function.lexeme() == "real")
        );
    });
}

/// `q := {30, 40, 50, 60}; q[1] := 1; q[2] := v` where `v` is a 64-level
/// shared DAG, `v[k + 1] = v[k] + v[k]`, so it names 65 nodes reached along
/// 2^64 paths.
fn define_shared_dag_update_function<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    let _ = dae.function(
        dae::FunctionSignature::new(VarName::new("shared"), [], [vector], provenance),
        |dae, reservation| {
            let output = dae.functions(|functions| {
                functions.output(&reservation, VarName::new("q"), 0, provenance)
            })?;
            let mut body = dae.functions(|functions| functions.begin(reservation, provenance))?;
            let values = dae.expressions(|expressions| {
                [30.0, 40.0, 50.0, 60.0]
                    .into_iter()
                    .map(|value| {
                        expressions
                            .at(provenance)
                            .literal(dae::DaeLiteral::Real(value))
                    })
                    .collect::<Result<Vec<_>, _>>()
            })?;
            let initial =
                dae.expressions(|expressions| expressions.at(provenance).array(values))?;
            assign_function_value(dae, &mut body, output, initial, provenance)?;
            let base = read_function_value(dae, &body, output, provenance)?;
            let first = indexed_real_update(dae, base, 1, provenance)?;
            let mut shared = real_literal(dae, 2.0, provenance)?;
            for _ in 0..64 {
                shared = dae.expressions(|expressions| {
                    expressions
                        .at(provenance)
                        .binary(dae::BinaryOperator::Add, shared, shared)
                })?;
            }
            let second = indexed_update_with_value(dae, first, shared, 2, provenance)?;
            assign_function_value(dae, &mut body, output, second, provenance)?;
            dae.functions(|functions| functions.define(body, provenance))
        },
    )?;
    Ok(())
}

/// The read-safety walk visits each node of a write's value once per proof
/// query, so a deeply shared value is answered in its node count rather than
/// its path count, and the chain still replays in place.
#[test]
fn a_deeply_shared_write_value_is_walked_once_per_node() {
    let mut sources = SourceMap::new();
    let source = sources.add("shared-dag-update.mo", "shared dag update");
    let provenance = dae::DaeProvenance::source(Span::from_offsets(source, 0, 17)).unwrap();
    let model = dae::Dae::construct(sources, |dae| {
        let vector = dae.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Real, [4]),
                provenance,
            )
        })?;
        define_shared_dag_update_function(dae, vector, provenance)
    })
    .unwrap();

    model.inspect(|view| {
        let function = view.function(view.function_id(0).unwrap()).unwrap();
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        let lowered = user_functions::lower_reachable(
            view,
            &definitions,
            HashSet::from([function.id().index()]),
            EmissionFacts::structured(),
        )
        .unwrap();
        let statements = &lowered
            .iter()
            .find(|lowered| lowered.name.lexeme() == "shared")
            .unwrap()
            .statements;
        assert_eq!(
            indexed_q_assignments(statements),
            [1, 2],
            "the shared value reads no element of q, so both writes replay in place:\n{statements:#?}"
        );
    });
}

/// A direct vector call is evaluated at the guarded write. Moving it ahead
/// of the earlier store, outside the guard, or into the copy loop is wrong.
#[test]
fn guarded_slice_materializes_one_call_at_its_own_write() {
    let mut sources = SourceMap::new();
    let text = "if active then q[1] := 1.0; q[4:-1:2] := identity(v); end if;";
    let source = sources.add("guarded-slice.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
    let model = dae::Dae::construct(sources, |dae| {
        let (flag, vector, output) = dae.types(|t| {
            Ok((
                t.derived(dae::ValueType::scalar(dae::ScalarType::Boolean), at)?,
                t.derived(dae::ValueType::array(dae::ScalarType::Real, [3]), at)?,
                t.derived(dae::ValueType::array(dae::ScalarType::Real, [4]), at)?,
            ))
        })?;
        let identity = define_identity_function(dae, vector, at)?;
        dae.function(
            dae::FunctionSignature::new(VarName::new("place"), [flag, vector], [output], at),
            |dae, reservation| {
                let (active, v, q) = dae.functions(|f| {
                    Ok((
                        f.parameter(&reservation, VarName::new("active"), 0, at)?,
                        f.parameter(&reservation, VarName::new("v"), 1, at)?,
                        f.output(&reservation, VarName::new("q"), 0, at)?,
                    ))
                })?;
                let mut body = dae.functions(|f| f.begin(reservation, at))?;
                let zero = real_literal(dae, 0.0, at)?;
                let initial = dae.expressions(|e| e.at(at).array([zero; 4]))?;
                assign_function_value(dae, &mut body, q, initial, at)?;
                let base = read_function_value(dae, &body, q, at)?;
                let first = indexed_real_update(dae, base, 1, at)?;
                let conditional = dae.expressions(|e| {
                    let condition = e.at(at).function_parameter(active)?;
                    let input = e.at(at).function_parameter(v)?;
                    let call = e.at(at).call(identity, 0, [input])?;
                    let start = e.at(at).literal(dae::DaeLiteral::Integer(4))?;
                    let step = e.at(at).literal(dae::DaeLiteral::Integer(-1))?;
                    let stop = e.at(at).literal(dae::DaeLiteral::Integer(2))?;
                    let range = e.at(at).range(start, Some(step), stop)?;
                    let update = e.at(at).array_update(
                        first,
                        call,
                        [dae::Subscript::Slice {
                            expression: range,
                            provenance: at,
                        }],
                    )?;
                    e.at(at).conditional([(condition, update)], base)
                })?;
                assign_function_value(dae, &mut body, q, conditional, at)?;
                dae.functions(|f| f.define(body, at))
            },
        )?;
        Ok(())
    })
    .unwrap();
    model.inspect(|view| {
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        let lowered = user_functions::lower_reachable(
            view,
            &definitions,
            HashSet::from([1]),
            EmissionFacts::structured(),
        )
        .unwrap();
        let statements = &lowered
            .iter()
            .find(|f| f.name.lexeme() == "place")
            .unwrap()
            .statements;
        assert_eq!(unguarded_calls(statements), 0);
        assert_eq!(guarded_calls(statements), 1);
        let gast::Statement::If(guard) = &statements.last().unwrap().node else {
            panic!("expected the conditional write: {statements:#?}");
        };
        let body = &guard.branches[0].body;
        let [prior @ .., call, copy] = body.as_slice() else {
            panic!("missing call before the slice copy: {body:#?}");
        };
        assert_eq!(indexed_q_assignments(prior), [1]);
        assert!(matches!(call.node, gast::Statement::MultiAssignment { .. }));
        let gast::Statement::For(copy) = &copy.node else {
            panic!("missing slice loop: {copy:#?}");
        };
        assert!(matches!(copy.start, gast::Expression::Integer(4)));
        assert!(matches!(copy.step, Some(gast::Expression::Integer(-1))));
        assert!(matches!(copy.stop, gast::Expression::Integer(2)));
    });
}

/// Separate fault sites in the source program. The vector path can overflow
/// on MAX + 1 and the scalar path on MIN - 1. This test inspects call order
/// before any target-specific Integer range admission.
fn checked_offset_function<'dae>(
    dae: &mut dae::DaeConstruction<'dae>,
    integer: dae::ValueTypeId<'dae>,
    vector: Option<dae::ValueTypeId<'dae>>,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    let (name, op) = if vector.is_some() {
        ("vectorCall", dae::BinaryOperator::Add)
    } else {
        ("scalarCall", dae::BinaryOperator::Subtract)
    };
    dae.function(
        dae::FunctionSignature::new(
            VarName::new(name),
            [integer],
            [vector.unwrap_or(integer)],
            at,
        ),
        |dae, reservation| {
            let (input, output) = dae.functions(|f| {
                Ok((
                    f.parameter(&reservation, VarName::new("u"), 0, at)?,
                    f.output(&reservation, VarName::new("y"), 0, at)?,
                ))
            })?;
            let mut body = dae.functions(|f| f.begin(reservation, at))?;
            let value = dae.expressions(|e| {
                let u = e.at(at).function_parameter(input)?;
                let one = e.at(at).literal(dae::DaeLiteral::Integer(1))?;
                let value = e.at(at).binary(op, u, one)?;
                if vector.is_some() {
                    e.at(at).array([value; 3])
                } else {
                    Ok(value)
                }
            })?;
            assign_function_value(dae, &mut body, output, value, at)?;
            dae.functions(|f| f.define(body, at))
        },
    )
    .map(|(id, ())| id)
}

fn guarded_slice_then_element() -> dae::Dae {
    let mut sources = SourceMap::new();
    let text = "if active then q[2:4] := vectorCall(v); q[1] := scalarCall(x); end if;";
    let source = sources.add("slice-then-element.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
    dae::Dae::construct(sources, |dae| {
        let (flag, integer, vector, output) = dae.types(|t| {
            Ok((
                t.derived(dae::ValueType::scalar(dae::ScalarType::Boolean), at)?,
                t.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at)?,
                t.derived(dae::ValueType::array(dae::ScalarType::Integer, [3]), at)?,
                t.derived(dae::ValueType::array(dae::ScalarType::Integer, [4]), at)?,
            ))
        })?;
        let vector_call = checked_offset_function(dae, integer, Some(vector), at)?;
        let scalar_call = checked_offset_function(dae, integer, None, at)?;
        dae.function(
            dae::FunctionSignature::new(
                VarName::new("place"),
                [flag, integer, integer],
                [output],
                at,
            ),
            |dae, reservation| {
                let (active, v, x, q) = dae.functions(|f| {
                    Ok((
                        f.parameter(&reservation, VarName::new("active"), 0, at)?,
                        f.parameter(&reservation, VarName::new("v"), 1, at)?,
                        f.parameter(&reservation, VarName::new("x"), 2, at)?,
                        f.output(&reservation, VarName::new("q"), 0, at)?,
                    ))
                })?;
                let mut body = dae.functions(|f| f.begin(reservation, at))?;
                let zero = integer_literal(dae, 0, at)?;
                let initial = dae.expressions(|e| e.at(at).array([zero; 4]))?;
                assign_function_value(dae, &mut body, q, initial, at)?;
                let base = read_function_value(dae, &body, q, at)?;
                let (condition, first, scalar) = dae.expressions(|e| {
                    let condition = e.at(at).function_parameter(active)?;
                    let v = e.at(at).function_parameter(v)?;
                    let x = e.at(at).function_parameter(x)?;
                    let call = e.at(at).call(vector_call, 0, [v])?;
                    let start = e.at(at).literal(dae::DaeLiteral::Integer(2))?;
                    let stop = e.at(at).literal(dae::DaeLiteral::Integer(4))?;
                    let range = e.at(at).range(start, None, stop)?;
                    let first = e.at(at).array_update(
                        base,
                        call,
                        [dae::Subscript::Slice {
                            expression: range,
                            provenance: at,
                        }],
                    )?;
                    Ok((condition, first, e.at(at).call(scalar_call, 0, [x])?))
                })?;
                let second = indexed_update_with_value(dae, first, scalar, 1, at)?;
                let conditional =
                    dae.expressions(|e| e.at(at).conditional([(condition, second)], base))?;
                assign_function_value(dae, &mut body, q, conditional, at)?;
                dae.functions(|f| f.define(body, at))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn guarded_slice_precedes_faulting_scalar_call() {
    guarded_slice_then_element().inspect(|view| {
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        let lowered = user_functions::lower_reachable(
            view,
            &definitions,
            HashSet::from([2]),
            EmissionFacts::structured(),
        )
        .unwrap();
        let statements = &lowered
            .iter()
            .find(|f| f.name.lexeme() == "place")
            .unwrap()
            .statements;
        assert_eq!(unguarded_calls(statements), 0);
        assert_eq!(guarded_calls(statements), 2);
        let gast::Statement::If(guard) = &statements.last().unwrap().node else {
            panic!("expected the conditional write: {statements:#?}");
        };
        assert!(guard.else_body.as_ref().is_none_or(Vec::is_empty));
        let body = &guard.branches[0].body;
        let [vector, copy, scalar, store] = body.as_slice() else {
            panic!("expected exactly two calls and two stores: {body:#?}");
        };
        assert!(
            matches!(&vector.node, gast::Statement::MultiAssignment { call, .. }
            if call.function.lexeme() == "vectorCall")
        );
        assert!(matches!(&copy.node, gast::Statement::For(loop_)
            if matches!(loop_.start, gast::Expression::Integer(2))
                && matches!(loop_.stop, gast::Expression::Integer(4))));
        assert!(
            matches!(&scalar.node, gast::Statement::MultiAssignment { call, .. }
            if call.function.lexeme() == "scalarCall")
        );
        assert_eq!(indexed_q_assignments(std::slice::from_ref(store)), [1]);
    });
}
