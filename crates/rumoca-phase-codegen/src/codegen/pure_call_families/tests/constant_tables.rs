use super::*;

fn lookup_table(update: bool, non_literal_element: bool) -> solve::SolvePureCallTable {
    let profile = profile();
    let index = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile));
    let scalar = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile));
    solve::SolvePureCallTable::construct(profile, |table| {
        table.add_owner(
            identity(1900),
            vec![index],
            vec![solve::SolvePureCallOutput::result(scalar)],
            span(1900),
            |builder, inputs, outputs| {
                let index = builder.load(inputs[0], span(1901))?;
                let numbers = [-0.0, f64::from_bits(1)]
                    .into_iter()
                    .chain((1..=13).map(f64::from));
                let mut constants = numbers
                    .map(|value| {
                        builder.constant(solve::SolveValue::real(profile, value), span(1902))
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                let integer = builder
                    .constant(solve::SolveValue::integer(profile, 14).unwrap(), span(1902))?;
                constants.push(builder.convert(
                    solve::SolveConversionOperator::IntegerToReal,
                    integer,
                    span(1902),
                )?);
                if non_literal_element {
                    // One element read from the call's input, which is not a
                    // literal, beside sixteen that are: the others alone would
                    // still be large enough for a static table.
                    constants[5] = builder.convert(
                        solve::SolveConversionOperator::IntegerToReal,
                        index,
                        span(1902),
                    )?;
                    constants.push(
                        builder.constant(solve::SolveValue::real(profile, 15.0), span(1902))?,
                    );
                }
                let extent: u32 = if non_literal_element { 17 } else { 16 };
                assert_eq!(constants.len(), extent as usize);
                let mut aggregate =
                    builder.construct_aggregate(&constants, vec![extent], span(1903))?;
                if update {
                    aggregate =
                        builder.update_element(aggregate, constants[0], &[index], span(1904))?;
                }
                let value = builder.project_element_dynamic(aggregate, &[index], span(1905))?;
                // Preserve a scalar reader outside the literal constructor.
                let result = builder.binary(
                    solve::SolveBinaryOperator::Multiply,
                    value,
                    constants[2],
                    span(1906),
                )?;
                builder.store(outputs[0], result, span(1907))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn render(table: &solve::SolvePureCallTable) -> String {
    render_with_budget(table, 0)
}

// A dynamic lookup into cat(1, {1}, offsets + fill(1, n)) uses static
// projections to pack the sum. Only the final subscript is dynamic.
fn computed_lookup(last: Option<i64>) -> solve::SolvePureCallTable {
    let profile = profile();
    let ty = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile));
    solve::SolvePureCallTable::construct(profile, |table| {
        table.add_owner(
            identity(1910),
            vec![ty.clone()],
            vec![solve::SolvePureCallOutput::result(ty)],
            span(1910),
            |builder, inputs, outputs| {
                let at = span(1911);
                let index = builder.load(inputs[0], at)?;
                let int = |n| solve::SolveValue::integer(profile, n).unwrap();
                let one = builder.constant(int(1), at)?;
                let mut offsets = (1..16)
                    .map(|n| builder.constant(int(n * 2), at))
                    .collect::<Result<Vec<_>, _>>()?;
                offsets.push(match last {
                    Some(value) => builder.constant(int(value), at)?,
                    None => index,
                });
                let offsets = builder.construct_aggregate(&offsets, vec![16], at)?;
                let ones = builder.fill(one, vec![16], at)?;
                let sum = builder.binary(solve::SolveBinaryOperator::Add, offsets, ones, at)?;
                let mut packed = vec![one];
                for lane in 0..16 {
                    packed.push(builder.project_element(sum, vec![lane], at)?);
                }
                let lookup = builder.construct_aggregate(&packed, vec![17], at)?;
                let result = builder.project_element_dynamic(lookup, &[index], at)?;
                builder.store(outputs[0], result, at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn a_checked_integer_table_keeps_only_the_final_lookup_and_dynamic_bounds() {
    for device in [true, false] {
        let rendered = render_for_target(&computed_lookup(Some(32)), 0, device);
        // Start at the owner prototype. The device copy helpers above it
        // have their own unrelated 16-element scratch arrays.
        let (_, source) = rendered.split_once("int rumoca_pure_0(").unwrap();
        assert!(source.contains("[17]={"), "{source}");
        assert!(!source.contains("[16]"), "{source}");
        assert!(source.contains("INT64_C(33)"), "{source}");
        assert!(
            source.contains("if (r0[0]<1 || r0[0]>17) return 1;"),
            "{source}"
        );
        assert!(source.contains("[index]"), "{source}");
        assert!(!source.contains("INT64_MAX-"), "{source}");
    }
}

#[test]
fn an_unknown_or_faulting_lane_preserves_checked_integer_arithmetic() {
    for last in [None, Some(i64::MAX)] {
        let source = render_for_target(&computed_lookup(last), 0, true);
        assert!(!source.contains("[17]={"), "{source}");
        assert!(source.contains("INT64_MAX-"), "{source}");
    }
}

/// The host frame plan places arrays under the target's budget (SOLVE-C152).
fn render_with_budget(table: &solve::SolvePureCallTable, bytes: u64) -> String {
    render_for_target(table, bytes, false)
}

fn render_for_target(table: &solve::SolvePureCallTable, bytes: u64, device: bool) -> String {
    let families = PureCallFamilies::new_for_forms(table, true, bytes, None).unwrap();
    let mut environment = super::super::super::create_environment();
    environment
        .add_template(
            "constant_tables",
            r#"{% from "fmi-typed-functions.jinja" import functions %}{{ functions(table, device=device, workspace=true) }}"#,
        )
        .unwrap();
    environment
        .get_template("constant_tables")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(),
            device => device,
        })
        .unwrap()
}

#[test]
fn a_device_literal_table_uses_global_storage_and_a_read_only_view() {
    let source = render_for_target(&lookup_table(false, false), 0, true);
    assert!(source.contains("static __device__ double"), "{source}");
    assert!(source.contains("const auto& r"), "{source}");
    assert!(source.contains("-0x0.0000000000000p-1022"), "{source}");
    assert!(!source.contains("rumoca_real64(UINT64_C(9223372036854775808))"));
    let mutable = render_for_target(&lookup_table(true, false), 0, true);
    assert!(!mutable.contains("static __device__ double"));
}

#[test]
fn a_literal_aggregate_can_be_returned_from_the_device_table() {
    let profile = profile();
    let table = solve::SolvePureCallTable::construct(profile, |table| {
        let ty = solve::SolveValueType::tensor(solve::SolveScalarType::integer(profile), vec![64])
            .unwrap();
        table.add_owner(
            identity(1908),
            vec![],
            vec![solve::SolvePureCallOutput::result(ty)],
            span(1908),
            |builder, _, outputs| {
                let elements = (0..64)
                    .map(|value| {
                        builder.constant(
                            solve::SolveValue::integer(profile, value).unwrap(),
                            span(1908),
                        )
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                let result = builder.construct_aggregate(&elements, vec![64], span(1908))?;
                builder.store(outputs[0], result, span(1908))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let source = render_for_target(&table, 0, true);
    assert!(source.contains("static __device__ int64_t"), "{source}");
    assert!(source.contains("if (out[0]) rmc_device_copy("), "{source}");
    assert!(source.contains("__noinline__ void rmc_device_copy("));
    assert!(!source.contains("rmc_counted_copy("));
}

#[test]
fn inline_device_copies_keep_aligned_walk_out_of_callers() {
    let mut environment = super::super::super::create_environment();
    environment
        .add_template(
            "device_copy",
            r#"{% from "cuda-device-support.cu.jinja" import typed_copy %}{{ typed_copy(512, 2) }}"#,
        )
        .unwrap();
    let source = environment
        .get_template("device_copy")
        .unwrap()
        .render(())
        .unwrap();
    let (walk, caller) = source
        .split_once("RMC_NOINLINE void rmc_device_copy")
        .unwrap();
    assert!(walk.contains("__noinline__ void rmc_counted_copy("));
    assert!(walk.contains("#pragma unroll 2"));
    assert!(!caller.contains("__builtin_assume_aligned"));
    assert!(caller.contains("if (bytes <= 512u)"));
    assert!(caller.contains("rmc_counted_copy(destination, source, bytes)"));
}

#[test]
fn a_large_device_select_uses_a_wide_copy() {
    let profile = profile();
    let at = span(1979);
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let vector =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(profile), vec![57]).unwrap();
    let table = solve::SolvePureCallTable::construct(profile, |table| {
        table.add_owner(
            identity(1979),
            vec![boolean, vector.clone(), vector.clone()],
            vec![solve::SolvePureCallOutput::result(vector)],
            at,
            |builder, inputs, outputs| {
                let condition = builder.load(inputs[0], at)?;
                let yes = builder.load(inputs[1], at)?;
                let no = builder.load(inputs[2], at)?;
                let value = builder.select(condition, yes, no, at)?;
                builder.store(outputs[0], value, at)
            },
        )?;
        Ok(())
    })
    .unwrap();
    for (device, copy) in [(true, "rmc_device_copy(r"), (false, "memcpy(r")] {
        let source = render_for_target(&table, 0, device);
        assert!(
            source
                .lines()
                .any(|line| line.starts_with(copy) && line.contains(" ? ")),
            "{source}"
        );
    }
}

#[test]
fn a_private_tensor_moves_only_when_the_whole_declaration_fits() {
    // A frame is planned once per program, so each budget plans a fresh table.
    let table = || lookup_table(false, true);
    let required = 17 * 8;
    let workspace = render(&table());
    assert!(workspace.contains("(*)[17])(rmc_frame_workspace +"));
    assert_eq!(render_with_budget(&table(), required - 1), workspace);
    let local = render_with_budget(&table(), required);
    assert!(!local.contains("(*)[17])(rmc_frame_workspace +"));
    assert!(local.contains("[17]; (void)r"));
}

#[test]
fn a_read_only_table_is_static_and_keeps_exact_bits() {
    let source = render(&lookup_table(false, false));
    assert!(source.contains("static const double"), "{source}");
    assert!(source.contains("-0x0.0000000000000p-1022"), "{source}");
    assert!(source.contains("0x0.0000000000001p-1022"), "{source}");
    assert!(!source.contains("INT64_C(14)"), "{source}");
    assert!(source.contains("0x1.c000000000000p3"), "{source}");
    assert!(
        !source.contains("rumoca_real64(UINT64_C(9223372036854775808))"),
        "{source}"
    );
    assert!(
        source.contains("rumoca_real64(UINT64_C(4607182418800017408))"),
        "{source}"
    );
}

#[test]
fn a_table_consumed_by_an_update_keeps_owned_storage() {
    let source = render(&lookup_table(true, false));
    assert!(!source.contains("static const double"), "{source}");
    assert!(
        source.contains("rumoca_real64(UINT64_C(9223372036854775808))"),
        "{source}"
    );
}

#[test]
fn a_table_with_one_non_literal_element_keeps_owned_storage() {
    let source = render(&lookup_table(false, true));
    assert!(!source.contains("static const double"), "{source}");
}

#[test]
fn workspace_render_is_byte_identical_after_solve_replay() {
    let table = lookup_table(true, false);
    let wire = serde_json::to_vec(&table).unwrap();
    let prepared = render(&table);
    assert!(prepared.contains("rmc_frame_workspace +"));
    let replayed = serde_json::from_slice::<solve::SolvePureCallTable>(&wire).unwrap();
    assert_eq!(render(&replayed), prepared);
}

fn borrowed_table(update: bool) -> solve::SolvePureCallTable {
    let p = profile();
    let real = solve::SolveScalarType::real(p);
    let scalar = solve::SolveValueType::scalar(real);
    let tensor = solve::SolveValueType::tensor(real, vec![16]).unwrap();
    let index = solve::SolveValueType::scalar(solve::SolveScalarType::integer(p));
    solve::SolvePureCallTable::construct(p, |table| {
        let lookup = table.add_owner(
            identity(1910),
            vec![tensor.clone(), index.clone()],
            vec![solve::SolvePureCallOutput::result(scalar.clone())],
            span(1910),
            |b, inputs, outputs| {
                let data = b.load(inputs[0], span(1911))?;
                let i = b.load(inputs[1], span(1912))?;
                let value = b.project_element_dynamic(data, &[i], span(1913))?;
                b.store(outputs[0], value, span(1914))
            },
        )?;
        table.add_owner(
            identity(1920),
            vec![index.clone()],
            vec![solve::SolvePureCallOutput::result(scalar.clone())],
            span(1920),
            |b, inputs, outputs| {
                let i = b.load(inputs[0], span(1921))?;
                let elements = (0..16)
                    .map(|v| b.constant(solve::SolveValue::real(p, f64::from(v)), span(1922)))
                    .collect::<Result<Vec<_>, _>>()?;
                let data = b.construct_aggregate(&elements, vec![16], span(1923))?;
                let result = b.call(lookup, &[data, i], span(1924))?[0];
                let value = if update {
                    let edited = b.update_element(data, result, &[i], span(1925))?;
                    b.project_element(edited, vec![0], span(1926))?
                } else {
                    result
                };
                b.store(outputs[0], value, span(1927))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn pure_calls_borrow_literal_arguments_unless_another_use_needs_storage() {
    for update in [false, true] {
        let table = borrowed_table(update);
        let source = render(&table);
        assert_eq!(source.contains("static const double"), !update, "{source}");
        let wire = serde_json::to_vec(&table).unwrap();
        assert_eq!(render(&serde_json::from_slice(&wire).unwrap()), source);
    }
}

#[test]
fn eager_selection_needs_bitwise_equal_tables_before_using_static_storage() {
    let p = profile();
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let scalar = solve::SolveValueType::scalar(solve::SolveScalarType::real(p));
    for (other, equal) in [(-0.0, true), (0.0, false)] {
        let table = solve::SolvePureCallTable::construct(p, |table| {
            table.add_owner(
                identity(1930),
                vec![boolean.clone()],
                vec![solve::SolvePureCallOutput::result(scalar.clone())],
                span(1930),
                |b, inputs, outputs| {
                    let choice = b.load(inputs[0], span(1931))?;
                    let left = b.constant(solve::SolveValue::real(p, -0.0), span(1932))?;
                    let right = b.constant(solve::SolveValue::real(p, other), span(1933))?;
                    let yes = b.construct_aggregate(&[left; 16], vec![16], span(1934))?;
                    let no = b.construct_aggregate(&[right; 16], vec![16], span(1935))?;
                    let selected = b.select(choice, yes, no, span(1936))?;
                    let value = b.project_element(selected, vec![0], span(1937))?;
                    b.store(outputs[0], value, span(1938))
                },
            )?;
            Ok(())
        })
        .unwrap();
        let source = render(&table);
        assert_eq!(source.contains("static const double"), equal, "{source}");
        let wire = serde_json::to_vec(&table).unwrap();
        assert_eq!(render(&serde_json::from_slice(&wire).unwrap()), source);
    }
}
