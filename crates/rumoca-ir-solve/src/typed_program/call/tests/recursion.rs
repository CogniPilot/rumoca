use super::*;
use crate::{SolveBinaryOperator, SolveCompareOperator};

fn integer() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::integer(profile()))
}

fn real() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(profile()))
}

fn member(value: u64, inputs: Vec<SolveValueType>) -> SolveRecursiveMember {
    SolveRecursiveMember::new(
        identity(value),
        inputs,
        vec![SolvePureCallOutput::result(real())],
        span(value as usize),
    )
}

/// `f(n) = if n > 0 then f(n - 1) + 1 else 0`, the callee named by `next`.
fn count_down<'program>(
    next: SolvePureCallOwnerId,
    builder: &mut TypedProgramBuilder<'program>,
    inputs: &[ProgramSlot<'program>],
    outputs: &[ProgramSlot<'program>],
) -> Result<(), SolveProgramConstructionError> {
    let n = builder.load(inputs[0], span(20))?;
    let zero = builder.constant(SolveValue::integer(profile(), 0).unwrap(), span(21))?;
    let positive = builder.compare(SolveCompareOperator::Greater, n, zero, span(22))?;
    let result = builder.conditional(
        positive,
        &[n],
        vec![real()],
        span(23),
        |region, inputs, outputs| {
            let n = region.load(inputs[0], span(24))?;
            let one = region.constant(SolveValue::integer(profile(), 1).unwrap(), span(25))?;
            let previous = region.binary(SolveBinaryOperator::Subtract, n, one, span(26))?;
            let rest = region.call(next, &[previous], span(27))?;
            let step = region.constant(SolveValue::real(profile(), 1.0), span(28))?;
            let value = region.binary(SolveBinaryOperator::Add, rest[0], step, span(29))?;
            region.store(outputs[0], value, span(30))
        },
        |region, _, outputs| {
            let zero = region.constant(SolveValue::real(profile(), 0.0), span(31))?;
            region.store(outputs[0], zero, span(32))
        },
    )?;
    builder.store(outputs[0], result[0], span(33))
}

/// Two mutually recursive count-down members after one ordinary owner.
pub(super) fn mutual_table() -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(), |table| {
        add_passthrough_owner(table, identity(9), &vector_type(), span(9))?;
        table.add_recursive_group(
            vec![member(1, vec![integer()]), member(2, vec![integer()])],
            |ordinal, ids, builder, inputs, outputs| {
                count_down(ids[1 - ordinal], builder, inputs, outputs)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn mutual_recursion_forms_one_checked_group_that_replays() {
    let table = mutual_table();
    let [group] = table.recursive_groups() else {
        panic!("one recursive group");
    };
    assert_eq!(table.owners().len(), 3);
    assert!(table.recursive_group(table.owners()[0].id()).is_none());
    for owner in &table.owners()[1..] {
        assert!(group.contains(owner.id()));
        assert!(owner.directional().is_none());
        assert_eq!(
            owner.call_site().execution_reads(),
            &[0],
            "the recursion depth guard depends on the branch predicate"
        );
        // Least fixed point: each result depends on the whole Integer input.
        let dependencies = owner.call_site().output_dependencies().to_vec();
        assert_eq!(dependencies.len(), 1);
        assert_eq!(dependencies[0].len(), 1);
        assert_eq!(dependencies[0][0].first_input(), 0);
    }
    assert_eq!(
        group.depth_limit(),
        SolveRecursionProfile::HOSTED.depth_limit()
    );
    assert!(group.frame_cells() > 0);
    let json = serde_json::to_string(&table).unwrap();
    let replayed: SolvePureCallTable = serde_json::from_str(&json).unwrap();
    assert_eq!(replayed, table);
}

/// The issued frame facts: an owner outside any group reserves its own frame
/// plus its callees'; a recursive group reserves its depth limit times its
/// largest member frame (these members call nothing outside the group), and
/// the table's largest reservation is the largest of them.
#[test]
fn frame_reservations_cover_a_recursive_group_at_its_depth_limit() {
    let table = mutual_table();
    let [group] = table.recursive_groups() else {
        panic!("one recursive group");
    };
    let passthrough = table.owners()[0].id();
    assert_eq!(
        table.frame_reservation(passthrough),
        table.frame_cells(passthrough)
    );
    let bound = u64::from(group.depth_limit()) * group.frame_cells();
    for owner in &table.owners()[1..] {
        assert!(table.frame_cells(owner.id()).unwrap() <= group.frame_cells());
        assert_eq!(table.frame_reservation(owner.id()), Some(bound));
    }
    assert_eq!(
        table.largest_frame_reservation(),
        bound.max(table.frame_cells(passthrough).unwrap())
    );
}

#[test]
fn deployment_admission_does_not_require_c_execution_admission() {
    use crate::fmi::{FmiComponent, FmiDeploymentCapabilities};

    let model = crate::SolveModel {
        pure_calls: mutual_table(),
        ..crate::SolveModel::default()
    };
    let component = FmiComponent::construct(model, Vec::new())
        .expect("canonical recursive owners form a checked FMI component");
    let kernel = std::ptr::from_ref(component.problem());
    let deployment = component
        .into_codegen_view()
        .try_deployment(FmiDeploymentCapabilities::default())
        .expect("deployment accessor admission is independent of C recursive-frame support");
    assert_eq!(std::ptr::from_ref(deployment.component().problem()), kernel);
    assert_eq!(
        deployment
            .runtime_view()
            .model()
            .pure_calls
            .recursive_groups()
            .len(),
        1
    );
    let error = deployment
        .try_c()
        .expect_err("C still refuses recursive calls");
    assert!(error.to_string().contains("recursive function calls"));
}

#[test]
fn wire_with_a_forged_group_bound_is_refused() {
    let table = mutual_table();
    let mut json: serde_json::Value = serde_json::to_value(&table).unwrap();
    json["groups"][0]["depth_limit"] = serde_json::json!(1_000_000);
    assert!(serde_json::from_value::<SolvePureCallTable>(json).is_err());
}

#[test]
fn wire_with_a_group_outside_its_owners_is_refused() {
    let table = mutual_table();
    for (start, end) in [(7, 9), (2, 3)] {
        let mut json: serde_json::Value = serde_json::to_value(&table).unwrap();
        json["groups"][0]["start"] = serde_json::json!(start);
        json["groups"][0]["end"] = serde_json::json!(end);
        assert!(serde_json::from_value::<SolvePureCallTable>(json).is_err());
    }
}

#[test]
fn construction_errors_name_the_recursive_group_rule() {
    for (error, text) in [
        (
            SolveProgramConstructionError::InvalidRecursiveGroup {
                provenance: span(1),
            },
            "one recursive call cycle",
        ),
        (
            SolveProgramConstructionError::RecursionFrameBound {
                provenance: span(1),
            },
            "profile stack budget",
        ),
        (
            SolveProgramConstructionError::RecursiveAssertion {
                provenance: span(1),
            },
            "call-scoped assertions",
        ),
        (
            SolveProgramConstructionError::RecursiveCall {
                provenance: span(1),
            },
            "recursive owner group",
        ),
    ] {
        assert_eq!(error.source_span(), Some(span(1)));
        assert!(error.to_string().contains(text), "{error}");
    }
}

#[test]
fn members_without_a_call_cycle_are_not_a_recursive_group() {
    let error = SolvePureCallTable::construct(profile(), |table| {
        table.add_recursive_group(
            vec![member(1, vec![real()])],
            |_, _, builder, inputs, outputs| {
                let value = builder.load(inputs[0], span(40))?;
                builder.store(outputs[0], value, span(41))
            },
        )?;
        Ok(())
    })
    .unwrap_err();
    assert!(matches!(
        error,
        SolveProgramConstructionError::InvalidRecursiveGroup { .. }
    ));
}

#[test]
fn group_frame_beyond_the_profile_stack_budget_is_refused() {
    let wide = SolveValueType::tensor(SolveScalarType::real(profile()), vec![4096]).unwrap();
    let error = SolvePureCallTable::construct(profile(), |table| {
        table.add_recursive_group(
            vec![SolveRecursiveMember::new(
                identity(1),
                vec![wide.clone()],
                vec![SolvePureCallOutput::result(wide.clone())],
                span(50),
            )],
            |_, ids, builder, inputs, outputs| {
                let value = builder.load(inputs[0], span(51))?;
                let result = builder.call(ids[0], &[value], span(52))?;
                builder.store(outputs[0], result[0], span(53))
            },
        )?;
        Ok(())
    })
    .unwrap_err();
    assert!(matches!(
        error,
        SolveProgramConstructionError::RecursionFrameBound { .. }
    ));
}

#[test]
fn group_member_with_an_assertion_output_is_refused() {
    let error = SolvePureCallTable::construct(profile(), |table| {
        table.add_recursive_group(
            vec![SolveRecursiveMember::new(
                identity(1),
                vec![real()],
                vec![
                    SolvePureCallOutput::result(real()),
                    SolvePureCallOutput::assertion_predicate(),
                ],
                span(60),
            )],
            |_, _, _, _, _| Ok(()),
        )?;
        Ok(())
    })
    .unwrap_err();
    assert!(matches!(
        error,
        SolveProgramConstructionError::RecursiveAssertion { .. }
    ));
}

#[test]
fn group_cannot_hide_assertions_in_an_earlier_callee() {
    for hidden in [false, true] {
        let error = SolvePureCallTable::construct(profile(), |table| {
            let assertion = table.add_owner(
                identity(900),
                vec![],
                vec![
                    SolvePureCallOutput::result(real()),
                    SolvePureCallOutput::assertion_predicate(),
                ],
                span(900),
                |b, _, outputs| {
                    let condition = b.constant(SolveValue::boolean(true), span(900))?;
                    let predicate = b.assertion_output(1, span(900))?;
                    b.check_assertion(predicate, condition, &[], span(900), |_, _, _| Ok(()))?;
                    let value = b.constant(SolveValue::real(profile(), 0.0), span(900))?;
                    b.store(outputs[0], value, span(900))?;
                    b.store(outputs[1], condition, span(900))
                },
            )?;
            let callee = if hidden {
                hide_assertion(table, assertion)?
            } else {
                assertion
            };
            table.add_recursive_group(
                vec![member(902, vec![integer()])],
                |_, ids, b, inputs, outputs| {
                    b.call(callee, &[], span(902))?;
                    count_down(ids[0], b, inputs, outputs)
                },
            )?;
            Ok(())
        })
        .unwrap_err();
        assert!(
            matches!(
                error,
                SolveProgramConstructionError::RecursiveAssertion { .. }
            ),
            "{error}"
        );
    }
}

fn hide_assertion(
    table: &mut SolvePureCallTableBuilder,
    assertion: SolvePureCallOwnerId,
) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
    table.add_owner(
        identity(901),
        vec![],
        vec![SolvePureCallOutput::result(real())],
        span(901),
        |b, _, outputs| {
            let result = b.call(assertion, &[], span(901))?;
            b.store(outputs[0], result[0], span(901))
        },
    )
}

#[test]
fn group_identity_reuse_is_refused() {
    let error = SolvePureCallTable::construct(profile(), |table| {
        table.add_recursive_group(
            vec![member(1, vec![integer()]), member(1, vec![integer()])],
            |ordinal, ids, builder, inputs, outputs| {
                count_down(ids[1 - ordinal], builder, inputs, outputs)
            },
        )?;
        Ok(())
    })
    .unwrap_err();
    assert!(matches!(
        error,
        SolveProgramConstructionError::DuplicateCallIdentity { .. }
    ));
}

/// The issued frame bound of a program counts its registers, each written
/// range and each pure call's argument tape, and the tangent form doubles it.
#[test]
fn a_program_frame_bound_counts_registers_written_ranges_and_argument_tapes() {
    let table = mutual_table();
    let program = [
        crate::LinearOp::LoadY { dst: 0, index: 0 },
        crate::LinearOp::PureCall {
            dst_start: 1,
            input_starts: vec![0].into(),
            site: table.owners()[1].call_site(),
        },
        crate::LinearOp::StoreOutput { src: 1 },
    ];
    // Registers 0..2, the load's cell, the call's result and its one-cell
    // argument tape.
    let value = crate::frame_cells_bound(&program, crate::SolveFrameForm::Value);
    assert_eq!(value, 2 + 1 + 1 + 1);
    assert_eq!(
        crate::frame_cells_bound(&program, crate::SolveFrameForm::Tangent),
        2 * value
    );
    assert_eq!(
        crate::frame_cells_bound(&[], crate::SolveFrameForm::Value),
        0
    );
}

#[test]
fn host_workspace_reserves_the_larger_directional_frame() {
    let table = SolvePureCallTable::construct(profile(), |table| {
        add_passthrough_owner(table, identity(7), &vector_type(), span(7))?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    place_host_frames(owner.body());
    let primal = owner.body().host_frame_bytes().unwrap();
    let primal_frames = crate::SpecializedFrames::from_linked_owners(
        &table,
        vec![0],
        crate::SolvePureCallForms::Primal,
    )
    .unwrap();
    assert_eq!(
        table.host_workspace_bytes(&primal_frames),
        Ok(primal as usize)
    );

    place_host_frames(owner.directional().unwrap().body());
    let directional = owner
        .directional()
        .unwrap()
        .body()
        .host_frame_bytes()
        .unwrap();
    assert!(directional > primal);
    let forms = crate::SolvePureCallForms::PrimalAndDirectional;
    assert!(crate::SpecializedFrames::from_linked_owners(&table, vec![], forms).is_none());
    let frames = crate::SpecializedFrames::from_linked_owners(&table, vec![0], forms).unwrap();
    assert_eq!(
        table.host_workspace_bytes(&frames),
        Ok(directional as usize)
    );
    let foreign_table = SolvePureCallTable::construct(profile(), |_| Ok(())).unwrap();
    assert_eq!(foreign_table.host_workspace_bytes(&frames), Err(None));
    let larger = directional + 8;
    let frames = crate::SpecializedFrames::from_linked_owners(&table, vec![larger], forms).unwrap();
    assert_eq!(table.host_workspace_bytes(&frames), Ok(larger as usize));
}

#[test]
fn recursive_host_workspace_reserves_the_largest_specialized_member_at_each_depth() {
    let table = mutual_table();
    let [group] = table.recursive_groups() else {
        panic!("one recursive group");
    };
    let mut largest_ordinary = 0;
    for owner in table.owners() {
        place_host_frames(owner.body());
        largest_ordinary = largest_ordinary.max(owner.body().host_workspace_bytes().unwrap());
        if let Some(directional) = owner.directional() {
            place_host_frames(directional.body());
            largest_ordinary =
                largest_ordinary.max(directional.body().host_workspace_bytes().unwrap());
        }
    }

    let largest_specialized = largest_ordinary + 16;
    let frames = crate::SpecializedFrames::from_linked_owners(
        &table,
        vec![0, 0, largest_specialized],
        crate::SolvePureCallForms::PrimalAndDirectional,
    )
    .unwrap();
    assert_eq!(
        table.host_workspace_bytes(&frames),
        Ok(group.depth_limit() as usize * largest_specialized as usize)
    );
}

fn place_host_frames(program: &crate::TypedProgram) {
    program
        .prepare_host_workspace(
            |lifetimes| Some(crate::workspace_ranges::fixture_first_fit(lifetimes)),
            0,
        )
        .unwrap();
}
