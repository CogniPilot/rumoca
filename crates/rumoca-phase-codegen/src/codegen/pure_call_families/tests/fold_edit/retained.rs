use super::deferred_seed::{choose, guarded_fold, passes};
use super::*;
use solve::{
    ProgramRegister, SolveCompareOperator, SolveProgramConstructionError, SolveScalarType,
    SolveUnaryOperator, SolveValue, SolveValueType, TypedProgramBuilder,
};

#[derive(Clone, Copy)]
enum FoldMode {
    Retained,
    RetainedPair,
    Counted,
    Edited,
}

fn fixture(mode: FoldMode) -> solve::SolvePureCallTable {
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let at = span(1810);
    let mut inputs = vec![vector(), integer.clone(), boolean, integer];
    let mut outputs = vec![
        solve::SolvePureCallOutput::result(vector()),
        solve::SolvePureCallOutput::result(real),
    ];
    if matches!(mode, FoldMode::Edited | FoldMode::RetainedPair) {
        inputs.push(vector());
        outputs.push(solve::SolvePureCallOutput::result(vector()));
    }
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(identity(1810), inputs, outputs, at, |b, input, output| {
            build_fixture_body(b, input, output, mode)
        })?;
        Ok(())
    })
    .unwrap()
}

fn build_fixture_body<'a>(
    b: &mut TypedProgramBuilder<'a>,
    input: &[solve::ProgramSlot<'a>],
    output: &[solve::ProgramSlot<'a>],
    mode: FoldMode,
) -> Result<(), SolveProgramConstructionError> {
    let at = span(1810);
    let seed = b.load(input[0], at)?;
    let bound = b.load(input[1], at)?;
    let replace = b.load(input[2], at)?;
    let probe = b.load(input[3], at)?;
    let zero = b.constant(SolveValue::real(profile(), 0.0), at)?;
    let mut initial = vec![seed, zero];
    if let Some(&log) = input.get(4) {
        initial.push(b.load(log, at)?);
    }
    let result = b.fold_while(
        passes(2),
        &initial,
        &[bound, replace, probe],
        at,
        |r, _, captures, binders, out| {
            let more = if matches!(mode, FoldMode::Counted) {
                let pass = r.load(binders[0], at)?;
                let bound = r.load(captures[0], at)?;
                r.compare(SolveCompareOperator::Less, pass, bound, at)?
            } else {
                r.constant(SolveValue::boolean(true), at)?
            };
            r.store(out[0], more, at)
        },
        |r, carried, captures, binders, out| {
            let old = r.load(carried[0], at)?;
            let bound = r.load(captures[0], at)?;
            let replace = r.load(captures[1], at)?;
            let probe = r.load(captures[2], at)?;
            let iteration = r.load(binders[0], at)?;
            let one = r.constant(SolveValue::integer(profile(), 1).unwrap(), at)?;
            let zero_shift = r.constant(SolveValue::integer(profile(), 0).unwrap(), at)?;
            let first = r.compare(SolveCompareOperator::Equal, iteration, one, at)?;
            let replace = r.binary(solve::SolveBinaryOperator::And, first, replace, at)?;
            let snapshot = guarded_fold(r, old, bound, zero_shift)?;
            let (next, other) = if matches!(mode, FoldMode::RetainedPair) {
                let other = r.load(carried[2], at)?;
                let pair = selected_pair(r, replace, old, snapshot, other)?;
                (pair[0], Some(pair[1]))
            } else {
                (selected(r, replace, first, old, snapshot)?, None)
            };
            let index = r.select(first, one, probe, at)?;
            let sample = after_branch(r, next, index)?;
            let sample = if let Some(other) = other {
                let other_sample = after_branch(r, other, index)?;
                r.store(out[2], other, at)?;
                r.binary(solve::SolveBinaryOperator::Add, sample, other_sample, at)?
            } else {
                sample
            };
            r.store(out[0], next, at)?;
            if matches!(mode, FoldMode::Edited) {
                let old_log = r.load(carried[2], at)?;
                let next_log = r.update_element(old_log, sample, &[iteration], at)?;
                r.store(out[2], next_log, at)?;
            }
            r.store(out[1], sample, at)
        },
    )?;
    let mut published = result;
    if matches!(mode, FoldMode::Retained | FoldMode::RetainedPair) {
        for (position, value) in published.iter_mut().enumerate() {
            if position != 1 {
                // A later read-only result consumer admits the deferred seed.
                *value = choose(b, replace, *value, *value)?;
            }
        }
    }
    for (&slot, &value) in output.iter().zip(&published) {
        b.store(slot, value, at)?;
    }
    Ok(())
}

fn selected_pair<'a>(
    b: &mut TypedProgramBuilder<'a>,
    replace: ProgramRegister<'a>,
    old: ProgramRegister<'a>,
    snapshot: ProgramRegister<'a>,
    other: ProgramRegister<'a>,
) -> Result<[ProgramRegister<'a>; 2], SolveProgramConstructionError> {
    let at = span(1813);
    let results = b.conditional(
        replace,
        &[old, snapshot, other],
        vec![vector(), vector()],
        at,
        |r, inputs, out| {
            let old = r.load(inputs[0], at)?;
            let value = r.unary(SolveUnaryOperator::Negate, old, at)?;
            let other = r.load(inputs[2], at)?;
            let other = r.unary(SolveUnaryOperator::Negate, other, at)?;
            r.store(out[0], value, at)?;
            r.store(out[1], other, at)
        },
        |r, inputs, out| {
            let snapshot = r.load(inputs[1], at)?;
            let other = r.load(inputs[2], at)?;
            r.store(out[0], snapshot, at)?;
            r.store(out[1], other, at)
        },
    )?;
    Ok([results[0], results[1]])
}

fn selected<'a>(
    b: &mut TypedProgramBuilder<'a>,
    replace: ProgramRegister<'a>,
    first: ProgramRegister<'a>,
    old: ProgramRegister<'a>,
    snapshot: ProgramRegister<'a>,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1811);
    Ok(b.conditional_assigned(
        replace,
        (&[old, snapshot, first], &[]),
        (vec![vector()], vec![]),
        at,
        |r, input, _, out| {
            let old = r.load(input[0], at)?;
            let value = r.unary(SolveUnaryOperator::Negate, old, at)?;
            r.store(out[0], value, at)
        },
        |r, input, _, out| {
            let old = r.load(input[0], at)?;
            let snapshot = r.load(input[1], at)?;
            let first = r.load(input[2], at)?;
            let value = choose(r, first, snapshot, old)?;
            r.store(out[0], value, at)
        },
    )?
    .0[0])
}

fn after_branch<'a>(
    b: &mut TypedProgramBuilder<'a>,
    array: ProgramRegister<'a>,
    index: ProgramRegister<'a>,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1812);
    let observe = b.constant(SolveValue::boolean(true), at)?;
    Ok(b.conditional(
        observe,
        &[array, index],
        vec![SolveValueType::scalar(SolveScalarType::real(profile()))],
        at,
        |r, input, out| {
            let array = r.load(input[0], at)?;
            let index = r.load(input[1], at)?;
            let value = r.project_element_dynamic(array, &[index], at)?;
            r.store(out[0], value, at)
        },
        |r, _, out| {
            let zero = r.constant(SolveValue::real(profile(), 0.0), at)?;
            r.store(out[0], zero, at)
        },
    )?[0])
}

#[derive(Clone, Copy)]
enum CarryRead {
    Completed,
    PreviousAfterBranch,
    PreviousInsideArm,
}

#[test]
fn retained_branch_publishes_directly_only_after_the_old_matrix_is_dead() {
    for read in [
        CarryRead::Completed,
        CarryRead::PreviousAfterBranch,
        CarryRead::PreviousInsideArm,
    ] {
        let direct = matches!(read, CarryRead::Completed);
        let late_inside = matches!(read, CarryRead::PreviousInsideArm);
        let table = direct_result_fixture(read);
        let body = table.owners()[0].body();
        let plan = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(&table, None);
        let retained = plan.private_staged_host(body).unwrap().retained();
        let route = serde_json::to_value(retained.values().next().unwrap()).unwrap();
        assert_eq!(
            route["transition"]["publication"].is_object(),
            direct,
            "{route}"
        );

        let mut families = PureCallFamilies::new(&table).unwrap();
        families
            .link_demands(&table, [], Default::default())
            .unwrap();
        let mut env = crate::codegen::create_environment();
        env.add_template("retention_direct", EMIT).unwrap();
        let mut source = env
            .get_template("retention_direct")
            .unwrap()
            .render(minijinja::context! { table => families.owners_value() })
            .unwrap();
        let observed = if direct { 2 } else { 1 };
        let check_fault = usize::from(!late_inside);
        source.push_str(&format!(
            r#"
int main(void) {{
    double seed[3] = {{8, 9, 10}}, update=1, probe=1, out[4];
    const double* args[]={{seed, &update, &probe}};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==2 && out[1]==2 && out[2]==2 && out[3]=={observed});
    update=0;
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==8 && out[1]==9 && out[2]==10 && out[3]==8);
    if ({check_fault}) {{
        update=1;
        probe=4;
        for (size_t k=0;k<4;++k) out[k]=91;
        assert(rumoca_scalar_pure_0(args,out,NULL)==1);
        for (size_t k=0;k<4;++k) assert(out[k]==91);
    }}
    assert(seed[0]==8 && seed[1]==9 && seed[2]==10);
    return 0;
}}
"#,
        ));
        super::super::assertion_carrier::compile_and_execute_with_flags(
            &source,
            &["-O2", "-Wrestrict"],
        );
    }
}

fn direct_result_fixture(read: CarryRead) -> solve::SolvePureCallTable {
    let at = span(1820);
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let outputs = vec![
        solve::SolvePureCallOutput::result(vector()),
        solve::SolvePureCallOutput::result(real),
    ];
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1820),
            vec![vector(), boolean, integer],
            outputs,
            at,
            |b, input, out| {
                let seed = b.load(input[0], at)?;
                let update = b.load(input[1], at)?;
                let probe = b.load(input[2], at)?;
                let zero = b.constant(SolveValue::real(profile(), 0.0), at)?;
                let values = b.fold_while(
                    passes(2),
                    &[seed, zero],
                    &[update, probe],
                    at,
                    |r, _, _, _, out| {
                        let more = r.constant(SolveValue::boolean(true), at)?;
                        r.store(out[0], more, at)
                    },
                    |r, carries, captures, binders, out| {
                        direct_result_pass(r, carries, captures, binders, out, read)
                    },
                )?;
                let result = choose(b, update, values[0], values[0])?;
                b.store(out[0], result, at)?;
                b.store(out[1], values[1], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn direct_result_pass<'a>(
    r: &mut TypedProgramBuilder<'a>,
    carries: &[solve::ProgramSlot<'a>],
    captures: &[solve::ProgramSlot<'a>],
    binders: &[solve::ProgramSlot<'a>],
    out: &[solve::ProgramSlot<'a>],
    read: CarryRead,
) -> Result<(), SolveProgramConstructionError> {
    let at = span(1820);
    let old = r.load(carries[0], at)?;
    let update = r.load(captures[0], at)?;
    let pass = r.load(binders[0], at)?;
    let value = r.convert(solve::SolveConversionOperator::IntegerToReal, pass, at)?;
    let next = select_carry_result(r, update, old, value, read)?;
    if matches!(read, CarryRead::PreviousInsideArm) {
        r.store(out[0], next[0], at)?;
        return r.store(out[1], next[1], at);
    }

    let one = r.constant(SolveValue::integer(profile(), 1).unwrap(), at)?;
    let probe = r.load(captures[1], at)?;
    let first = r.compare(SolveCompareOperator::Equal, pass, one, at)?;
    let index = r.select(first, one, probe, at)?;
    let observed = if matches!(read, CarryRead::PreviousAfterBranch) {
        old
    } else {
        next[0]
    };
    let sample = after_branch(r, observed, index)?;
    r.store(out[0], next[0], at)?;
    r.store(out[1], sample, at)
}

fn select_carry_result<'a>(
    b: &mut TypedProgramBuilder<'a>,
    update: ProgramRegister<'a>,
    old: ProgramRegister<'a>,
    pass_value: ProgramRegister<'a>,
    read: CarryRead,
) -> Result<Vec<ProgramRegister<'a>>, SolveProgramConstructionError> {
    let at = span(1820);
    let negative = b.unary(SolveUnaryOperator::Negate, pass_value, at)?;
    let replacement = b.fill(negative, vec![3], at)?;
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    b.conditional(
        update,
        &[old, old, replacement],
        vec![vector(), real],
        at,
        |r, input, out| {
            let replacement = r.load(input[2], at)?;
            let next = r.unary(SolveUnaryOperator::Negate, replacement, at)?;
            let sample = if matches!(read, CarryRead::PreviousInsideArm) {
                let old = r.load(input[1], at)?;
                r.project_element(old, vec![0], at)?
            } else {
                r.constant(SolveValue::real(profile(), 0.0), at)?
            };
            r.store(out[0], next, at)?;
            r.store(out[1], sample, at)
        },
        |r, input, out| {
            let unchanged = r.load(input[1], at)?;
            let one = r.constant(SolveValue::integer(profile(), 1).unwrap(), at)?;
            let sample = after_branch(r, unchanged, one)?;
            r.store(out[0], unchanged, at)?;
            r.store(out[1], sample, at)
        },
    )
}

#[test]
fn retained_matrix_remains_visible_to_a_later_reader_and_faults_publish_nothing() {
    let table = fixture(FoldMode::Retained);
    let mut families = PureCallFamilies::new(&table).unwrap();
    let frames = families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let bytes = table.host_workspace_bytes(&frames).unwrap();
    for workspace in [0, bytes] {
        check_c(&families, workspace);
    }
}

#[test]
fn changing_one_matrix_keeps_the_other_carry_in_place() {
    let table = fixture(FoldMode::RetainedPair);
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("retention_pair", EMIT).unwrap();
    let source = env
        .get_template("retention_pair")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert!(source.contains("retained[1] = true;"), "{source}");
    assert!(source.contains("if (!kept[0])") && source.contains("if (!kept[1])"));
    let mut source = count_leaf_publications(&source, &[("retained[0] = in[", 2)]);
    source.push_str(
        r#"
int main(void) {
    double matrix[3] = {2,3,5}, other[3] = {7,11,13}, out[7];
    double bound=2, replace=0, probe=3;
    const double* args[]={matrix, &bound, &replace, &probe, other};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==-1 && out[1]==3 && out[2]==5 && out[3]==18);
    assert(out[4]==7 && out[5]==11 && out[6]==13);
    assert(retained_leaf_calls==2 && retained_leaf_copies==2);
    bound=1;
    replace=1;
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==-2 && out[1]==-3 && out[2]==-5 && out[3]==-18);
    assert(out[4]==-7 && out[5]==-11 && out[6]==-13);
    bound=2;
    replace=0;
    probe=4;
    for (size_t k=0;k<7;++k) out[k]=91;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    for (size_t k=0;k<7;++k) assert(out[k]==91);
    assert(matrix[0]==2 && matrix[1]==3 && matrix[2]==5);
    assert(other[0]==7 && other[1]==11 && other[2]==13);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

/// A limit on the binder only replaces the per-pass continuation test with
/// the loop's own bound; each pass the loop runs is the same call, so the
/// carry is retained along the passes it runs.
#[test]
fn counted_fold_keeps_its_limit_retains_its_carry_and_publishes_only_after_success() {
    let mut source = emit_counted();
    assert!(source.contains("int64_t fold_bound ="), "{source}");
    assert!(source.contains("bool kept["), "{source}");
    source.push_str(
        r#"
int main(void) {
    double original[3] = {2,3,5}, out[4];
    double bound=1, replace=0, probe=4;
    const double* args[]={original, &bound, &replace, &probe};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==2 && out[1]==3 && out[2]==5 && out[3]==0);
    bound=2;
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==-1 && out[1]==3 && out[2]==5 && out[3]==-1);
    bound=3;
    for (size_t k=0;k<4;++k) out[k]=91;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    for (size_t k=0;k<4;++k) assert(out[k]==91);
    assert(original[0]==2 && original[1]==3 && original[2]==5);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
}

#[test]
fn an_edit_on_another_carry_keeps_the_fold_on_the_edit_abi() {
    let mut source = emit_without_retention(FoldMode::Edited);
    source.push_str(
        r#"
int main(void) {
    double original[3] = {2,3,5}, log[3] = {7,11,13}, out[7];
    double bound=1, replace=0, probe=3;
    const double* args[]={original, &bound, &replace, &probe, log};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==2 && out[1]==3 && out[2]==5 && out[3]==5);
    assert(out[4]==2 && out[5]==5 && out[6]==13);
    for (size_t k=0;k<7;++k) out[k]=91;
    probe=4;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    for (size_t k=0;k<7;++k) assert(out[k]==91);
    assert(original[0]==2 && original[1]==3 && original[2]==5);
    assert(log[0]==7 && log[1]==11 && log[2]==13);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
}

fn fold_ordinal(body: &solve::TypedProgram) -> usize {
    body.operations()
        .iter()
        .position(|op| matches!(op.operation(), solve::SolveOperation::Fold { .. }))
        .unwrap()
}

fn emit_counted() -> String {
    let table = fixture(FoldMode::Counted);
    let body = table.owners()[0].body();
    let fold = fold_ordinal(body);
    // The limit counts the binder, not a cursor the pass advances.
    assert!(body.print_plan().has_fold_limit(fold));
    assert!(!body.print_plan().has_cursor_limit(fold));
    let plan = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(&table, None);
    assert!(
        plan.private_staged_host(body)
            .is_some_and(|plan| !plan.retained().is_empty())
    );
    render_fixture(&table)
}

fn emit_without_retention(mode: FoldMode) -> String {
    let table = fixture(mode);
    let body = table.owners()[0].body();
    assert!(matches!(mode, FoldMode::Edited));
    assert!(body.print_plan().has_fold_edit(fold_ordinal(body)));
    let plan = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(&table, None);
    assert!(
        plan.private_staged_host(body)
            .is_none_or(|plan| plan.retained().is_empty())
    );
    let source = render_fixture(&table);
    assert!(!source.contains("bool kept["));
    source
}

fn render_fixture(table: &solve::SolvePureCallTable) -> String {
    let mut families = PureCallFamilies::new(table).unwrap();
    families
        .link_demands(table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("retention", EMIT).unwrap();
    env.get_template("retention")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap()
}

fn check_c(families: &PureCallFamilies, workspace: usize) {
    let mut env = crate::codegen::create_environment();
    let emit = EMIT.replace(
        "{{ functions(table) }}",
        "{{ functions(table, workspace=external) }}",
    );
    let emit = if workspace == 0 {
        emit
    } else {
        format!("#define RMC_TYPED_WORKSPACE_OFFSET 0\n{emit}")
    };
    env.add_template("retention", &emit).unwrap();
    let mut source = env
        .get_template("retention")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(),
            external => workspace != 0,
            fmi => serde_json::json!({ "local_tensor_bytes": 0 }),
        })
        .unwrap();
    assert!(source.contains("view") && source.contains("retained_inputs"));
    assert!(source.contains("if (!kept[0])"));
    source = count_leaf_publications(
        &source,
        &[("retained[0] = in[", 1), ("retained[0] = true;", 1)],
    );
    if workspace == 0 {
        source.push_str("\n#define EVAL(args, out) rumoca_scalar_pure_0(args,out,NULL)\n");
    } else {
        source.push_str(&format!(
            "\n_Alignas(64) static unsigned char workspace[{workspace}];\n\
            #define EVAL(args, out) rumoca_scalar_pure_0(args,out,NULL,workspace)\n"
        ));
    }
    source.push_str(
        r#"
int main(void) {
    double original[3] = {2,3,5}, out[4];
    double bound=1, replace=0, probe=3;
    const double* args[]={original, &bound, &replace, &probe};
    assert(EVAL(args,out)==0 && out[0]==2 && out[2]==5 && out[3]==5);
    assert(retained_leaf_calls==2 && retained_leaf_copies==0);
    replace=1;
    assert(EVAL(args,out)==0 && out[0]==-2 && out[2]==-5 && out[3]==-5);
    replace=0;
    bound=2;
    retained_leaf_calls=retained_leaf_copies=0;
    assert(EVAL(args,out)==0 && out[0]==-1 && out[2]==5 && out[3]==5);
    assert(retained_leaf_calls==2 && retained_leaf_copies==1);
    for (size_t k=0;k<4;++k) out[k]=91;
    probe=4;
    assert(EVAL(args,out)==1);
    for (size_t k=0;k<4;++k) assert(out[k]==91);
    assert(original[0]==2 && original[1]==3 && original[2]==5);
    probe=1;
    bound=1;
    assert(EVAL(args,out)==0 && out[0]==2 && out[3]==2);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

fn count_leaf_publications(source: &str, leaves: &[(&str, usize)]) -> String {
    let instrumentation = r#"
#include <stddef.h>
#include <string.h>
static size_t retained_leaf_calls, retained_leaf_copies;
static void record_leaf_copy(void* output, const void* input, size_t size) {
    ++retained_leaf_copies;
    memcpy(output, input, size);
}
"#;
    let mut instrumented = format!("{instrumentation}{source}");
    for &(marker, publications) in leaves {
        assert_eq!(instrumented.matches(marker).count(), 1, "{source}");
        let (before, leaf) = instrumented.split_once(marker).unwrap();
        let (leaf, after) = leaf.split_once("\nreturn 0;").unwrap();
        assert_eq!(leaf.matches("memcpy(").count(), publications, "{leaf}");
        instrumented = format!(
            "{before}++retained_leaf_calls;\n{marker}{}\nreturn 0;{after}",
            leaf.replace("memcpy(", "record_leaf_copy("),
        );
    }
    instrumented
}

/// A fold whose limit counts a cursor the pass advances (here `i`, used to
/// subscript the array it carries unchanged) keeps the staged carry ABI: the
/// span is checked once before the loop over the carries as they enter it.
#[test]
fn a_cursor_limited_fold_keeps_its_carries_staged() {
    let real = SolveScalarType::real(profile());
    let int = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let at = span(1820);
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "pass".into(),
            lower: 1,
            upper: 3,
            step: 1,
        }],
    };
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1820),
            vec![
                vector(),
                int.clone(),
                int,
                SolveValueType::scalar(SolveScalarType::Boolean),
            ],
            vec![
                solve::SolvePureCallOutput::result(vector()),
                solve::SolvePureCallOutput::result(SolveValueType::scalar(real)),
            ],
            at,
            |b, input, output| {
                let array = b.load(input[0], at)?;
                let first = b.load(input[1], at)?;
                let end = b.load(input[2], at)?;
                let pick = b.load(input[3], at)?;
                let zero = b.constant(SolveValue::real(profile(), 0.0), at)?;
                let values = b.fold_while(
                    domain,
                    &[array, first, zero],
                    &[end],
                    at,
                    |r, carried, captures, _, out| {
                        let index = r.load(carried[1], at)?;
                        let bound = r.load(captures[0], at)?;
                        let test = r.compare(SolveCompareOperator::Less, index, bound, at)?;
                        r.store(out[0], test, at)
                    },
                    |r, carried, _, _, out| {
                        let array = r.load(carried[0], at)?;
                        let i = r.load(carried[1], at)?;
                        let sum = r.load(carried[2], at)?;
                        let x = r.project_element_dynamic(array, &[i], at)?;
                        let one = r.constant(SolveValue::integer(profile(), 1).unwrap(), at)?;
                        let next = r.binary(solve::SolveBinaryOperator::Add, i, one, at)?;
                        let total = r.binary(solve::SolveBinaryOperator::Add, sum, x, at)?;
                        r.store(out[0], array, at)?;
                        r.store(out[1], next, at)?;
                        r.store(out[2], total, at)
                    },
                )?;
                // A later read-only result consumer admits the deferred seed.
                let published = choose(b, pick, values[0], values[0])?;
                b.store(output[0], published, at)?;
                b.store(output[1], values[2], at)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let body = table.owners()[0].body();
    let fold = fold_ordinal(body);
    assert!(body.print_plan().has_cursor_limit(fold));
    let plan = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(&table, None);
    assert!(
        plan.private_staged_host(body)
            .is_none_or(|plan| plan.retained().is_empty())
    );
    let mut source = render_fixture(&table);
    assert!(source.contains("int64_t fold_count=0;"), "{source}");
    assert!(!source.contains("bool kept["), "{source}");
    source.push_str(
        r#"
int main(void) {
    double v[3]={2,3,5}, out[4], i=1, end=3, pick=1;
    const double *args[]={v,&i,&end,&pick};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==2 && out[1]==3 && out[2]==5 && out[3]==5);
    i=2; end=9;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
}
