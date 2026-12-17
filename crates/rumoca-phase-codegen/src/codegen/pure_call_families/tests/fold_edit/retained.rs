use super::deferred_seed::{choose, guarded_fold, passes};
use super::*;
use solve::{
    ProgramRegister, SolveCompareOperator, SolveProgramConstructionError, SolveScalarType,
    SolveUnaryOperator, SolveValue, SolveValueType, TypedProgramBuilder,
};

fn fixture(counted: bool) -> solve::SolvePureCallTable {
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let at = span(1810);
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1810),
            vec![vector(), integer.clone(), boolean, integer],
            vec![
                solve::SolvePureCallOutput::result(vector()),
                solve::SolvePureCallOutput::result(real),
            ],
            at,
            |b, input, output| {
                let seed = b.load(input[0], at)?;
                let bound = b.load(input[1], at)?;
                let replace = b.load(input[2], at)?;
                let probe = b.load(input[3], at)?;
                let zero = b.constant(SolveValue::real(profile(), 0.0), at)?;
                let result = b.fold_while(
                    passes(2),
                    &[seed, zero],
                    &[bound, replace, probe],
                    at,
                    |r, _, captures, binders, out| {
                        let more = if counted {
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
                        let zero_shift =
                            r.constant(SolveValue::integer(profile(), 0).unwrap(), at)?;
                        let first = r.compare(SolveCompareOperator::Equal, iteration, one, at)?;
                        let replace =
                            r.binary(solve::SolveBinaryOperator::And, first, replace, at)?;
                        let snapshot = guarded_fold(r, old, bound, zero_shift)?;
                        let next = selected(r, replace, old, snapshot)?;
                        let index = r.select(first, one, probe, at)?;
                        let sample = after_branch(r, next, index)?;
                        r.store(out[0], next, at)?;
                        r.store(out[1], sample, at)
                    },
                )?;
                b.store(output[0], result[0], at)?;
                b.store(output[1], result[1], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn selected<'a>(
    b: &mut TypedProgramBuilder<'a>,
    replace: ProgramRegister<'a>,
    old: ProgramRegister<'a>,
    snapshot: ProgramRegister<'a>,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1811);
    Ok(b.conditional_assigned(
        replace,
        (&[old, snapshot], &[]),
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
            let keep = r.constant(SolveValue::boolean(true), at)?;
            let value = choose(r, keep, snapshot, old)?;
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

#[test]
fn retained_matrix_remains_visible_to_a_later_reader_and_faults_publish_nothing() {
    let table = fixture(false);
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
fn counted_fold_keeps_its_limit_and_publishes_only_after_success() {
    let table = fixture(true);
    let body = table.owners()[0].body();
    let fold = body
        .operations()
        .iter()
        .position(|op| matches!(op.operation(), solve::SolveOperation::Fold { .. }))
        .unwrap();
    assert!(body.print_plan().has_fold_limit(fold));
    let plan = rumoca_phase_solve::deferred_carries::prepare_deferred_carries(&table);
    assert!(plan.get(body).is_none_or(|plan| plan.retained().is_empty()));

    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("retention", EMIT).unwrap();
    let mut source = env
        .get_template("retention")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert!(source.contains("int64_t fold_bound ="));
    assert!(!source.contains("*retained = in["));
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
    source = count_leaf_publications(&source);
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
    assert(retained_leaf_calls==2 && retained_leaf_copies==2);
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

fn count_leaf_publications(source: &str) -> String {
    let marker = "*retained = in[";
    assert_eq!(source.matches(marker).count(), 1, "{source}");
    let (before, leaf) = source.split_once(marker).unwrap();
    let (leaf, after) = leaf.split_once("\nreturn 0;").unwrap();
    assert_eq!(leaf.matches("memcpy(").count(), 1, "{leaf}");
    let instrumentation = r#"
#include <stddef.h>
#include <string.h>
static size_t retained_leaf_calls, retained_leaf_copies;
static void record_leaf_copy(void* output, const void* input, size_t size) {
    ++retained_leaf_copies;
    memcpy(output, input, size);
}
"#;
    format!(
        "{instrumentation}{before}++retained_leaf_calls;\n{marker}{}\nreturn 0;{after}",
        leaf.replace("memcpy(", "record_leaf_copy("),
    )
}
