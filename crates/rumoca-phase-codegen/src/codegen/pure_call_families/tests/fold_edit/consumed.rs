use super::deferred_seed::{choose, passes};
use super::*;
use solve::{
    ProgramRegister, SolveProgramConstructionError, SolveScalarType, SolveUnaryOperator,
    SolveValue, SolveValueType, TypedProgramBuilder,
};

/// How the `elseif` guard of [`update_chain`] treats the carried snapshot
/// it is handed: it rebinds it, reads it, or neither.
#[derive(Clone, Copy)]
struct Guard {
    rebind: bool,
    reads: bool,
}

fn fixture(read_old_value: bool, update: bool, guard: Guard) -> solve::SolvePureCallTable {
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let at = span(1850);
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1850),
            vec![vector(), integer.clone(), boolean, integer.clone(), integer],
            vec![
                solve::SolvePureCallOutput::result(vector()),
                solve::SolvePureCallOutput::result(real.clone()),
            ],
            at,
            |b, input, output| {
                let original = b.load(input[0], at)?;
                let seed = b.unary(SolveUnaryOperator::Negate, original, at)?;
                let captures = input[1..]
                    .iter()
                    .map(|&slot| b.load(slot, at))
                    .collect::<Result<Vec<_>, _>>()?;
                let zero = b.constant(SolveValue::real(profile(), 0.0), at)?;
                let updated = b.fold(
                    passes(2),
                    &[seed, zero],
                    &captures,
                    at,
                    |r, carried, inputs, _, out| {
                        fixture_pass(
                            r,
                            carried,
                            inputs,
                            out,
                            &real,
                            (read_old_value, update, guard),
                        )
                    },
                )?;
                let result = choose(b, captures[1], updated[0], updated[0])?;
                b.store(output[0], result, at)?;
                b.store(output[1], updated[1], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn fixture_pass<'a>(
    r: &mut TypedProgramBuilder<'a>,
    carried: &[solve::ProgramSlot<'a>],
    inputs: &[solve::ProgramSlot<'a>],
    out: &[solve::ProgramSlot<'a>],
    real: &SolveValueType,
    (read_old_value, update, guard): (bool, bool, Guard),
) -> Result<(), SolveProgramConstructionError> {
    let at = span(1850);
    let old = r.load(carried[0], at)?;
    let bound = r.load(inputs[0], at)?;
    let replace = r.load(inputs[1], at)?;
    let probe = r.load(inputs[2], at)?;
    let shift = r.load(inputs[3], at)?;
    let snapshot = guarded_fold(r, old, bound, shift)?;
    let source = if read_old_value { old } else { snapshot };
    let next = if update {
        publish_update(r, replace, snapshot, guard)?
    } else {
        publish(r, replace, snapshot, source)?
    };
    let sample = sample(r, next, probe, real)?;
    r.store(out[0], next, at)?;
    r.store(out[1], sample, at)
}

fn guarded_fold<'a>(
    b: &mut TypedProgramBuilder<'a>,
    seed: ProgramRegister<'a>,
    bound: ProgramRegister<'a>,
    shift: ProgramRegister<'a>,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1851);
    Ok(b.fold_while(
        passes(5),
        &[seed],
        &[bound, shift],
        at,
        |r, _, inputs, binders, out| {
            let index = r.load(binders[0], at)?;
            let stop = r.load(inputs[0], at)?;
            let more = r.compare(solve::SolveCompareOperator::NotEqual, index, stop, at)?;
            r.store(out[0], more, at)
        },
        |r, carry, inputs, binders, out| {
            let current = r.load(carry[0], at)?;
            let index = r.load(binders[0], at)?;
            let shift = r.load(inputs[1], at)?;
            let index = r.binary(solve::SolveBinaryOperator::Add, index, shift, at)?;
            let value = r.constant(SolveValue::real(profile(), -1.0), at)?;
            let next = r.update_element(current, value, &[index], at)?;
            r.store(out[0], next, at)
        },
    )?[0])
}

fn publish<'a>(
    b: &mut TypedProgramBuilder<'a>,
    replace: ProgramRegister<'a>,
    updated: ProgramRegister<'a>,
    source: ProgramRegister<'a>,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1851);
    Ok(b.conditional(
        replace,
        &[source, updated],
        vec![vector()],
        at,
        |r, input, out| {
            let source = r.load(input[0], at)?;
            let value = r.unary(SolveUnaryOperator::Negate, source, at)?;
            r.store(out[0], value, at)
        },
        |r, input, out| {
            let updated = r.load(input[1], at)?;
            r.store(out[0], updated, at)
        },
    )?[0])
}

fn publish_update<'a>(
    b: &mut TypedProgramBuilder<'a>,
    replace: ProgramRegister<'a>,
    updated: ProgramRegister<'a>,
    guard: Guard,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1853);
    Ok(b.conditional(
        replace,
        &[updated, replace],
        vec![vector()],
        at,
        |r, input, out| {
            let snapshot = r.load(input[0], at)?;
            let replace = r.load(input[1], at)?;
            let result = update_chain(r, snapshot, replace, guard)?;
            r.store(out[0], result, at)
        },
        |r, input, out| {
            let snapshot = r.load(input[0], at)?;
            r.store(out[0], snapshot, at)
        },
    )?[0])
}

fn update_chain<'a>(
    b: &mut TypedProgramBuilder<'a>,
    updated: ProgramRegister<'a>,
    replace: ProgramRegister<'a>,
    guard: Guard,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1854);
    let first = b.constant(SolveValue::boolean(false), at)?;
    let captures = [updated, replace];
    let guard = b.conditional_arm(
        &captures,
        if guard.rebind { &[0] } else { &[] },
        vec![vector()],
        at,
        |r, input, out| {
            let replace = r.load(input[1], at)?;
            let decision = if guard.reads {
                // Always true: the snapshot holds finite values.
                let snapshot = r.load(input[0], at)?;
                let first = r.project_element(snapshot, vec![0], at)?;
                let floor = r.constant(SolveValue::real(profile(), -1.0e300), at)?;
                let finite = r.compare(solve::SolveCompareOperator::Greater, first, floor, at)?;
                r.binary(solve::SolveBinaryOperator::And, replace, finite, at)?
            } else {
                replace
            };
            out.decide(r, decision, at)?;
            if guard.rebind {
                let snapshot = r.load(input[0], at)?;
                let negated = r.unary(SolveUnaryOperator::Negate, snapshot, at)?;
                out.rebind(r, 0, negated, at)?;
            }
            Ok(())
        },
        |r, input, out| {
            let snapshot = r.load(input[0], at)?;
            let value = r.constant(SolveValue::real(profile(), 17.0), at)?;
            let index = r.constant(SolveValue::integer(profile(), 2).unwrap(), at)?;
            let result = r.update_element(snapshot, value, &[index], at)?;
            r.store(out[0], result, at)
        },
    )?;
    Ok(b.conditional_chain(
        first,
        &captures,
        (vec![guard], vec![vector()]),
        at,
        unchanged_branch,
        unchanged_branch,
    )?[0])
}

fn unchanged_branch<'a>(
    r: &mut TypedProgramBuilder<'a>,
    inputs: &[solve::ProgramSlot<'a>],
    out: &[solve::ProgramSlot<'a>],
) -> Result<(), SolveProgramConstructionError> {
    let at = span(1853);
    let snapshot = r.load(inputs[0], at)?;
    r.store(out[0], snapshot, at)
}

fn sample<'a>(
    b: &mut TypedProgramBuilder<'a>,
    array: ProgramRegister<'a>,
    index: ProgramRegister<'a>,
    real: &SolveValueType,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1852);
    let observe = b.constant(SolveValue::boolean(true), at)?;
    Ok(b.conditional(
        observe,
        &[array, index],
        vec![real.clone()],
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
fn retained_private_carry_is_consumed_only_without_an_old_reader() {
    for (reads_old, update, rebind, guard_reads) in [
        (false, false, false, false),
        (true, false, false, false),
        (false, true, false, false),
        (false, true, true, false),
        (false, true, false, true),
    ] {
        let guard = Guard {
            rebind,
            reads: guard_reads,
        };
        let table = fixture(reads_old, update, guard);
        let mut families = PureCallFamilies::new(&table).unwrap();
        families
            .link_demands(&table, [], Default::default())
            .unwrap();
        let body = &families.owners()[0]["body"];
        let has_publication = body["fold_carry_abis"]["private_staged_host"]["retained"]
            .as_object()
            .into_iter()
            .flat_map(|folds| folds.values())
            .any(|fold| fold["transition"]["publication"].is_object());
        // An update behind an `elseif` guard that only decides, with no
        // reader of the old value, keeps the carry in place along the Direct
        // trace: the arms write the caller's carry and nothing is retained.
        // A guard that reads the carry refuses the trace.
        let in_place = update && !rebind && !reads_old && !guard_reads;
        assert_eq!(has_publication, update && !rebind && !in_place);
        let mut env = crate::codegen::create_environment();
        env.add_template("retained_consumption", EMIT).unwrap();
        let mut source = env
            .get_template("retained_consumption")
            .unwrap()
            .render(minijinja::context! { table => families.owners_value() })
            .unwrap();
        if in_place {
            assert!(!source.contains("retained_inputs"), "{source}");
            assert!(!source.contains("* const carry"), "{source}");
            assert_whole_carry_in_place(&source);
        } else {
            assert_eq!(source.contains("* const carry"), !reads_old, "{source}");
        }
        source.push_str(&format!(
            "#define READS_OLD {}\n#define UPDATE {}\n#define REBIND {}\n",
            i32::from(reads_old),
            i32::from(update),
            i32::from(rebind),
        ));
        source.push_str(
            r#"
int main(void) {
    double input[] = {2,3,5}, out[4];
    double bound=2, replace=0, probe=1, shift=0;
    const double* args[]={input,&bound,&replace,&probe,&shift};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==-1 && out[1]==-3 && out[2]==-5 && out[3]==-1);
    replace=1;
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==(UPDATE ? (REBIND ? 1 : -1) : (READS_OLD ? -2 : 1)));
    assert(out[1]==(UPDATE ? 17 : -3) && out[2]==-5 && out[3]==out[0]);
    probe=4;
    for (size_t i=0;i<4;++i) out[i]=91;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    for (size_t i=0;i<4;++i) assert(out[i]==91);
    assert(input[0]==2 && input[1]==3 && input[2]==5);
    return 0;
}
"#,
        );
        super::super::assertion_carrier::compile_and_execute_with_flags(
            &source,
            &["-O2", "-Wrestrict"],
        );
    }
}

/// The transition names the caller's carry, `out[0]`, as a register of its
/// whole array type, so `sizeof` of that register is the carry's extent.
fn assert_whole_carry_in_place(source: &str) {
    let carry = "(*((double (*)[3])RMC_TYPED_OUTPUT(out[0], double))) /* caller carry */";
    let define = source
        .lines()
        .find(|line| line.starts_with("#define r") && line.ends_with(carry))
        .unwrap_or_else(|| panic!("the carry is written in place in out[0]:\n{source}"));
    let register = define
        .trim_start_matches("#define ")
        .split(' ')
        .next()
        .unwrap();
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &format!(
            "#include <assert.h>\n#define RMC_TYPED_OUTPUT(pointer, type) (pointer)\n\
             int main(void) {{\n    double carry[3] = {{0}};\n    void* const out[] = {{carry}};\n\
             {define}\n    assert(sizeof({register}) == sizeof(carry));\n    \
             assert(&{register}[0] == &carry[0]);\n    return 0;\n}}\n"
        ),
        &["-O2"],
    );
}
