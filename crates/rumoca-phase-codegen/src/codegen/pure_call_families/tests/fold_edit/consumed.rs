use super::deferred_seed::{choose, guarded_fold, passes};
use super::*;
use solve::{
    ProgramRegister, SolveProgramConstructionError, SolveScalarType, SolveUnaryOperator,
    SolveValue, SolveValueType, TypedProgramBuilder,
};

fn fixture(read_old_value: bool) -> solve::SolvePureCallTable {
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
                        let old = r.load(carried[0], at)?;
                        let bound = r.load(inputs[0], at)?;
                        let replace = r.load(inputs[1], at)?;
                        let probe = r.load(inputs[2], at)?;
                        let shift = r.load(inputs[3], at)?;
                        let snapshot = guarded_fold(r, old, bound, shift)?;
                        let source = if read_old_value { old } else { snapshot };
                        let next = publish(r, replace, snapshot, source)?;
                        let sample = sample(r, next, probe, &real)?;
                        r.store(out[0], next, at)?;
                        r.store(out[1], sample, at)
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
    for reads_old in [false, true] {
        let table = fixture(reads_old);
        let mut families = PureCallFamilies::new(&table).unwrap();
        families
            .link_demands(&table, [], Default::default())
            .unwrap();
        let mut env = crate::codegen::create_environment();
        env.add_template("retained_consumption", EMIT).unwrap();
        let mut source = env
            .get_template("retained_consumption")
            .unwrap()
            .render(minijinja::context! { table => families.owners_value() })
            .unwrap();
        assert_eq!(source.contains("* const carry"), !reads_old, "{source}");
        source.push_str(&format!("#define READS_OLD {}\n", i32::from(reads_old)));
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
    assert(out[0]==(READS_OLD ? -2 : 1) && out[1]==-3 && out[2]==-5 && out[3]==out[0]);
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
