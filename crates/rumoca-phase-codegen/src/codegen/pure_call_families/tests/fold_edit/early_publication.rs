use super::deferred_seed::passes;
use super::*;
use solve::{
    ProgramRegister, SolveProgramConstructionError, SolveScalarType, SolveUnaryOperator,
    SolveValue, SolveValueType, TypedProgramBuilder,
};

fn fixture() -> solve::SolvePureCallTable {
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let at = span(1840);
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1840),
            vec![vector(), vector(), boolean, integer],
            vec![
                solve::SolvePureCallOutput::result(vector()),
                solve::SolvePureCallOutput::result(vector()),
                solve::SolvePureCallOutput::result(real),
            ],
            at,
            |b, inputs, outputs| {
                let a = b.load(inputs[0], at)?;
                let b0 = b.load(inputs[1], at)?;
                let branch = b.load(inputs[2], at)?;
                let index = b.load(inputs[3], at)?;
                let zero = b.constant(SolveValue::real(profile(), 0.0), at)?;
                let result = b.fold(
                    passes(1),
                    &[a, b0, zero],
                    &[branch, index],
                    at,
                    |r, carries, captures, _, out| {
                        let a = r.load(carries[0], at)?;
                        let b = r.load(carries[1], at)?;
                        let branch = r.load(captures[0], at)?;
                        let index = r.load(captures[1], at)?;
                        let selected = branch_result(r, a, b, branch)?;
                        let late = r.project_element_dynamic(b, &[index], at)?;
                        r.store(out[0], selected[0], at)?;
                        r.store(out[1], selected[1], at)?;
                        r.store(out[2], late, at)
                    },
                )?;
                let a = b.unary(SolveUnaryOperator::Negate, result[0], at)?;
                let b0 = b.unary(SolveUnaryOperator::Negate, result[1], at)?;
                b.store(outputs[0], a, at)?;
                b.store(outputs[1], b0, at)?;
                b.store(outputs[2], result[2], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn branch_result<'a>(
    b: &mut TypedProgramBuilder<'a>,
    a: ProgramRegister<'a>,
    b0: ProgramRegister<'a>,
    branch: ProgramRegister<'a>,
) -> Result<[ProgramRegister<'a>; 2], SolveProgramConstructionError> {
    let at = span(1841);
    let result = b.conditional(
        branch,
        &[a, b0, branch],
        vec![vector(), vector()],
        at,
        |r, inputs, out| {
            let x = r.load(inputs[0], at)?;
            let cond = r.load(inputs[2], at)?;
            let new_x = r.conditional(
                cond,
                &[x],
                vec![vector()],
                at,
                |arm, args, result| {
                    let old = arm.load(args[0], at)?;
                    let negated = arm.unary(SolveUnaryOperator::Negate, old, at)?;
                    arm.store(result[0], negated, at)
                },
                |arm, args, result| {
                    let old = arm.load(args[0], at)?;
                    arm.store(result[0], old, at)
                },
            )?[0];
            r.store(out[0], new_x, at)?;
            r.store(out[1], x, at)
        },
        |r, inputs, out| {
            let x = r.load(inputs[0], at)?;
            let y = r.load(inputs[1], at)?;
            let x = r.unary(SolveUnaryOperator::Abs, x, at)?;
            let y = r.unary(SolveUnaryOperator::Abs, y, at)?;
            r.store(out[0], x, at)?;
            r.store(out[1], y, at)
        },
    )?;
    Ok([result[0], result[1]])
}

#[test]
fn a_dead_incoming_view_can_publish_before_a_later_private_fault() {
    let table = fixture();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("early_fold_publication", EMIT).unwrap();
    let mut source = env
        .get_template("early_fold_publication")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert!(
        source.lines().any(|line| line.starts_with("#define r")
            && line.contains("RMC_TYPED_OUTPUT(out[0], double)"))
    );
    assert!(
        !source.lines().any(|line| line.starts_with("#define r")
            && line.contains("RMC_TYPED_OUTPUT(out[1], double)"))
    );
    source.push_str(
        r#"
int main(void) {
    double first[]={2,3,5}, second[]={7,11,13}, out[7];
    double branch=1, index=3;
    const double* args[]={first,second,&branch,&index};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==2 && out[2]==5 && out[3]==-2 && out[5]==-5 && out[6]==13);
    branch=0;
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==-2 && out[2]==-5 && out[3]==-7 && out[5]==-13 && out[6]==13);
    for (int i=0;i<7;++i) out[i]=99;
    index=4;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    for (int i=0;i<7;++i) assert(out[i]==99);
    assert(first[0]==2 && first[2]==5 && second[0]==7 && second[2]==13);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
