use super::*;

fn model() -> solve::SolvePureCallTable {
    use rumoca_core::{IndexBinderProvenance, StructuredIndexBinder, StructuredIndexDomain};
    let at = span(310);
    let flag = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let domain = StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: "pass".into(),
            lower: 1,
            upper: 2,
            step: 1,
        }],
    };
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(310),
            vec![vector(), vector(), flag, integer.clone()],
            vec![
                solve::SolvePureCallOutput::result(integer),
                solve::SolvePureCallOutput::result(vector()),
            ],
            at,
            |b, inputs, outputs| {
                let initial = b.load(inputs[0], at)?;
                let scratch = b.load(inputs[1], at)?;
                let choose = b.load(inputs[2], at)?;
                let index = b.load(inputs[3], at)?;
                let zero = b.constant(solve::SolveValue::integer(profile(), 0).unwrap(), at)?;
                let result = b.fold(
                    domain,
                    &[zero, initial],
                    &[scratch, choose, index],
                    at,
                    panel_transition,
                )?;
                // Keep the fold's two destinations in its own frame.
                let count = b.unary(solve::SolveUnaryOperator::Negate, result[0], at)?;
                let values = b.unary(solve::SolveUnaryOperator::Negate, result[1], at)?;
                b.store(outputs[0], count, at)?;
                b.store(outputs[1], values, at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn panel_transition<'p>(
    b: &mut solve::TypedProgramBuilder<'p>,
    carried: &[solve::ProgramSlot<'p>],
    captures: &[solve::ProgramSlot<'p>],
    binders: &[solve::ProgramSlot<'p>],
    out: &[solve::ProgramSlot<'p>],
) -> Result<(), solve::SolveProgramConstructionError> {
    let at = span(310);
    let previous = b.load(carried[1], at)?;
    let scratch = b.load(captures[0], at)?;
    let choose = b.load(captures[1], at)?;
    let index = b.load(captures[2], at)?;
    let number = b.load(binders[0], at)?;
    let count = b.unary(solve::SolveUnaryOperator::Negate, number, at)?;
    let prepared = b.conditional(
        choose,
        &[scratch, index],
        vec![vector()],
        at,
        panel_updates,
        |arm, captures, out| {
            let value = arm.load(captures[0], at)?;
            arm.store(out[0], value, at)
        },
    )?;
    let selected = b.conditional(
        choose,
        &[prepared[0], previous],
        vec![vector()],
        at,
        |arm, captures, out| {
            let value = arm.load(captures[0], at)?;
            arm.store(out[0], value, at)
        },
        |arm, captures, out| {
            let value = arm.load(captures[1], at)?;
            let reversed = arm.unary(solve::SolveUnaryOperator::Negate, value, at)?;
            arm.store(out[0], reversed, at)
        },
    )?;
    b.store(out[0], count, at)?;
    b.store(out[1], selected[0], at)
}

fn panel_updates<'p>(
    arm: &mut solve::TypedProgramBuilder<'p>,
    captures: &[solve::ProgramSlot<'p>],
    out: &[solve::ProgramSlot<'p>],
) -> Result<(), solve::SolveProgramConstructionError> {
    let at = span(310);
    let value = arm.load(captures[0], at)?;
    let index = arm.load(captures[1], at)?;
    let first = arm.constant(solve::SolveValue::integer(profile(), 1).unwrap(), at)?;
    let changed = arm.constant(solve::SolveValue::real(profile(), -7.0), at)?;
    let second = arm.constant(solve::SolveValue::real(profile(), -11.0), at)?;
    let value = arm.update_element(value, changed, &[first], at)?;
    let value = arm.update_element(value, second, &[index], at)?;
    arm.store(out[0], value, at)
}

#[test]
fn forwards_the_tensor_carry_and_preserves_the_fault_boundary() {
    let table = model();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let body = &families.owners()[0]["body"];
    let fold = body["operations"]
        .as_array()
        .unwrap()
        .iter()
        .find(|issued| issued["operation"]["operation"] == "fold")
        .unwrap();
    let transition = &fold["operation"]["transition"]["body"];
    assert_eq!(
        transition["private_staged_call_output"]["caller_output"], 1,
        "fold placement: {fold:#}"
    );
    assert!(
        transition["operations"]
            .as_array()
            .unwrap()
            .iter()
            .any(|issued| { issued["operation"]["if_true"]["body"]["bound_updates"].is_object() })
    );
    let mut environment = crate::codegen::create_environment();
    environment.add_template("panel_storage", EMIT).unwrap();
    let mut source = environment
        .get_template("panel_storage")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert!(source.contains("(void*[]){ out[1], }"), "{source}");
    source.push_str(DRIVER);
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

const DRIVER: &str = r#"
int main(void) {
    double initial[] = {3,5,7}, scratch[] = {8,13,21}, result[] = {0,0,0};
    bool choose = true;
    int64_t count = 0, index = 2;
    const void* inputs[] = {initial,scratch,&choose,&index};
    void* outputs[] = {&count,result};
    assert(rumoca_pure_0(inputs,outputs,NULL) == 0);
    assert(count == 2);
    assert(memcmp(result,(double[]){7,11,-21},sizeof(result)) == 0);
    assert(memcmp(scratch,(double[]){8,13,21},sizeof(scratch)) == 0);
    index = 5;
    count = 42;
    assert(rumoca_pure_0(inputs,outputs,NULL) == 1);
    assert(count == 42);
    assert(memcmp(result,(double[]){7,11,-21},sizeof(result)) == 0);
    choose = false;
    assert(rumoca_pure_0(inputs,outputs,NULL) == 0);
    assert(count == 2);
    assert(memcmp(result,(double[]){-3,-5,-7},sizeof(result)) == 0);
}
"#;
