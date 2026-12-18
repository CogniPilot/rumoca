use super::*;
use rumoca_core::{IndexBinderProvenance, StructuredIndexBinder, StructuredIndexDomain};
use solve::{ProgramSlot, SolveProgramConstructionError, TypedProgramBuilder};

fn domain() -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: "index".into(),
            lower: 1,
            upper: 2,
            step: 1,
        }],
    }
}

fn model(other_guard: bool) -> solve::SolvePureCallTable {
    let at = span(317);
    let flag = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(317),
            vec![vector(), vector(), flag.clone(), flag, integer.clone()],
            vec![
                solve::SolvePureCallOutput::result(integer),
                solve::SolvePureCallOutput::result(vector()),
            ],
            at,
            |b, inputs, outputs| {
                let initial = b.load(inputs[0], at)?;
                let fallback = b.load(inputs[1], at)?;
                let guard = b.load(inputs[2], at)?;
                let other = b.load(inputs[3], at)?;
                let index = b.load(inputs[4], at)?;
                let zero = b.constant(solve::SolveValue::integer(profile(), 0).unwrap(), at)?;
                let result = b.fold(
                    domain(),
                    &[zero, initial],
                    &[fallback, guard, other, index],
                    at,
                    |r, carry, captures, binders, out| {
                        panel(r, carry, captures, binders, out, other_guard)
                    },
                )?;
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

fn panel<'p>(
    b: &mut TypedProgramBuilder<'p>,
    carry: &[ProgramSlot<'p>],
    captures: &[ProgramSlot<'p>],
    binders: &[ProgramSlot<'p>],
    out: &[ProgramSlot<'p>],
    other_guard: bool,
) -> Result<(), SolveProgramConstructionError> {
    let at = span(317);
    let previous = b.load(carry[1], at)?;
    let fallback = b.load(captures[0], at)?;
    let guard = b.load(captures[1], at)?;
    let continued = if other_guard {
        b.load(captures[2], at)?
    } else {
        guard
    };
    let index = b.load(captures[3], at)?;
    let number = b.load(binders[0], at)?;
    let count = b.unary(solve::SolveUnaryOperator::Negate, number, at)?;
    let prepared = b.conditional(
        guard,
        &[previous, index],
        vec![vector()],
        at,
        update_pair,
        |arm, inputs, out| {
            let unchanged = arm.load(inputs[0], at)?;
            arm.store(out[0], unchanged, at)
        },
    )?;
    let completed = b.fold_while(
        domain(),
        &prepared,
        &[continued],
        at,
        |r, _, captures, _, out| {
            let more = r.load(captures[0], at)?;
            r.store(out[0], more, at)
        },
        update_tail,
    )?;
    let selected = b.conditional(
        guard,
        &[completed[0], fallback],
        vec![vector()],
        at,
        |arm, inputs, out| {
            let value = arm.load(inputs[0], at)?;
            arm.store(out[0], value, at)
        },
        |arm, inputs, out| {
            let value = arm.load(inputs[1], at)?;
            arm.store(out[0], value, at)
        },
    )?;
    b.store(out[0], count, at)?;
    b.store(out[1], selected[0], at)
}

fn update_pair<'p>(
    arm: &mut TypedProgramBuilder<'p>,
    inputs: &[ProgramSlot<'p>],
    out: &[ProgramSlot<'p>],
) -> Result<(), SolveProgramConstructionError> {
    let at = span(317);
    let values = arm.load(inputs[0], at)?;
    let index = arm.load(inputs[1], at)?;
    let first = arm.constant(solve::SolveValue::integer(profile(), 1).unwrap(), at)?;
    let low = arm.constant(solve::SolveValue::real(profile(), -7.0), at)?;
    let high = arm.constant(solve::SolveValue::real(profile(), -11.0), at)?;
    let values = arm.update_element(values, low, &[first], at)?;
    let values = arm.update_element(values, high, &[index], at)?;
    arm.store(out[0], values, at)
}

fn update_tail<'p>(
    arm: &mut TypedProgramBuilder<'p>,
    carry: &[ProgramSlot<'p>],
    _: &[ProgramSlot<'p>],
    _: &[ProgramSlot<'p>],
    out: &[ProgramSlot<'p>],
) -> Result<(), SolveProgramConstructionError> {
    let at = span(317);
    let values = arm.load(carry[0], at)?;
    let index = arm.constant(solve::SolveValue::integer(profile(), 3).unwrap(), at)?;
    let changed = arm.constant(solve::SolveValue::real(profile(), -13.0), at)?;
    let values = arm.update_element(values, changed, &[index], at)?;
    arm.store(out[0], values, at)
}

fn families(other_guard: bool) -> PureCallFamilies {
    let table = model(other_guard);
    let mut result = PureCallFamilies::new(&table).unwrap();
    result.link_demands(&table, [], Default::default()).unwrap();
    result
}

fn plan(families: &PureCallFamilies) -> &serde_json::Value {
    let fold = families.owners()[0]["body"]["operations"]
        .as_array()
        .unwrap()
        .iter()
        .find(|issued| issued["operation"]["operation"] == "fold")
        .unwrap();
    &fold["operation"]["transition"]["body"]["private_in_place_carry"]
}

#[test]
fn checked_guard_reuses_carry_and_preserves_fault_publication() {
    let valid = families(false);
    let plan = plan(&valid);
    let root = plan["root"].as_u64().expect("missing private carry proof");
    let mut environment = crate::codegen::create_environment();
    environment.add_template("in_place_panel", EMIT).unwrap();
    let mut source = environment
        .get_template("in_place_panel")
        .unwrap()
        .render(minijinja::context! { table => valid.owners_value() })
        .unwrap();
    assert!(source.contains(&format!(
        "#define r{root} (*((double (*)[3])RMC_TYPED_OUTPUT(out[1], double)))"
    )));
    source.push_str(DRIVER);
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

#[test]
fn different_continuation_cannot_prove_the_carry_binding() {
    assert!(plan(&families(true)).is_null());
}

const DRIVER: &str = r#"
int main(void) {
    double initial[] = {3,5,7}, fallback[] = {8,13,21}, result[] = {0,0,0};
    bool guard = true, other = false;
    int64_t count = 0, index = 2;
    const void* inputs[] = {initial,fallback,&guard,&other,&index};
    void* outputs[] = {&count,result};
    assert(rumoca_pure_0(inputs,outputs,NULL) == 0);
    assert(count == 2);
    assert(memcmp(result,(double[]){7,11,13},sizeof(result)) == 0);
    assert(memcmp(initial,(double[]){3,5,7},sizeof(initial)) == 0);
    index = 5;
    count = 42;
    assert(rumoca_pure_0(inputs,outputs,NULL) == 1);
    assert(count == 42);
    assert(memcmp(result,(double[]){7,11,13},sizeof(result)) == 0);
    assert(memcmp(initial,(double[]){3,5,7},sizeof(initial)) == 0);
    guard = false;
    assert(rumoca_pure_0(inputs,outputs,NULL) == 0);
    assert(count == 2);
    assert(memcmp(result,(double[]){-8,-13,-21},sizeof(result)) == 0);
}
"#;
