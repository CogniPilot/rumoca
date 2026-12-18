use super::deferred_seed::passes;
use super::*;
use solve::{SolveConversionOperator, SolveProgramConstructionError, SolveScalarType, SolveValue};

fn fixture(negative: bool, update: bool) -> solve::SolvePureCallTable {
    let profile = profile();
    let boolean = solve::SolveValueType::scalar(SolveScalarType::Boolean);
    let real = solve::SolveValueType::scalar(SolveScalarType::real(profile));
    let at = span(1940);
    solve::SolvePureCallTable::construct(profile, |table| {
        table.add_owner(
            identity(1940),
            vec![boolean],
            vec![solve::SolvePureCallOutput::result(real.clone())],
            at,
            |builder, input, output| {
                let condition = builder.load(input[0], at)?;
                let data = if negative {
                    let zero = builder.constant(SolveValue::real(profile, -0.0), at)?;
                    builder.fill(zero, vec![32], at)?
                } else {
                    let zero = builder.constant(SolveValue::integer(profile, 0).unwrap(), at)?;
                    let filled = builder.fill(zero, vec![32], at)?;
                    builder.convert(SolveConversionOperator::IntegerToReal, filled, at)?
                };
                let data = if update {
                    let index = builder.constant(SolveValue::integer(profile, 1).unwrap(), at)?;
                    let value = builder.constant(SolveValue::real(profile, 7.0), at)?;
                    builder.update_element(data, value, &[index], at)?
                } else {
                    data
                };
                let result = builder.conditional(
                    condition,
                    &[data],
                    vec![real],
                    at,
                    |branch, inputs, outputs| element(branch, inputs, outputs, 0),
                    |branch, inputs, outputs| element(branch, inputs, outputs, 31),
                )?;
                builder.store(output[0], result[0], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn element<'a>(
    builder: &mut solve::TypedProgramBuilder<'a>,
    inputs: &[solve::ProgramSlot<'a>],
    outputs: &[solve::ProgramSlot<'a>],
    index: u32,
) -> Result<(), SolveProgramConstructionError> {
    let at = span(1941);
    let data = builder.load(inputs[0], at)?;
    let result = builder.project_element(data, vec![index], at)?;
    builder.store(outputs[0], result, at)
}

#[test]
fn borrowed_zero_tensor_preserves_negative_zero_and_mutable_storage() {
    for (negative, update) in [(false, false), (true, false), (false, true)] {
        let table = fixture(negative, update);
        let mut source = render(&table);
        assert_eq!(
            source.contains("[32]={0};"),
            !negative && !update,
            "{source}"
        );
        assert_eq!(source.contains("widened_fill"), update, "{source}");
        source.push_str(&format!(
            r#"
int main(void) {{
    for (double condition = 0; condition <= 1; condition++) {{
        const double* inputs[] = {{&condition}};
        double value = 1.0;
        assert(rumoca_scalar_pure_0(inputs, &value, NULL) == 0);
        assert(value == (condition ? {}.0 : 0.0) && !!signbit(value) == {});
    }}
    return 0;
}}
"#,
            if update { 7 } else { 0 },
            u8::from(negative)
        ));
        super::super::assertion_carrier::compile_and_execute(&source);
    }
}

fn render(table: &solve::SolvePureCallTable) -> String {
    let mut env = crate::codegen::create_environment();
    env.add_template("zero_storage", EMIT).unwrap();
    let mut families = PureCallFamilies::new(table).unwrap();
    families
        .link_demands(table, [], Default::default())
        .unwrap();
    env.get_template("zero_storage")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap()
}

fn identity_carry_fixture() -> solve::SolvePureCallTable {
    let profile = profile();
    let real = SolveScalarType::real(profile);
    let tensor = solve::SolveValueType::tensor(real, vec![32]).unwrap();
    let scalar = solve::SolveValueType::scalar(real);
    let at = span(1942);
    solve::SolvePureCallTable::construct(profile, |table| {
        let alias = table.add_owner(
            identity(1942),
            vec![tensor.clone()],
            vec![solve::SolvePureCallOutput::result(tensor)],
            at,
            |b, inputs, outputs| {
                let input = b.load(inputs[0], at)?;
                b.store(outputs[0], input, at)
            },
        )?;
        table.add_owner(
            identity(1943),
            vec![],
            vec![
                solve::SolvePureCallOutput::result(scalar.clone()),
                solve::SolvePureCallOutput::result(scalar),
            ],
            at,
            |b, _, outputs| {
                let zero = b.constant(SolveValue::real(profile, 0.0), at)?;
                let original = b.fill(zero, vec![32], at)?;
                let initial = b.call(alias, &[original], at)?[0];
                let advanced = b.fold(passes(1), &[initial], &[], at, |r, args, _, _, out| {
                    let carry = r.load(args[0], at)?;
                    let index = r.constant(SolveValue::integer(profile, 1).unwrap(), at)?;
                    let replacement = r.constant(SolveValue::real(profile, 9.0), at)?;
                    let changed = r.update_element(carry, replacement, &[index], at)?;
                    r.store(out[0], changed, at)
                })?[0];
                let observed = b.call(alias, &[original], at)?[0];
                let changed = b.project_element(advanced, vec![0], at)?;
                let unchanged = b.project_element(observed, vec![0], at)?;
                b.store(outputs[0], changed, at)?;
                b.store(outputs[1], unchanged, at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn identity_result_used_as_a_fold_carry_does_not_write_through_static_zero() {
    let mut source = render(&identity_carry_fixture());
    assert!(source.contains("[32]={0};"), "{source}");
    source.push_str(
        r#"
int main(void) {
    const double* arguments[] = {NULL};
    double output[2];
    assert(rumoca_scalar_pure_1(arguments, output, NULL) == 0);
    assert(output[0] == 9.0 && output[1] == 0.0);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute(&source);
}
