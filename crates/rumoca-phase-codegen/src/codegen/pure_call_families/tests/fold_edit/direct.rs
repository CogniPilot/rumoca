use super::*;

mod conditional;
mod slices;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Snapshot {
    None,
    BeforeWrite,
    SeparateBeforeWrite,
    AfterFold,
    DuringFold,
}

pub(super) fn domain(lower: i64, upper: i64) -> rumoca_core::StructuredIndexDomain {
    rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower,
            upper,
            step: 1,
        }],
    }
}

fn update<'p>(
    builder: &mut solve::TypedProgramBuilder<'p>,
    old: solve::ProgramRegister<'p>,
    index: solve::ProgramRegister<'p>,
    value: f64,
) -> Result<solve::ProgramRegister<'p>, solve::SolveProgramConstructionError> {
    let written = builder.constant(solve::SolveValue::real(profile(), value), span(1601))?;
    builder.update_element(old, written, &[index], span(1602))
}

fn update_inside_fold<'p>(
    builder: &mut solve::TypedProgramBuilder<'p>,
    previous: solve::ProgramRegister<'p>,
    index: solve::ProgramRegister<'p>,
    captures: &[solve::ProgramSlot<'p>],
) -> Result<solve::ProgramRegister<'p>, solve::SolveProgramConstructionError> {
    let Some(&snapshot) = captures.first() else {
        return update(builder, previous, index, 8.0);
    };
    let snapshot = builder.load(snapshot, span(1618))?;
    let one = builder.constant(
        solve::SolveValue::integer(profile(), 1).unwrap(),
        span(1619),
    )?;
    let previous_index =
        builder.binary(solve::SolveBinaryOperator::Subtract, index, one, span(1620))?;
    let saved = builder.project_element_dynamic(snapshot, &[previous_index], span(1621))?;
    builder.update_element(previous, saved, &[index], span(1622))
}

fn transition<'p>(
    builder: &mut solve::TypedProgramBuilder<'p>,
    input: solve::ProgramSlot<'p>,
    output: solve::ProgramSlot<'p>,
    last: i64,
    snapshot: Snapshot,
) -> Result<(), solve::SolveProgramConstructionError> {
    let old = builder.load(input, span(1603))?;
    let first = builder.constant(
        solve::SolveValue::integer(profile(), 1).unwrap(),
        span(1604),
    )?;
    let updated = if matches!(
        snapshot,
        Snapshot::BeforeWrite | Snapshot::SeparateBeforeWrite
    ) {
        let observed = if snapshot == Snapshot::SeparateBeforeWrite {
            builder.load(input, span(1626))?
        } else {
            old
        };
        let before = builder.project_element(observed, vec![0], span(1623))?;
        let negated = builder.unary(solve::SolveUnaryOperator::Negate, before, span(1624))?;
        builder.update_element(old, negated, &[first], span(1625))?
    } else {
        update(builder, old, first, 9.0)?
    };
    let captures = if snapshot == Snapshot::DuringFold {
        vec![updated]
    } else {
        vec![]
    };
    let results = builder.fold(
        domain(2, last),
        &[updated],
        &captures,
        span(1605),
        |b, carried, captures, binders, out| {
            let previous = b.load(carried[0], span(1606))?;
            let index = b.load(binders[0], span(1607))?;
            let next = update_inside_fold(b, previous, index, captures)?;
            b.store(out[0], next, span(1608))
        },
    )?;
    let mut result = results[0];
    if snapshot == Snapshot::AfterFold {
        let again = builder.load(input, span(1609))?;
        let captured = builder.project_element(again, vec![0], span(1610))?;
        let fourth = builder.constant(
            solve::SolveValue::integer(profile(), 4).unwrap(),
            span(1611),
        )?;
        result = builder.update_element(result, captured, &[fourth], span(1612))?;
    }
    builder.store(output, result, span(1613))
}

fn owner(table: &mut Builder, key: u64, last: i64, snapshot: Snapshot) -> Owner {
    let scalar = solve::SolveScalarType::real(profile());
    let array = solve::SolveValueType::tensor(scalar, vec![4]).unwrap();
    table.add_owner(
        identity(key),
        vec![array.clone()],
        vec![solve::SolvePureCallOutput::result(array)],
        span(1614),
        |builder, inputs, outputs| {
            let value = builder.load(inputs[0], span(1615))?;
            let next = builder.fold(
                domain(1, 1),
                &[value],
                &[],
                span(1616),
                |b, carried, _, _, out| transition(b, carried[0], out[0], last, snapshot),
            )?;
            builder.store(outputs[0], next[0], span(1617))
        },
    )
}

#[test]
fn private_nested_fold_updates_preserve_old_reads_and_failed_outputs() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        owner(table, 1600, 3, Snapshot::None)?;
        owner(table, 1601, 3, Snapshot::AfterFold)?;
        owner(table, 1602, 5, Snapshot::None)?;
        owner(table, 1603, 3, Snapshot::BeforeWrite)?;
        owner(table, 1604, 3, Snapshot::DuringFold)?;
        owner(table, 1605, 3, Snapshot::SeparateBeforeWrite)?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("nested_fold_storage", EMIT).unwrap();
    let mut source = env
        .get_template("nested_fold_storage")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert_eq!(source.matches("=(double*)out[0]; (void)r").count(), 8);
    source.push_str(
        r#"
int main(void) {
    double input[]={2,3,5,7}, out[]={31,32,33,34};
    const double* args[]={input};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(memcmp(out,(double[]){9,8,8,7},sizeof(out))==0);
    assert(rumoca_scalar_pure_1(args,out,NULL)==0);
    assert(memcmp(out,(double[]){9,8,8,2},sizeof(out))==0);
    assert(rumoca_scalar_pure_2(args,out,NULL)==1);
    assert(memcmp(out,(double[]){9,8,8,2},sizeof(out))==0);
    assert(rumoca_scalar_pure_3(args,out,NULL)==0);
    assert(memcmp(out,(double[]){-2,8,8,7},sizeof(out))==0);
    assert(rumoca_scalar_pure_4(args,out,NULL)==0);
    assert(memcmp(out,(double[]){9,9,3,7},sizeof(out))==0);
    assert(rumoca_scalar_pure_5(args,out,NULL)==0);
    assert(memcmp(out,(double[]){-2,8,8,7},sizeof(out))==0);
    assert(memcmp(input,(double[]){2,3,5,7},sizeof(input))==0);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
