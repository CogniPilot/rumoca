use super::*;
use solve::ProgramTensorViewAxis::{Index, Span as ViewSpan};

fn projections(
    table: &mut Builder,
    update: bool,
) -> Result<(), solve::SolveProgramConstructionError> {
    let real = solve::SolveScalarType::real(profile());
    let matrix = solve::SolveValueType::tensor(real, vec![3, 4]).unwrap();
    let row = solve::SolveValueType::tensor(real, vec![2]).unwrap();
    let column = solve::SolveValueType::tensor(real, vec![3]).unwrap();
    let index = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    table.add_owner(
        identity(if update { 1651 } else { 1650 }),
        vec![matrix, index],
        vec![
            solve::SolvePureCallOutput::result(row),
            solve::SolvePureCallOutput::result(column),
        ],
        span(1650),
        |b, inputs, outputs| {
            let matrix = b.load(inputs[0], span(1651))?;
            let index = b.load(inputs[1], span(1652))?;
            let row = b.project_view(
                matrix,
                &[
                    Index(index),
                    ViewSpan {
                        origin: 1,
                        extent: 2,
                    },
                ],
                span(1653),
            )?;
            let row = if update {
                let first = b.constant(
                    solve::SolveValue::integer(profile(), 1).unwrap(),
                    span(1654),
                )?;
                let replacement =
                    b.constant(solve::SolveValue::real(profile(), 100.0), span(1655))?;
                let changed = b.update_element(row, replacement, &[first], span(1656))?;
                b.unary(solve::SolveUnaryOperator::Negate, changed, span(1657))?
            } else {
                row
            };
            let column = b.project_view(
                matrix,
                &[
                    ViewSpan {
                        origin: 0,
                        extent: 3,
                    },
                    Index(index),
                ],
                span(1658),
            )?;
            b.store(outputs[0], row, span(1659))?;
            b.store(outputs[1], column, span(1660))
        },
    )?;
    Ok(())
}

#[test]
fn contiguous_projection_borrows_checked_input_without_writing_through_it() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        projections(table, false)?;
        projections(table, true)
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("borrowed_projection", EMIT).unwrap();
    let mut source = env
        .get_template("borrowed_projection")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert_eq!(
        source
            .matches("const double* r2=r0+1+(size_t)(r1[0]-1)*4;")
            .count(),
        1
    );
    source.push_str(
        r#"
int main(void) {
    double input[]={1,2,3,4,5,6,7,8,9,10,11,12}, index=2;
    const double* args[]={input,&index};
    double out[5];
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(memcmp(out,(double[]){6,7,2,6,10},sizeof(out))==0);
    assert(rumoca_scalar_pure_1(args,out,NULL)==0);
    assert(memcmp(out,(double[]){-100,-7,2,6,10},sizeof(out))==0);
    assert(input[5]==6);
    index=4;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    assert(memcmp(out,(double[]){-100,-7,2,6,10},sizeof(out))==0);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
