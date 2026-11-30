use super::*;
use solve::{ProgramTensorViewAxis, SolveBinaryOperator as Binary};

#[derive(Clone, Copy)]
enum Mode {
    AddendFirst,
    ProductFirst,
    SharedProduct,
    OverwrittenOperand,
}

fn chain(table: &mut Builder, key: u64, mode: Mode) -> Owner {
    let math = table.arithmetic();
    let real = solve::SolveScalarType::real(math);
    let tensor = |shape: &[u32]| solve::SolveValueType::tensor(real, shape.to_vec()).unwrap();
    let input = vec![
        tensor(&[2, 3]),
        tensor(&[3, 4]),
        tensor(&[2, 4, 2]),
        tensor(&[2, 2]),
        solve::SolveValueType::scalar(solve::SolveScalarType::integer(math)),
    ];
    let mut result = vec![solve::SolvePureCallOutput::result(tensor(&[2, 2]))];
    match mode {
        Mode::SharedProduct => result.push(solve::SolvePureCallOutput::result(tensor(&[2, 4]))),
        Mode::OverwrittenOperand => {
            result.push(solve::SolvePureCallOutput::result(tensor(&[2, 3])))
        }
        _ => {}
    }
    let at = span(1690);
    table.add_owner(identity(key), input, result, at, |b, inputs, outputs| {
        let raw = b.load(inputs[0], at)?;
        let left = b.unary(solve::SolveUnaryOperator::Negate, raw, at)?;
        let middle = b.load(inputs[1], at)?;
        let first = b.matrix_multiply(left, middle, at)?;
        let other = match mode {
            Mode::SharedProduct => Some(first),
            Mode::OverwrittenOperand => {
                let ix = b.constant(solve::SolveValue::integer(math, 1).unwrap(), at)?;
                let replacement = b.constant(solve::SolveValue::real(math, 42.0), at)?;
                Some(b.update_element(left, replacement, &[ix, ix], at)?)
            }
            _ => None,
        };
        let array = b.load(inputs[2], at)?;
        let index = b.load(inputs[4], at)?;
        let right = b.project_view(
            array,
            &[
                ProgramTensorViewAxis::Index(index),
                ProgramTensorViewAxis::Span {
                    origin: 0,
                    extent: 4,
                },
                ProgramTensorViewAxis::Span {
                    origin: 0,
                    extent: 2,
                },
            ],
            at,
        )?;
        let second = b.matrix_multiply(first, right, at)?;
        let addend = b.load(inputs[3], at)?;
        let value = if matches!(mode, Mode::AddendFirst) {
            b.binary(Binary::Add, addend, second, at)?
        } else {
            b.binary(Binary::Add, second, addend, at)?
        };
        b.store(outputs[0], value, at)?;
        if let Some(other) = other {
            b.store(outputs[1], other, at)?;
        }
        Ok(())
    })
}

#[test]
fn fused_matrix_rows_preserve_rounded_order_and_checked_reads() {
    for format in [
        solve::SolveRealFormat::Binary32,
        solve::SolveRealFormat::Binary64,
    ] {
        let arithmetic =
            solve::SolveArithmeticProfile::construct(format, solve::SolveIntegerDomain::FULL);
        let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
            chain(table, 1690, Mode::AddendFirst)?;
            chain(table, 1691, Mode::ProductFirst)?;
            chain(table, 1692, Mode::SharedProduct)?;
            chain(table, 1693, Mode::OverwrittenOperand)?;
            Ok(())
        })
        .unwrap();
        let families = PureCallFamilies::new(&table).unwrap();
        let mut env = crate::codegen::create_environment();
        env.add_template("matrix_chain", EMIT).unwrap();
        let mut source = env
            .get_template("matrix_chain")
            .unwrap()
            .render(minijinja::context! { table => families.owners_value() })
            .unwrap();
        assert_eq!(source.matches("row_values[4];").count(), 4);
        source.push_str(
            r#"
int main(void) {
    double left[]={16777216.0, 1.0, -16777216.0, -2.0, 3.0, -5.0};
    double middle[]={1,2,3,4,1,3,2,4,1,2,3,4};
    double right[]={2,3,5,7,11,13,17,19,23,29,31,37,41,43,47,53};
    double addend[]={-0.0, 1.0, -2.0, 3.0}, index=2.0;
    const double* args[]={left,middle,right,addend,&index};
    double expected[12], out[10];
    assert(rumoca_scalar_pure_2(args,expected,NULL)==0);
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(memcmp(out,expected,4*sizeof(double))==0);
    assert(rumoca_scalar_pure_1(args,out,NULL)==0);
    assert(memcmp(out,expected,4*sizeof(double))==0);
    assert(rumoca_scalar_pure_3(args,out,NULL)==0);
    assert(memcmp(out,expected,4*sizeof(double))==0 && out[4]==42.0);
    index=3.0;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    assert(memcmp(out,expected,4*sizeof(double))==0);
    return 0;
}
"#,
        );
        let width = match format {
            solve::SolveRealFormat::Binary32 => "-DRMC_FMI_CALL_REAL_BITS=32",
            solve::SolveRealFormat::Binary64 => "-DRMC_FMI_CALL_REAL_BITS=64",
        };
        super::super::assertion_carrier::compile_and_execute_with_flags(
            &source,
            &["-O2", "-ffp-contract=off", width],
        );
        super::super::assertion_carrier::compile_and_execute_with_flags(
            &source,
            &["-O2", "-ffp-contract=off", width, "-DRMC_CUDA_NUMERIC_LANE"],
        );
    }
}
