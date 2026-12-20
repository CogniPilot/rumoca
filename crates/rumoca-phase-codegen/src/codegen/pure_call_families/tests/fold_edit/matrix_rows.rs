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

fn product(table: &mut Builder, key: u64, shapes: [&[u32]; 3]) -> Owner {
    let [left, right, result] = shapes;
    let real = solve::SolveScalarType::real(table.arithmetic());
    let tensor = |shape: &[u32]| solve::SolveValueType::tensor(real, shape.to_vec()).unwrap();
    let at = span(usize::try_from(key).unwrap());
    let input = vec![tensor(left), tensor(right)];
    let output = vec![solve::SolvePureCallOutput::result(tensor(result))];
    table.add_owner(identity(key), input, output, at, |b, inputs, outputs| {
        let left = b.load(inputs[0], at)?;
        let right = b.load(inputs[1], at)?;
        let product = b.matrix_multiply(left, right, at)?;
        b.store(outputs[0], product, at)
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
        // The completed-row kernel is a device form; the host keeps the
        // ordinary products, whose rounded results the driver below checks.
        assert_eq!(source.matches("row_values[4];").count(), 0);
        let device = env
            .render_str(
                &EMIT.replace("functions(table)", "functions(table, device=true)"),
                minijinja::context! { table => families.owners_value() },
            )
            .unwrap();
        assert_eq!(device.matches("row_values[4];").count(), 4);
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
        // The four-lane tile, where the host can run it.
        #[cfg(target_arch = "x86_64")]
        if std::arch::is_x86_feature_detected!("avx") {
            super::super::assertion_carrier::compile_and_execute_with_flags(
                &source,
                &["-O2", "-ffp-contract=off", width, "-mavx"],
            );
        }
    }
}

/// The printed product sums each element's products in `k` order from zero,
/// as a dot product does, whatever loop order it uses to get there.
#[test]
fn matrix_product_sums_each_element_in_inner_order() {
    for format in [
        solve::SolveRealFormat::Binary32,
        solve::SolveRealFormat::Binary64,
    ] {
        let arithmetic =
            solve::SolveArithmeticProfile::construct(format, solve::SolveIntegerDomain::FULL);
        // A matrix right operand, then a vector one (a column of dot products).
        let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
            product(table, 1694, [&[3, 5], &[5, 4], &[3, 4]])?;
            product(table, 1695, [&[3, 5], &[5], &[3]])?;
            // A tile of four rows and two vector widths, then edge rows and a column.
            product(table, 1696, [&[6, 5], &[5, 9], &[6, 9]])?;
            Ok(())
        })
        .unwrap();
        let families = PureCallFamilies::new(&table).unwrap();
        let mut env = crate::codegen::create_environment();
        env.add_template("matrix_product", EMIT).unwrap();
        let mut source = env
            .get_template("matrix_product")
            .unwrap()
            .render(minijinja::context! { table => families.owners_value() })
            .unwrap();
        source.push_str(match format {
            solve::SolveRealFormat::Binary32 => "\n#define REFERENCE float\n",
            solve::SolveRealFormat::Binary64 => "\n#define REFERENCE double\n",
        });
        source.push_str(
            r#"
int main(void) {
    /* Each row cancels a large pair around small terms, so any other
       summation order rounds differently. */
    double left[]={
        1e16, 1.0, -1e16, 1.0, 1.0,
        3.0, 1e8, 0.5, -1e8, 0.25,
        -0.0, 16777216.0, 1.0, -16777216.0, 1.0};
    double right[20];
    for (int k=0; k<20; ++k) right[k]=(k%3==0)?1.0:(k%3==1)?-0.5:2.0;
    const double* args[]={left,right};
    double out[12];
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    for (int i=0; i<3; ++i) for (int j=0; j<4; ++j) {
        REFERENCE sum=0;
        for (int k=0; k<5; ++k) sum+=(REFERENCE)left[i*5+k]*(REFERENCE)right[k*4+j];
        assert((double)sum==out[i*4+j]);
    }
    assert(rumoca_scalar_pure_1(args,out,NULL)==0);
    for (int i=0; i<3; ++i) {
        REFERENCE sum=0;
        for (int k=0; k<5; ++k) sum+=(REFERENCE)left[i*5+k]*(REFERENCE)right[k];
        assert((double)sum==out[i]);
    }
    double wide_left[30], wide_right[45], wide[54];
    for (int k=0; k<30; ++k) wide_left[k]=(k%5==0)?1e16:(k%5==2)?-1e16:0.25*(k%7)-0.5;
    for (int k=0; k<45; ++k) wide_right[k]=(k%3==0)?1.0:(k%3==1)?-0.5:2.0+k;
    const double* wide_args[]={wide_left,wide_right};
    assert(rumoca_scalar_pure_2(wide_args,wide,NULL)==0);
    for (int i=0; i<6; ++i) for (int j=0; j<9; ++j) {
        REFERENCE sum=0;
        for (int k=0; k<5; ++k) sum+=(REFERENCE)wide_left[i*5+k]*(REFERENCE)wide_right[k*9+j];
        assert((double)sum==wide[i*9+j]);
    }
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
    }
}
