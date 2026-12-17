//! The scalar ABI requires the issued owner's complete output range.

use super::*;

fn slice_table() -> solve::SolvePureCallTable {
    let scalar = solve::SolveScalarType::real(profile());
    let matrix = solve::SolveValueType::tensor(scalar, vec![3, 4]).unwrap();
    let replacement = solve::SolveValueType::tensor(scalar, vec![2, 2]).unwrap();
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1200),
            vec![matrix.clone(), replacement],
            vec![
                solve::SolvePureCallOutput::result(matrix.clone()),
                solve::SolvePureCallOutput::result(matrix),
            ],
            span(1200),
            |builder, inputs, outputs| {
                let base = builder.load(inputs[0], span(1201))?;
                let replacement = builder.load(inputs[1], span(1202))?;
                let updated = builder.update_slice(base, replacement, vec![1, 1], span(1203))?;
                builder.store(outputs[0], base, span(1204))?;
                builder.store(outputs[1], updated, span(1205))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

const CONTROL: &str = r#"{% from "fmi-typed-functions.jinja" import functions, function_prototypes %}
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
#include <stddef.h>
#include <string.h>
#include <math.h>
#define RMC_API
typedef struct ModelInstance ModelInstance;
{{ function_prototypes(table, directional) }}
{{ functions(table, directional) }}
int main(void) {
    double base[12], tangent[12];
    for (size_t k=0; k<12; ++k) { base[k]=(double)k+1; tangent[k]=0.125*((double)k+1); }
    double replacement[]={-1,20,30,40}, direction[]={-0.5,0.25,-0.75,1.5};
    double original[12], original_tangent[12];
    memcpy(original,base,sizeof(base)); memcpy(original_tangent,tangent,sizeof(tangent));
    double primal[26], result[50];
    primal[0]=primal[25]=12345; result[0]=result[49]=54321;
    const double* in[]={base,replacement};
    const double* directional_in[]={base,tangent,replacement,direction};
    assert(rumoca_scalar_pure_0(in,primal+1,NULL)==0);
    assert(rumoca_scalar_pure_directional_0(directional_in,result+1,NULL)==0);
    assert(primal[0]==12345 && primal[25]==12345 && result[0]==54321 && result[49]==54321);
    for (size_t k=0; k<12; ++k) {
        double value=base[k], seed=tangent[k];
        for (size_t row=0; row<2; ++row) for (size_t col=0; col<2; ++col) {
            if (k==(row+1)*4+col+1) { value=replacement[row*2+col]; seed=direction[row*2+col]; }
        }
        assert(primal[1+k]==base[k] && primal[13+k]==value);
        assert(result[1+k]==base[k] && result[13+k]==tangent[k]);
        assert(result[25+k]==value && result[37+k]==seed);
    }
    assert(memcmp(base,original,sizeof(base))==0);
    assert(memcmp(tangent,original_tangent,sizeof(tangent))==0);
    assert(rumoca_scalar_pure_0(NULL,NULL,NULL)!=0);
    assert(rumoca_scalar_pure_directional_0(NULL,NULL,NULL)!=0);
    return 0;
}
"#;

#[test]
fn scalar_output_storage_survives_fortify_and_wrapping_pointer_arithmetic() {
    let families = PureCallFamilies::new(&slice_table()).unwrap();
    let mut environment = super::super::super::create_environment();
    environment
        .add_template("scalar_output_storage", CONTROL)
        .unwrap();
    let source = environment
        .get_template("scalar_output_storage")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(), directional => families.directional_value(),
        })
        .unwrap();
    super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &[
            "-O3",
            "-fno-strict-overflow",
            "-U_FORTIFY_SOURCE",
            "-D_FORTIFY_SOURCE=3",
        ],
    );
}

fn add_update_owner(
    table: &mut solve::SolvePureCallTableBuilder,
    preserve_source: bool,
) -> Result<(), solve::SolveProgramConstructionError> {
    let scalar = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()));
    let index = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    table.add_owner(
        identity(1210 + u64::from(preserve_source)),
        vec![vector(), scalar, index],
        vec![solve::SolvePureCallOutput::result(vector())],
        span(1210),
        |b, inputs, outputs| {
            let values = b.load(inputs[0], span(1211))?;
            let value = b.load(inputs[1], span(1212))?;
            let i = b.load(inputs[2], span(1213))?;
            let local = b.unary(solve::SolveUnaryOperator::Negate, values, span(1214))?;
            let updated = b.update_element(local, value, &[i], span(1215))?;
            let output = if preserve_source {
                b.binary(solve::SolveBinaryOperator::Add, updated, local, span(1216))?
            } else {
                b.unary(solve::SolveUnaryOperator::Negate, updated, span(1216))?
            };
            b.store(outputs[0], output, span(1217))
        },
    )?;
    Ok(())
}

fn update_table() -> solve::SolvePureCallTable {
    solve::SolvePureCallTable::construct(profile(), |table| {
        add_update_owner(table, false)?;
        add_update_owner(table, true)
    })
    .unwrap()
}

#[test]
fn a_functional_update_reuses_only_consumed_private_storage() {
    let families = PureCallFamilies::new(&update_table()).unwrap();
    let mut environment = super::super::super::create_environment();
    let source = CONTROL.split("int main(void)").next().unwrap().to_owned()
        + r#"
int main(void) {
    double values[]={2,3,4}, replacement=7, index=2;
    double out[3];
    const double* in[]={values,&replacement,&index};
    assert(rumoca_scalar_pure_0(in,out,NULL)==0 && out[0]==2 && out[1]==-7 && out[2]==4);
    assert(rumoca_scalar_pure_1(in,out,NULL)==0 && out[0]==-4 && out[1]==4 && out[2]==-8);
    index=4;
    assert(rumoca_scalar_pure_0(in,out,NULL)==1 && out[0]==-4 && out[1]==4 && out[2]==-8);
    assert(values[0]==2 && values[1]==3 && values[2]==4);
    return 0;
}
"#;
    environment.add_template("update_storage", &source).unwrap();
    let generated = environment
        .get_template("update_storage")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value(), directional => serde_json::json!([]) })
        .unwrap();
    assert_eq!(generated.matches("#define r4 r3").count(), 1);
    super::assertion_carrier::compile_and_execute_with_flags(&generated, &["-Wrestrict"]);
}

fn binary32_fill_owner(table: &mut Builder, retain_integer_fill: bool) -> Owner {
    let arithmetic = binary32_profile();
    let integer = solve::SolveScalarType::integer(arithmetic);
    let integer_vector = solve::SolveValueType::tensor(integer, vec![128]).unwrap();
    let real_vector =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(arithmetic), vec![128]).unwrap();
    let mut outputs = vec![solve::SolvePureCallOutput::result(real_vector)];
    if retain_integer_fill {
        outputs.push(solve::SolvePureCallOutput::result(integer_vector));
    }
    table.add_owner(
        identity(1220 + u64::from(retain_integer_fill)),
        vec![solve::SolveValueType::scalar(integer)],
        outputs,
        span(1220),
        |builder, input, output| {
            let value = builder.load(input[0], span(1221))?;
            let repeated = builder.fill(value, vec![128], span(1222))?;
            let converted = builder.convert(
                solve::SolveConversionOperator::IntegerToReal,
                repeated,
                span(1223),
            )?;
            builder.store(output[0], converted, span(1224))?;
            if let Some(&original) = output.get(1) {
                builder.store(original, repeated, span(1225))?;
            }
            Ok(())
        },
    )
}

fn binary32_profile() -> solve::SolveArithmeticProfile {
    solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary32,
        solve::SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
    )
}

#[test]
fn widening_a_fill_converts_one_scalar_and_preserves_shared_integer_uses() {
    let table = solve::SolvePureCallTable::construct(binary32_profile(), |table| {
        binary32_fill_owner(table, false)?;
        binary32_fill_owner(table, true)?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let source = CONTROL.split("int main(void)").next().unwrap().to_owned()
        + r#"
int main(void) {
    const int64_t inputs[]={INT64_C(16777217), INT64_C(36028799166447617), INT64_MIN, INT64_MAX};
    for (size_t i=0; i<sizeof(inputs)/sizeof(*inputs); ++i) {
        const void* in[]={&inputs[i]};
        float fused[128], separate[128];
        int64_t original[128];
        assert(rumoca_pure_0(in,(void*[]){fused},NULL)==0);
        assert(rumoca_pure_1(in,(void*[]){separate,original},NULL)==0);
        assert(memcmp(fused,separate,sizeof(fused))==0);
        for (size_t k=0; k<128; ++k) {
            assert(fused[k]==(float)inputs[i]);
            assert(original[k]==inputs[i]);
        }
    }
    return 0;
}
"#;
    let mut environment = super::super::super::create_environment();
    environment.add_template("converted_fill", &source).unwrap();
    let generated = environment
        .get_template("converted_fill")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value(), directional => serde_json::json!([]) })
        .unwrap();
    assert_eq!(generated.matches("int64_t r1[128]").count(), 1);
    assert_eq!(generated.matches("const float widened_fill1=").count(), 1);
    super::assertion_carrier::compile_and_execute_with_flags(
        &generated,
        &["-DRMC_FMI_CALL_REAL_BITS=32"],
    );
}

#[test]
fn the_scalar_call_boundary_rejects_an_integer_it_cannot_represent() {
    let arithmetic = profile();
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(arithmetic));
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(1220),
            vec![integer.clone()],
            vec![solve::SolvePureCallOutput::result(integer)],
            span(1220),
            |builder, input, output| {
                let base = builder.load(input[0], span(1221))?;
                let one = builder.constant(
                    solve::SolveValue::integer(arithmetic, 1).unwrap(),
                    span(1222),
                )?;
                let next =
                    builder.binary(solve::SolveBinaryOperator::Add, base, one, span(1223))?;
                builder.store(output[0], next, span(1224))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut environment = super::super::super::create_environment();
    let source = CONTROL.split("int main(void)").next().unwrap().to_owned()
        + r#"
int main(void) {
    double base=0x1p53, result=7;
    const double* args[]={&base};
    assert(rumoca_scalar_pure_0(args,&result,NULL)==1 && result==7);
    base=0x1p53-1;
    assert(rumoca_scalar_pure_0(args,&result,NULL)==0 && result==0x1p53);
    base=-0x1p63;
    assert(rumoca_scalar_pure_0(args,&result,NULL)==1 && result==0x1p53);
    int64_t exact=INT64_C(9007199254740992), next=0;
    const void* typed_args[]={&exact};
    void* typed_result[]={&next};
    assert(rumoca_pure_0(typed_args,typed_result,NULL)==0 && next==exact+1);
    return 0;
}
"#;
    environment
        .add_template("integer_boundary", &source)
        .unwrap();
    let source = environment
        .get_template("integer_boundary")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(), directional => families.directional_value(),
        })
        .unwrap();
    super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-fsanitize=undefined"],
    );
}

fn conditional_fill_owner(table: &mut Builder) -> Owner {
    let arithmetic = binary32_profile();
    let integer = solve::SolveScalarType::integer(arithmetic);
    let integer_vector = solve::SolveValueType::tensor(integer, vec![128]).unwrap();
    let real =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(arithmetic), vec![128]).unwrap();
    table.add_owner(
        identity(1250),
        vec![
            solve::SolveValueType::scalar(integer),
            solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
        ],
        vec![
            solve::SolvePureCallOutput::result(real.clone()),
            solve::SolvePureCallOutput::result(integer_vector.clone()),
        ],
        span(1250),
        |b, inputs, outputs| {
            let value = b.load(inputs[0], span(1251))?;
            let test = b.load(inputs[1], span(1252))?;
            let fill = b.fill(value, vec![128], span(1253))?;
            let widened = b.convert(
                solve::SolveConversionOperator::IntegerToReal,
                fill,
                span(1254),
            )?;
            let selected = b.conditional(
                test,
                &[widened, fill],
                vec![real, integer_vector],
                span(1255),
                |b, inputs, out| {
                    let real = b.load(inputs[0], span(1256))?;
                    let integer = b.load(inputs[1], span(1257))?;
                    b.store(out[0], real, span(1258))?;
                    b.store(out[1], integer, span(1259))
                },
                |b, inputs, out| {
                    let real = b.load(inputs[0], span(1260))?;
                    let negated = b.unary(solve::SolveUnaryOperator::Negate, real, span(1261))?;
                    let integer = b.load(inputs[1], span(1262))?;
                    b.store(out[0], negated, span(1263))?;
                    b.store(out[1], integer, span(1264))
                },
            )?;
            b.store(outputs[0], selected[0], span(1265))?;
            b.store(outputs[1], selected[1], span(1266))
        },
    )
}

#[test]
fn widening_a_fill_ignores_only_conditional_captures_removed_by_demand() {
    let arithmetic = binary32_profile();
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        let leaf = conditional_fill_owner(table)?;
        table.add_owner(
            identity(1251),
            vec![
                solve::SolveValueType::scalar(solve::SolveScalarType::integer(arithmetic)),
                solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
            ],
            vec![solve::SolvePureCallOutput::result(
                solve::SolveValueType::tensor(solve::SolveScalarType::real(arithmetic), vec![128])
                    .unwrap(),
            )],
            span(1267),
            |b, input, output| {
                let value = b.load(input[0], span(1268))?;
                let test = b.load(input[1], span(1269))?;
                let result = b.call(leaf, &[value, test], span(1270))?;
                b.store(output[0], result[0], span(1271))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let source = CONTROL.split("int main(void)").next().unwrap().to_owned()
        + r#"
int main(void) {
    const int64_t input=INT64_C(36028799166447617);
    for (int i=0; i<2; ++i) {
        const bool test=i!=0;
        const void* in[]={&input,&test};
        float reduced[128], full[128];
        int64_t original[128];
        assert(rumoca_pure_1(in,(void*[]){reduced},NULL)==0);
        assert(rumoca_pure_0(in,(void*[]){full,original},NULL)==0);
        assert(memcmp(reduced,full,sizeof(full))==0);
        for (size_t k=0; k<128; ++k) {
            assert(reduced[k]==(test ? (float)input : -(float)input));
            assert(original[k]==input);
        }
    }
    return 0;
}
"#;
    let mut environment = super::super::super::create_environment();
    environment.add_template("demanded_fill", &source).unwrap();
    let generated = environment
        .get_template("demanded_fill")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value(), directional => serde_json::json!([]) })
        .unwrap();
    let reduced = generated
        .rsplit("int rumoca_pure_0_reads_0(")
        .next()
        .unwrap()
        .split("\nstatic ")
        .next()
        .unwrap();
    assert!(
        reduced.contains("const float widened_fill2="),
        "{generated}"
    );
    assert!(!reduced.contains("int64_t r2[128]"), "{reduced}");
    super::assertion_carrier::compile_and_execute_with_flags(
        &generated,
        &["-DRMC_FMI_CALL_REAL_BITS=32"],
    );
}
