//! Execute generated C with an incoming array that is also a read-only capture.
use super::*;
mod assigned_payloads;
mod coexisting;
mod consumed;
mod cursor;
mod deferred_seed;
mod direct;
mod early_publication;
mod grouped_prefix;
mod integer_deployment;
mod limits;
mod linked_indices;
mod matrix_rows;
mod panel_in_place;
mod panel_storage;
mod projection;
mod retained;
mod row_updates;
mod tensor_publication;
mod windows;
mod zero_storage;

/// The registers a transition names as the caller's carry `out[output]`,
/// each with its whole array type so `sizeof` is the carry's extent.
fn carry_registers_in_place(source: &str, output: usize) -> usize {
    let carry = format!("])RMC_TYPED_OUTPUT(out[{output}], double))) /* caller carry */");
    source
        .lines()
        .filter(|line| line.starts_with("#define r") && line.ends_with(&carry))
        .count()
}

/// The array the fold body edits: the read-only capture, or the carried one.
fn edited_array<T>(use_capture: bool, original: T, old: T) -> T {
    if use_capture { original } else { old }
}

fn scatter(use_capture: bool, last: i64) -> solve::SolvePureCallTable {
    let ty =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(profile()), vec![4]).unwrap();
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: last,
            step: 1,
        }],
    };
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1500),
            vec![ty.clone()],
            vec![solve::SolvePureCallOutput::result(ty)],
            span(1),
            |b, inputs, outputs| {
                let start = b.load(inputs[0], span(2))?;
                let result = b.fold(
                    domain,
                    &[start],
                    &[start],
                    span(3),
                    |b, carried, captures, binders, out| {
                        let old = b.load(carried[0], span(4))?;
                        let original = b.load(captures[0], span(5))?;
                        let i = b.load(binders[0], span(6))?;
                        let x = b.project_element_dynamic(original, &[i], span(7))?;
                        let value = b.unary(solve::SolveUnaryOperator::Negate, x, span(8))?;
                        let updated = b.update_element(
                            edited_array(use_capture, original, old),
                            value,
                            &[i],
                            span(9),
                        )?;
                        b.store(out[0], updated, span(10))
                    },
                )?;
                b.store(outputs[0], result[0], span(11))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

const EMIT: &str = r#"{% from "fmi-typed-functions.jinja" import functions, function_prototypes %}
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
#include <stddef.h>
#include <string.h>
#include <math.h>
#define RMC_API
typedef struct ModelInstance ModelInstance;
{{ function_prototypes(table) }}
{{ functions(table) }}
"#;

#[test]
fn scatter_updates_only_the_carried_array_after_a_successful_pass() {
    for (capture, last) in [(false, 4), (true, 4), (false, 5)] {
        let table = scatter(capture, last);
        let mut families = PureCallFamilies::new(&table).unwrap();
        families
            .link_demands(&table, [], Default::default())
            .unwrap();
        let mut env = super::super::super::create_environment();
        env.add_template("fold_test", EMIT).unwrap();
        let mut source = env
            .get_template("fold_test")
            .unwrap()
            .render(minijinja::context! { table => families.owners_value() })
            .unwrap();
        assert_eq!(source.contains("delta->index=index"), !capture);
        assert_eq!(source.contains("]>4) return 1;"), last > 4, "{source}",);
        source.push_str(&format!(
            r#"
int main(void) {{
    double original[]={{2,3,5,7}}, out[]={{31,32,33,34}};
    const double* inputs[]={{original}};
    int status=rumoca_scalar_pure_0(inputs,out,NULL);
    assert((status!=0)=={fault});
    double expected[]={{{expected}}};
    double saved[]={{2,3,5,7}};
    assert(memcmp(expected,out,sizeof(out))==0);
    assert(memcmp(saved,original,sizeof(saved))==0);
    return 0;
}}
"#,
            fault = i32::from(last > 4),
            expected = if last > 4 {
                "31,32,33,34"
            } else if capture {
                "2,3,5,-7"
            } else {
                "-2,-3,-5,-7"
            }
        ));
        super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
    }
}

#[test]
fn slice_edits_preserve_other_cells_and_the_incoming_array() {
    for (use_view, width) in [(false, 2), (true, 2), (true, 3)] {
        check_slice_edit(use_view, width);
    }
}

fn check_slice_edit(use_view: bool, width: u32) {
    let ty =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(profile()), vec![8]).unwrap();
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: 1,
            step: 1,
        }],
    };
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1500),
            vec![ty.clone()],
            vec![solve::SolvePureCallOutput::result(ty)],
            span(1),
            |b, inputs, outputs| {
                let start = b.load(inputs[0], span(2))?;
                let result = b.fold(domain, &[start], &[], span(3), |b, carries, _, _, out| {
                    let old = b.load(carries[0], span(4))?;
                    let updated = replace_slice(b, old, width, use_view)?;
                    b.store(out[0], updated, span(7))
                })?;
                b.store(outputs[0], result[0], span(8))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = super::super::super::create_environment();
    env.add_template("fold_test", EMIT).unwrap();
    let mut source = env
        .get_template("fold_test")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert_eq!(source.contains("RmcFoldSpan delta0"), width <= 2);
    source.push_str(
        r#"
int main(void) {
    double input[]={0,1,2,3,4,5,6,7}, saved[]={0,1,2,3,4,5,6,7};
    double result[8], expected[]={0,1,1,2,LAST,5,6,7};
    assert(rumoca_scalar_pure_0((const double*[]){input},result,NULL)==0);
    assert(memcmp(result,expected,sizeof(result))==0);
    assert(memcmp(input,saved,sizeof(input))==0);
    return 0;
}
"#,
    );
    super::assertion_carrier::compile_and_execute_with_flags(
        &source.replace("LAST", if width == 2 { "4" } else { "3" }),
        &["-O2"],
    );
}

fn replace_slice<'program>(
    b: &mut solve::TypedProgramBuilder<'program>,
    old: solve::ProgramRegister<'program>,
    width: u32,
    use_view: bool,
) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
    let source = b.project_slice(old, vec![1], vec![width], span(5))?;
    if use_view {
        let axis = solve::ProgramTensorViewAxis::Span {
            origin: 2,
            extent: width,
        };
        b.update_view(old, source, &[axis], span(6))
    } else {
        b.update_slice(old, source, vec![2], span(6))
    }
}

#[test]
fn multiple_carries_read_the_incoming_arrays_before_publishing_edits() {
    for last in [3, 4] {
        let families = PureCallFamilies::new(&two_carries(last)).unwrap();
        let mut env = super::super::super::create_environment();
        env.add_template("fold_test", EMIT).unwrap();
        let mut source = env
            .get_template("fold_test")
            .unwrap()
            .render(minijinja::context! { table => families.owners_value() })
            .unwrap();
        assert!(source.contains("RmcFoldEdit delta0[1]"));
        assert!(source.contains("RmcFoldEdit delta1[1]"));
        source.push_str(&format!(
            r#"
int main(void) {{
    double left[]={{2,3,5,7}}, right[]={{11,13,17,19}}, out[8]={{0}};
    double expected[8]={{{expected}}};
    int status=rumoca_scalar_pure_0((const double*[]){{left,right}},out,NULL);
    assert((status!=0)=={fault});
    assert(memcmp(out,expected,sizeof(out))==0);
    assert(memcmp(left,(double[]){{2,3,5,7}},sizeof(left))==0);
    assert(memcmp(right,(double[]){{11,13,17,19}},sizeof(right))==0);
    return 0;
}}
"#,
            fault = i32::from(last == 4),
            expected = if last == 4 { "0" } else { "11,2,3,7,11,2,3,5" },
        ));
        super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
    }
}

fn two_carries(last: i64) -> solve::SolvePureCallTable {
    let ty =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(profile()), vec![4]).unwrap();
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: last,
            step: 1,
        }],
    };
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1500),
            vec![ty.clone(); 2],
            vec![solve::SolvePureCallOutput::result(ty); 2],
            span(1),
            |b, inputs, outputs| {
                let initial = [b.load(inputs[0], span(2))?, b.load(inputs[1], span(2))?];
                let result = b.fold(
                    domain,
                    &initial,
                    &[],
                    span(3),
                    |b, carries, _, binders, out| {
                        let left = b.load(carries[0], span(4))?;
                        let right = b.load(carries[1], span(4))?;
                        let i = b.load(binders[0], span(5))?;
                        let left_value = b.project_element_dynamic(left, &[i], span(6))?;
                        let right_value = b.project_element_dynamic(right, &[i], span(6))?;
                        let new_left = b.update_element(left, right_value, &[i], span(7))?;
                        let one =
                            b.constant(solve::SolveValue::integer(profile(), 1).unwrap(), span(8))?;
                        let j = b.binary(solve::SolveBinaryOperator::Add, i, one, span(8))?;
                        let new_right = b.update_element(right, left_value, &[j], span(9))?;
                        b.store(out[0], new_left, span(10))?;
                        b.store(out[1], new_right, span(10))
                    },
                )?;
                for (output, value) in outputs.iter().zip(result) {
                    b.store(*output, value, span(11))?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn sparse_writes_forward_same_coordinate_reads_and_preserve_order() {
    for same_coordinate in [true, false] {
        let families = PureCallFamilies::new(&write_chain(same_coordinate)).unwrap();
        let mut env = super::super::super::create_environment();
        env.add_template("fold_test", EMIT).unwrap();
        let mut source = env
            .get_template("fold_test")
            .unwrap()
            .render(minijinja::context! { table => families.owners_value() })
            .unwrap();
        assert_eq!(source.contains("RmcFoldEdit delta0[2]"), same_coordinate);
        source.push_str(&format!(
            r#"
int main(void) {{
    double input[]={{1,2,3,4,5,6,7,8}}, out[8]={{0}};
    double expected[]={{1,{second},3,4,5,6,7,8}};
    assert(rumoca_scalar_pure_0((const double*[]){{input}},out,NULL)==0);
    assert(memcmp(out,expected,sizeof(out))==0);
    assert(input[1]==2);
    return 0;
}}
"#,
            second = if same_coordinate { 2 } else { -3 },
        ));
        super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
    }
}

fn write_chain(same_coordinate: bool) -> solve::SolvePureCallTable {
    let ty =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(profile()), vec![8]).unwrap();
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 2,
            upper: 2,
            step: 1,
        }],
    };
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1501),
            vec![ty.clone()],
            vec![solve::SolvePureCallOutput::result(ty)],
            span(1),
            |b, inputs, outputs| {
                let initial = b.load(inputs[0], span(2))?;
                let result = b.fold(
                    domain,
                    &[initial],
                    &[],
                    span(3),
                    |b, carry, _, binders, out| {
                        let array = b.load(carry[0], span(4))?;
                        let i = b.load(binders[0], span(5))?;
                        let cell = b.project_element_dynamic(array, &[i], span(6))?;
                        let negated = b.unary(solve::SolveUnaryOperator::Negate, cell, span(7))?;
                        let first = b.update_element(array, negated, &[i], span(8))?;
                        let other =
                            b.constant(solve::SolveValue::integer(profile(), 3).unwrap(), span(9))?;
                        let read_index = [other, i][usize::from(same_coordinate)];
                        let value = b.project_element_dynamic(first, &[read_index], span(10))?;
                        let result = b.unary(solve::SolveUnaryOperator::Negate, value, span(11))?;
                        let final_array = b.update_element(first, result, &[i], span(12))?;
                        b.store(out[0], final_array, span(13))
                    },
                )?;
                b.store(outputs[0], result[0], span(14))
            },
        )?;
        Ok(())
    })
    .unwrap()
}
