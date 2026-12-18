use super::*;
use solve::{SolveBinaryOperator as Binary, SolveCompareOperator as Compare, SolveValue};

#[derive(Clone, Copy)]
enum Body {
    Ordered,
    DifferentPairs,
    FailsAtOne,
}

fn input_types() -> Vec<solve::SolveValueType> {
    let array =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(profile()), vec![4]).unwrap();
    vec![
        array.clone(),
        array,
        solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile())),
        solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
    ]
}

fn result_types() -> Vec<solve::SolvePureCallOutput> {
    vec![
        solve::SolvePureCallOutput::result(solve::SolveValueType::scalar(
            solve::SolveScalarType::real(profile()),
        )),
        solve::SolvePureCallOutput::assertion_predicate_at_level(solve::SolveAssertionLevel::Error),
    ]
}

fn grouped_dot(table: &mut Builder, body: Body) -> Owner {
    let at = span(1900);
    table.add_owner(
        identity(1900),
        input_types(),
        result_types(),
        at,
        |b, input, output| {
            let left = b.load(input[0], at)?;
            let right = b.load(input[1], at)?;
            let count = b.load(input[2], at)?;
            let start = b.load(input[3], at)?;
            let zero_count = b.constant(SolveValue::integer(profile(), 0).unwrap(), at)?;
            let one_count = b.constant(SolveValue::integer(profile(), 1).unwrap(), at)?;
            let minimum = b.compare(Compare::GreaterEqual, count, zero_count, at)?;
            let maximum = b.compare(
                if matches!(body, Body::FailsAtOne) {
                    Compare::Less
                } else {
                    Compare::LessEqual
                },
                count,
                one_count,
                at,
            )?;
            let valid = b.binary(Binary::And, minimum, maximum, at)?;
            let assertion = b.assertion_output(1, at)?;
            b.check_assertion(assertion, valid, &[], at, |_, _, _| Ok(()))?;
            let products = b.binary(Binary::Multiply, left, right, at)?;
            let zero = b.constant(SolveValue::real(profile(), 0.0), at)?;
            let empty = b.compare(Compare::Equal, count, zero_count, at)?;
            let mut lanes = [zero; 4];
            for (index, lane) in (0_u32..).zip(&mut lanes) {
                let product = b.project_element(products, vec![index], at)?;
                let accumulated = b.binary(Binary::Add, zero, product, at)?;
                let nonempty = b.select(start, accumulated, product, at)?;
                *lane = b.select(empty, zero, nonempty, at)?;
            }
            let [a, b1, c, d] = lanes;
            let (left, right) = if matches!(body, Body::DifferentPairs) {
                (b1, c)
            } else {
                (c, b1)
            };
            let first = b.binary(Binary::Add, a, left, at)?;
            let second = b.binary(Binary::Add, right, d, at)?;
            let result = b.binary(Binary::Add, first, second, at)?;
            b.store(output[0], result, at)?;
            b.store(output[1], valid, at)
        },
    )
}

fn caller(
    table: &mut Builder,
    callee: solve::SolvePureCallOwnerId,
    groups: Option<i64>,
    base: u64,
) -> Owner {
    let at = span(1901);
    let mut inputs = input_types();
    if groups.is_some() {
        inputs.remove(2);
    }
    table.add_owner(
        identity(base),
        inputs,
        result_types(),
        at,
        |b, input, output| {
            let left = b.load(input[0], at)?;
            let right = b.load(input[1], at)?;
            let (count, start) = if let Some(groups) = groups {
                (
                    b.constant(SolveValue::integer(profile(), groups).unwrap(), at)?,
                    b.load(input[2], at)?,
                )
            } else {
                (b.load(input[2], at)?, b.load(input[3], at)?)
            };
            let call = b.emit_call(callee, &[left, right, count, start], at)?;
            let assertion = b.assertion_output(1, at)?;
            b.forward_assertion(&call, 1, assertion, at)?;
            let mut result = call.registers()[0];
            if groups.is_none() {
                let one = b.constant(SolveValue::real(profile(), 1.0), at)?;
                result = b.binary(Binary::Add, result, one, at)?;
            }
            b.store(output[0], result, at)?;
            b.store(output[1], call.registers()[1], at)
        },
    )
}

fn emitted_source(body: Body) -> String {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let dot = grouped_dot(table, body)?;
        caller(table, dot, Some(1), 1901)?;
        caller(table, dot, Some(2), 1902)?;
        caller(table, dot, None, 1903)?;
        let wrapper = caller(table, dot, None, 1906)?;
        caller(table, wrapper, Some(1), 1904)?;
        caller(table, wrapper, Some(2), 1905)?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    assert_eq!(families.symbols()[4], 3);
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("grouped_prefix", EMIT).unwrap();
    env.get_template("grouped_prefix")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap()
}

#[test]
fn grouped_prefix_keeps_lane_order_zero_sign_and_generic_faults() {
    let mut source = emitted_source(Body::Ordered);
    assert_eq!(source.matches("double lanes[4]").count(), 2);
    assert!(source.contains("_prefix0("));
    assert!(!emitted_source(Body::DifferentPairs).contains("double lanes[4]"));
    assert!(!emitted_source(Body::FailsAtOne).contains("double lanes[4]"));
    source.push_str(
        r#"
static int observe(void* context, size_t predicate, const void* const captures[], size_t count) {
    (void)captures;
    assert(predicate == 1 && count == 0);
    ++*(int*)context;
    return 0;
}
int main(void) {
    double a[] = {-0.0, -0.0, -0.0, -0.0}, b[] = {1.0, 1.0, 1.0, 1.0};
    bool start = false, valid = false;
    double result = 91.0;
    const void* in[] = {a, b, &start};
    void* out[] = {&result, &valid};
    int observed = 0;
    RmcAssertionObserver observer = {&observed, observe};
    assert(rumoca_pure_1(in, out, &observer) == 0 && valid && signbit(result));
    start = true;
    assert(rumoca_pure_1(in, out, &observer) == 0 && valid && !signbit(result));
    a[0] = 1e16; a[1] = 1.0; a[2] = -1e16; a[3] = 1.0;
    assert(rumoca_pure_1(in, out, &observer) == 0 && result == 2.0 && observed == 0);
    valid = false;
    assert(rumoca_pure_2(in, out, &observer) == 2 && result == 2.0 && !valid && observed == 1);
    assert(rumoca_pure_5(in, out, &observer) == 0 && result == 3.0 && valid && observed == 1);
    valid = false;
    assert(rumoca_pure_6(in, out, &observer) == 2 && result == 3.0 && !valid && observed == 2);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(&source, &[]);
    #[cfg(any(target_arch = "x86", target_arch = "x86_64"))]
    if std::is_x86_feature_detected!("avx") {
        super::super::assertion_carrier::compile_and_execute_with_flags(
            &source,
            &["-mavx", "-mno-fma"],
        );
    }
}
