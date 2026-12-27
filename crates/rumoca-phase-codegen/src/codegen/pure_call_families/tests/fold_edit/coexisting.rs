//! One fold whose transition has a retained-route candidate on one carry and
//! a checked update chain on another. The chain is a fold edit, and a fold
//! with an edit takes no retained route, so the homed and staged owners
//! must publish the same values with no retained leaf.
use super::deferred_seed::{choose, guarded_fold, passes};
use super::*;
use solve::{
    ProgramRegister, SolveCompareOperator, SolveFoldHome, SolveOperation,
    SolveProgramConstructionError, SolveScalarType, SolveUnaryOperator, SolveValue, SolveValueType,
    TypedProgram, TypedProgramBuilder,
};

/// Owner 0 issues a home for the updated carry; owner 1 is the same body
/// with that carry staged, as on a base without issued homes.
fn fixture() -> solve::SolvePureCallTable {
    solve::SolvePureCallTable::construct(profile(), |table| {
        add_owner(table, 1820, true)?;
        add_owner(table, 1830, false)?;
        Ok(())
    })
    .unwrap()
}

fn add_owner(
    table: &mut solve::SolvePureCallTableBuilder,
    id: u64,
    homed: bool,
) -> Result<(), SolveProgramConstructionError> {
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile()));
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let at = span(id as usize);
    table.add_owner(
        identity(id),
        vec![vector(), integer.clone(), boolean, integer, vector()],
        vec![
            solve::SolvePureCallOutput::result(vector()),
            solve::SolvePureCallOutput::result(real),
            solve::SolvePureCallOutput::result(vector()),
        ],
        at,
        |b, input, output| {
            let seed = b.load(input[0], at)?;
            let bound = b.load(input[1], at)?;
            let replace = b.load(input[2], at)?;
            let probe = b.load(input[3], at)?;
            let log = b.load(input[4], at)?;
            let zero = b.constant(SolveValue::real(profile(), 0.0), at)?;
            let result = b.fold(
                passes(2),
                &[seed, zero, log],
                &[bound, replace, probe],
                at,
                |r, carried, captures, binders, out| {
                    let old = r.load(carried[0], at)?;
                    let bound = r.load(captures[0], at)?;
                    let replace = r.load(captures[1], at)?;
                    let probe = r.load(captures[2], at)?;
                    let iteration = r.load(binders[0], at)?;
                    let one = r.constant(SolveValue::integer(profile(), 1).unwrap(), at)?;
                    let three = r.constant(SolveValue::integer(profile(), 3).unwrap(), at)?;
                    let zero_shift = r.constant(SolveValue::integer(profile(), 0).unwrap(), at)?;
                    let first = r.compare(SolveCompareOperator::Equal, iteration, one, at)?;
                    let replace = r.binary(solve::SolveBinaryOperator::And, first, replace, at)?;
                    let snapshot = guarded_fold(r, old, bound, zero_shift)?;
                    let next = selected(r, replace, old, snapshot)?;
                    let index = r.select(first, one, probe, at)?;
                    let sample = after_branch(r, next, index)?;
                    let log = r.load(carried[2], at)?;
                    let logged = r.update_element(log, sample, &[iteration], at)?;
                    let marked = r.unary(SolveUnaryOperator::Negate, sample, at)?;
                    let logged = r.update_element(logged, marked, &[three], at)?;
                    r.store(out[0], next, at)?;
                    r.store(out[1], sample, at)?;
                    r.store(out[2], logged, at)
                },
            )?;
            if homed {
                b.retain_fold_homes(log_home);
            }
            b.store(output[0], result[0], at)?;
            b.store(output[1], result[1], at)?;
            b.store(output[2], result[2], at)
        },
    )?;
    Ok(())
}

/// The update chain of carry 2: the load the first element update edits,
/// then every element update, in order.
fn log_home(transition: &TypedProgram) -> Vec<Option<SolveFoldHome>> {
    let mut root = None;
    let mut links = Vec::new();
    for operation in transition.operations() {
        if let SolveOperation::UpdateElement {
            aggregate,
            destination,
            ..
        } = operation.operation()
        {
            root.get_or_insert(*aggregate);
            links.push(*destination);
        }
    }
    vec![None, None, root.map(|root| SolveFoldHome::new(root, links))]
}

fn selected<'a>(
    b: &mut TypedProgramBuilder<'a>,
    replace: ProgramRegister<'a>,
    old: ProgramRegister<'a>,
    snapshot: ProgramRegister<'a>,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1821);
    Ok(b.conditional_assigned(
        replace,
        (&[old, snapshot], &[]),
        (vec![vector()], vec![]),
        at,
        |r, input, _, out| {
            let old = r.load(input[0], at)?;
            let value = r.unary(SolveUnaryOperator::Negate, old, at)?;
            r.store(out[0], value, at)
        },
        |r, input, _, out| {
            let old = r.load(input[0], at)?;
            let snapshot = r.load(input[1], at)?;
            let keep = r.constant(SolveValue::boolean(true), at)?;
            let value = choose(r, keep, snapshot, old)?;
            r.store(out[0], value, at)
        },
    )?
    .0[0])
}

fn after_branch<'a>(
    b: &mut TypedProgramBuilder<'a>,
    array: ProgramRegister<'a>,
    index: ProgramRegister<'a>,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let at = span(1822);
    let observe = b.constant(SolveValue::boolean(true), at)?;
    Ok(b.conditional(
        observe,
        &[array, index],
        vec![SolveValueType::scalar(SolveScalarType::real(profile()))],
        at,
        |r, input, out| {
            let array = r.load(input[0], at)?;
            let index = r.load(input[1], at)?;
            let value = r.project_element_dynamic(array, &[index], at)?;
            r.store(out[0], value, at)
        },
        |r, _, out| {
            let zero = r.constant(SolveValue::real(profile(), 0.0), at)?;
            r.store(out[0], zero, at)
        },
    )?[0])
}

#[test]
fn an_update_chain_on_one_carry_turns_off_retention_for_its_fold() {
    let table = fixture();
    let homes: Vec<bool> = table
        .owners()
        .iter()
        .map(|owner| {
            owner.body().operations().iter().any(|operation| {
                operation
                    .fold_homes()
                    .is_some_and(|homes| homes.get(2).is_some_and(Option::is_some))
            })
        })
        .collect();
    assert_eq!(homes, [true, false], "only owner 0 keeps the chain's home");
    let mut families = PureCallFamilies::new(&table).unwrap();
    let frames = families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let bytes = table.host_workspace_bytes(&frames).unwrap();
    for workspace in [0, bytes] {
        check_c(&families, workspace);
    }
}

fn check_c(families: &PureCallFamilies, workspace: usize) {
    let mut env = crate::codegen::create_environment();
    let emit = EMIT.replace(
        "{{ functions(table) }}",
        "{{ functions(table, workspace=external) }}",
    );
    let emit = if workspace == 0 {
        emit
    } else {
        format!("#define RMC_TYPED_WORKSPACE_OFFSET 0\n{emit}")
    };
    env.add_template("coexisting", &emit).unwrap();
    let source = env
        .get_template("coexisting")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(),
            external => workspace != 0,
            fmi => serde_json::json!({ "local_tensor_bytes": 0 }),
        })
        .unwrap();
    let mut source = without_retained_leaf(&source);
    if workspace == 0 {
        source.push_str("\n#define EVAL(n, args, out) rumoca_scalar_pure_##n(args,out,NULL)\n");
    } else {
        source.push_str(&format!(
            "\n_Alignas(64) static unsigned char workspace[{workspace}];\n\
            #define EVAL(n, args, out) rumoca_scalar_pure_##n(args,out,NULL,workspace)\n"
        ));
    }
    source.push_str(DRIVER);
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

/// Runs both owners on each case: the homed owner must publish the staged
/// owner's outputs and leave the caller's arrays alone; a fault publishes
/// nothing from either.
const DRIVER: &str = r#"
static int run(int homed, double bound, double replace, double probe, double* out) {
    double original[3] = {2,3,5}, log[3] = {7,11,13};
    const double* args[] = {original, &bound, &replace, &probe, log};
    for (size_t k = 0; k < 7; ++k) out[k] = 91;
    int status = homed ? EVAL(0, args, out) : EVAL(1, args, out);
    assert(original[0]==2 && original[1]==3 && original[2]==5);
    assert(log[0]==7 && log[1]==11 && log[2]==13);
    return status;
}

static void same(double bound, double replace, double probe, int fault) {
    double homed[7], staged[7];
    int a = run(1, bound, replace, probe, homed);
    int b = run(0, bound, replace, probe, staged);
    assert(a == fault && b == fault);
    for (size_t k = 0; k < 7; ++k) assert(homed[k] == staged[k]);
    if (fault) for (size_t k = 0; k < 7; ++k) assert(homed[k] == 91);
}

int main(void) {
    double out[7];
    assert(run(1, 1, 0, 3, out) == 0);
    assert(out[0]==2 && out[2]==5 && out[3]==5);
    assert(out[5]==5 && out[6]==-5);
    same(1, 0, 3, 0);
    same(1, 1, 3, 0);
    same(2, 0, 3, 0);
    same(1, 0, 4, 1);
    same(1, 0, 1, 0);
    return 0;
}
"#;

fn without_retained_leaf(source: &str) -> String {
    // The conditional produces a whole new first result. The edit to the
    // third result must not force it through an extra staging array.
    let mut folds = 0;
    for function in source.split("\nstatic ") {
        let is_fold = function.lines().next().is_some_and(|signature| {
            signature.contains("_fold(const") && signature.matches("_region_").count() == 1
        });
        if is_fold {
            folds += 1;
            assert!(
                function.contains("memcpy(RMC_TYPED_OUTPUT(out[0], double), r"),
                "{function}"
            );
        }
    }
    assert_eq!(folds, 2, "{source}");
    assert!(
        !source.contains("bool kept["),
        "a fold with an edit keeps no retained route: {source}"
    );
    format!("#include <assert.h>\n#include <stddef.h>\n{source}")
}
