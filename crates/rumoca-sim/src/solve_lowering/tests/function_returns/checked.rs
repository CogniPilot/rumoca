use super::compile_model;
use crate::{SimOptions, simulate_dae};
use rumoca_ir_dae as dae;

/// MLS 3.7 §11.2.6: a top-level `return` ends the algorithm, so a trailing one
/// (`Electrical.Analog.Basic.OpAmpDetailed`'s limiters) leaves the function
/// its preceding statements; statements after it never run.
const TRAILING_RETURN: &str = r#"
function limit
  input Real x;
  output Real y;
algorithm
  if x > 1 then
    y := 1;
  else
    y := x;
  end if;
  return;
  y := -100;
end limit;

model TrailingReturn
  Real x(start = 0, fixed = true);
  Real y;
equation
  der(x) = 2;
  y = limit(x);
end TrailingReturn;
"#;

#[test]
fn a_trailing_top_level_return_ends_the_algorithm() {
    let compiled = compile_model("TrailingReturn", TRAILING_RETURN, "trailing_return.mo")
        .expect("a trailing return constructs checked DAE");
    let simulation =
        simulate_dae(&compiled.dae, &SimOptions::default()).expect("the limiter simulates");
    let column = |name: &str| {
        let index = simulation
            .names
            .iter()
            .position(|candidate| candidate == name)
            .expect("the result records the column");
        &simulation.data[index]
    };
    for (x, y) in column("x").iter().zip(column("y")) {
        assert!((y - x.min(1.0)).abs() <= 1.0e-8, "limit({x}) = {y}");
    }
}

const GUARDED_RETURN: &str = r#"
function magnitude
  input Real x;
  output Real y;
algorithm
  if x > 0 then
    y := x;
    return;
  end if;
  y := -x;
end magnitude;

model GuardedReturn
  Real x(start = -0.5, fixed = true);
  Real y;
equation
  der(x) = 1;
  y = magnitude(x);
end GuardedReturn;
"#;

#[test]
fn guarded_return_round_trips_and_remains_computable() {
    let compiled = compile_model("GuardedReturn", GUARDED_RETURN, "guarded_return.mo")
        .expect("proved guarded return should construct checked DAE");
    let wire =
        serde_json::to_string(&compiled.dae).expect("guarded return should serialize through v11");
    let decoded: rumoca_compile::compile::Dae =
        serde_json::from_str(&wire).expect("wire-v11 reconstructs conditional result ownership");
    let simulation = simulate_dae(&decoded, &SimOptions::default())
        .expect("guarded return should lower to computable Solve IR");
    let x = simulation
        .names
        .iter()
        .position(|name| name == "x")
        .expect("state x is visible");
    let y = simulation
        .names
        .iter()
        .position(|name| name == "y")
        .expect("function result y is visible");
    for (x, y) in simulation.data[x].iter().zip(&simulation.data[y]) {
        assert!((y - x.abs()).abs() <= 1.0e-8, "magnitude({x}) = {y}");
    }
}

#[test]
fn partial_return_checks_the_result_only_on_the_executed_path() {
    const SOURCE: &str = r#"
function partial_output
  input Real x;
  output Real y;
algorithm
  if x > 0 then
    return;
  end if;
  y := -x;
end partial_output;
model InvalidReturn
  Real y;
equation
  y = partial_output(1);
end InvalidReturn;
model ValidReturn
  Real y = partial_output(-2);
end ValidReturn;
"#;
    let compile = |name| {
        compile_model(name, SOURCE, "partial_return.mo")
            .expect("the conditional output carries an assigned-state check")
    };
    let error =
        crate::simulate_dae_with_diagnostics(&compile("InvalidReturn").dae, &SimOptions::default())
            .expect_err("the early exit never assigns y")
            .to_string();
    assert!(
        error.contains("constant call of `partial_output`")
            && error.contains("`y` is used without a value"),
        "{error}"
    );
    let result = simulate_dae(&compile("ValidReturn").dae, &SimOptions::default())
        .expect("the continuation assigns y");
    let y = result.names.iter().position(|name| name == "y").unwrap();
    assert!(!result.data[y].is_empty());
    assert!(result.data[y].iter().all(|&value| value == 2.0));
}

#[test]
fn nested_return_reports_an_unassigned_output_on_the_executed_path() {
    let compiled = compile_model(
        "InvalidNestedReturn",
        r#"
function missingResult
  input Real x;
  output Real y;
algorithm
  if x > 0 then
    if x >= 0.5 then
      return;
    end if;
    y := x;
    return;
  end if;
  y := -x;
end missingResult;
model InvalidNestedReturn
  Real y = missingResult(time);
end InvalidNestedReturn;
"#,
        "invalid_nested_return.mo",
    )
    .expect("the output carries an executed-path assignment check");
    let error = crate::simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
        .expect_err("the inner exit has no result")
        .to_string();
    assert!(
        error.contains("`y` is used without a value") && error.contains("t=0.5"),
        "{error}"
    );
}

/// A `return` normalization must not seed over a declared default.
///
/// MLS §12.4.4 makes a declaration binding the value the algorithm starts
/// from, so `output Real y = 7.0` is a value the non-returning path may simply
/// keep. The generated return-guard lowering seeds every output with a
/// proven-dead zero before the body runs; seeding an output whose default
/// already certifies it replaces the declared value with `0`, which is
/// observable and silent. `magnitude` above has no default and so cannot
/// detect it.
const DEFAULTED_RETURN: &str = r#"
function defaultedReturn
  input Real x;
  output Real y = 7.0;
algorithm
  if x > 0 then
    y := x;
    return;
  end if;
end defaultedReturn;

model DefaultedReturn
  Real x(start = -0.5, fixed = true);
  Real y;
equation
  der(x) = 1;
  y = defaultedReturn(x);
end DefaultedReturn;
"#;

#[test]
fn a_declared_output_default_survives_the_return_guard_lowering() {
    let compiled = compile_model("DefaultedReturn", DEFAULTED_RETURN, "defaulted_return.mo")
        .expect("a defaulted output with a guarded return should construct a checked DAE");
    let simulation = simulate_dae(&compiled.dae, &SimOptions::default())
        .expect("defaulted return should lower to computable Solve IR");
    let x = simulation
        .names
        .iter()
        .position(|name| name == "x")
        .expect("state x is visible");
    let y = simulation
        .names
        .iter()
        .position(|name| name == "y")
        .expect("function result y is visible");
    let mut kept_default = 0usize;
    for (x, y) in simulation.data[x].iter().zip(&simulation.data[y]) {
        let expected = if *x > 0.0 { *x } else { 7.0 };
        if *x <= 0.0 {
            kept_default += 1;
        }
        assert!(
            (y - expected).abs() <= 1.0e-8,
            "defaultedReturn({x}) = {y}, expected {expected}"
        );
    }
    assert!(
        kept_default > 0,
        "the run must reach the non-returning path that keeps the default"
    );
}

/// The record form of the same rule: a record-typed output whose declaration
/// binding is a record constructor must not be zeroed field-by-field by the
/// return seed.
const DEFAULTED_RECORD_RETURN: &str = r#"
record Pair
  Real a;
  Real b;
end Pair;

function defaultedRecordReturn
  input Real x;
  output Pair p = Pair(10.0, 20.0);
algorithm
  if x > 0 then
    p := Pair(x, 2.0 * x);
    return;
  end if;
end defaultedRecordReturn;

function pairSum
  input Real x;
  output Real y;
protected
  Pair q;
algorithm
  q := defaultedRecordReturn(x);
  y := q.a + q.b;
end pairSum;

model DefaultedRecordReturn
  Real x(start = -0.5, fixed = true);
  Real y;
equation
  der(x) = 1;
  y = pairSum(x);
end DefaultedRecordReturn;
"#;

#[test]
fn a_record_output_default_survives_the_return_guard_lowering() {
    let compiled = compile_model(
        "DefaultedRecordReturn",
        DEFAULTED_RECORD_RETURN,
        "defaulted_record_return.mo",
    )
    .expect("a defaulted record output with a guarded return should construct a checked DAE");
    let simulation = simulate_dae(&compiled.dae, &SimOptions::default())
        .expect("defaulted record return should lower to computable Solve IR");
    let x = simulation
        .names
        .iter()
        .position(|name| name == "x")
        .expect("state x is visible");
    let y = simulation
        .names
        .iter()
        .position(|name| name == "y")
        .expect("function result y is visible");
    let mut kept_default = 0usize;
    for (x, y) in simulation.data[x].iter().zip(&simulation.data[y]) {
        let expected = if *x > 0.0 { 3.0 * *x } else { 30.0 };
        if *x <= 0.0 {
            kept_default += 1;
        }
        assert!(
            (y - expected).abs() <= 1.0e-8,
            "pairSum({x}) = {y}, expected {expected}"
        );
    }
    assert!(
        kept_default > 0,
        "the run must reach the non-returning path that keeps the record default"
    );
}

/// One store into a function value, as the lowered body ordered them.
struct OutputStore<'dae> {
    rhs: dae::ExprId<'dae>,
    /// Selected branch ordinals from the outermost conditional inward.
    /// Each fallback uses its conditional's branch count; empty is top-level.
    branch: Vec<usize>,
    /// Whether the store sits inside a generated `for` body.
    ///
    /// Tracked separately from `branch` because a loop body is *also* not
    /// unconditional: a seed emitted inside one runs zero or more times, so
    /// treating it as a plain leading statement would let a loop-nested seed
    /// satisfy the "the default is the body's first unconditional store"
    /// claim below.
    in_loop: bool,
}

impl OutputStore<'_> {
    /// A plain top-level body statement: not in a conditional arm, not in a
    /// loop. Only such a store can be the §12.4.4 declaration binding.
    fn is_unconditional(&self) -> bool {
        self.branch.is_empty() && !self.in_loop
    }
}

fn append_assignment_group_stores<'dae>(
    definitions: dae::FunctionDefinitionValues<'dae>,
    target: dae::FunctionValueId<'dae>,
    branch: &[usize],
    in_loop: bool,
    stores: &mut Vec<OutputStore<'dae>>,
) {
    for definition in definitions
        .iter()
        .filter(|definition| definition.target() == target)
    {
        stores.push(OutputStore {
            rhs: definition.rhs(),
            branch: branch.to_vec(),
            in_loop,
        });
    }
}

/// Every authored store into `target`, in lexical body order, including
/// selected-branch prefixes and generated loop bodies.
///
/// The exhaustive statement match records actual assignments rather than
/// conditional output metadata, so every store is counted once.
fn output_stores<'dae>(
    statements: dae::FunctionStatements<'dae>,
    target: dae::FunctionValueId<'dae>,
    branch: &[usize],
    in_loop: bool,
    stores: &mut Vec<OutputStore<'dae>>,
) {
    for statement in statements {
        match statement {
            dae::FunctionStatementView::Assignment { definition } => {
                if definition.target() == target {
                    stores.push(OutputStore {
                        rhs: definition.rhs(),
                        branch: branch.to_vec(),
                        in_loop,
                    });
                }
            }
            dae::FunctionStatementView::AssignmentGroup { definitions } => {
                append_assignment_group_stores(definitions, target, branch, in_loop, stores);
            }
            dae::FunctionStatementView::Conditional { conditional } => {
                for (index, arm) in conditional
                    .branches()
                    .chain(std::iter::once(conditional.fallback()))
                    .enumerate()
                {
                    let mut selected = branch.to_vec();
                    selected.push(index);
                    output_stores(arm.statements(), target, &selected, in_loop, stores);
                }
            }
            dae::FunctionStatementView::For {
                statements: body, ..
            } => {
                output_stores(body, target, branch, true, stores);
            }
            dae::FunctionStatementView::Procedure { .. }
            | dae::FunctionStatementView::Assertion { .. }
            | dae::FunctionStatementView::RequireAssigned { .. }
            | dae::FunctionStatementView::CarryAssigned { .. } => {}
        }
    }
}

/// The `Real` constant a store writes, when it writes one.
fn stored_real<'dae>(view: dae::DaeView<'dae>, rhs: dae::ExprId<'dae>) -> Option<f64> {
    match view
        .expression(rhs)
        .expect("a checked definition resolves its right-hand side")
        .operation()
    {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Real(value)) => Some(*value),
        _ => None,
    }
}

/// A readable rendering of the stores into one output, for failure messages.
fn describe_stores<'dae>(view: dae::DaeView<'dae>, stores: &[OutputStore<'dae>]) -> String {
    stores
        .iter()
        .map(|store| {
            let where_ = match (store.branch.as_slice(), store.in_loop) {
                ([], false) => "body".to_owned(),
                ([], true) => "loop body".to_owned(),
                (branch, false) => format!("branch path {branch:?}"),
                (branch, true) => format!("loop body, branch path {branch:?}"),
            };
            match stored_real(view, store.rhs) {
                Some(value) => format!("{where_}: constant {value}"),
                None => format!(
                    "{where_}: {:?}",
                    view.expression(store.rhs)
                        .expect("a checked definition resolves its right-hand side")
                        .kind()
                ),
            }
        })
        .collect::<Vec<_>>()
        .join("\n  ")
}

/// The POSITIVE half of the §12.4.4 rule: the declared default must *be* the
/// live seed of the lowered body, not merely happen to be the answer.
///
/// `a_declared_output_default_survives_the_return_guard_lowering` above reads
/// simulated values, so it passes for any lowering that arrives at 7 — one that
/// zero-seeds `y` and repairs it later, one that folds a second constant in
/// beside the default, one that reroutes the guard so the seed is dead by
/// accident. Value equality cannot tell those apart from the fixed lowering,
/// and the next reintroduction of this bug will not look like the last one.
///
/// This pins the shape instead, at the checked-DAE level the emitters read:
///
/// * exactly one constant is ever stored into `y`, and it is the declared
///   `7.0` — a regenerated zero seed makes the observed list `[7.0, 0.0]`
///   (seed after default), `[0.0, 7.0]` (seed before default), or `[0.0]`
///   (seed instead of default), all of which fail here; and
/// * that constant is the body's *first* store into `y`, so a seed cannot be
///   reintroduced ahead of the declaration binding and leave the default
///   looking like an ordinary later assignment; and
/// * that first store is a plain top-level statement — neither in a
///   conditional arm nor inside a generated `for` body. A loop-nested store
///   runs zero or more times, so a seed emitted inside one is not the value
///   the non-returning path keeps, and must not be able to pass as the
///   declaration binding.
///
/// The claims are about the emitted store list, so they hold whether the return
/// normalization keeps the default as a leading statement or folds it into a
/// conditional fallback.
#[test]
fn a_declared_output_default_is_the_live_seed_of_the_lowered_body() {
    let compiled = compile_model("DefaultedReturn", DEFAULTED_RETURN, "defaulted_return.mo")
        .expect("a defaulted output with a guarded return should construct a checked DAE");
    compiled.dae.inspect(|view| {
        let function = (0..view.function_count())
            .filter_map(|index| view.function_id(index))
            .filter_map(|id| view.function(id))
            .find(|function| function.name().as_str() == "defaultedReturn")
            .expect("the checked DAE keeps the defaulted return function");
        let output = function
            .values()
            .find(|value| {
                value.role() == dae::FunctionValueRole::Output && value.name().as_str() == "y"
            })
            .expect("`y` is the declared output of defaultedReturn");
        let mut stores = Vec::new();
        output_stores(function.statements(), output.id(), &[], false, &mut stores);
        let rendered = describe_stores(view, &stores);

        let constants = stores
            .iter()
            .filter_map(|store| stored_real(view, store.rhs))
            .collect::<Vec<_>>();
        assert_eq!(
            constants,
            vec![7.0],
            "the declaration binding must be the only constant stored into `y`; \
             a return seed would add a 0 beside it. Stores:\n  {rendered}"
        );

        let first = stores
            .first()
            .expect("the lowered body must store into its output");
        assert_eq!(
            stored_real(view, first.rhs),
            Some(7.0),
            "the §12.4.4 declaration binding must be the first store into `y`, \
             so nothing can seed the output ahead of it. Stores:\n  {rendered}"
        );
        assert!(
            first.is_unconditional(),
            "the declaration binding must be a plain top-level statement — not \
             a conditional arm, and not inside a generated loop, either of \
             which runs on some paths only. Stores:\n  {rendered}"
        );
    });
}

/// MLS 3.7 §11.2.6 for a conditional only some of whose branches return
/// (`Modelica.Fluid.Utilities.regRoot2_utility` returns from its else part):
/// the statements after it run exactly on the branches that do not return,
/// and they read the values those branches define.
const BRANCH_RETURN: &str = r#"
function scaled
  input Real x;
  input Real k1;
  input Real k2;
  output Real y;
protected
  Real x2;
algorithm
  if k2 > 0 then
    x2 := -k2/k1;
  elseif k1 > 0 then
    x2 := -1;
  else
    y := 0;
    return;
  end if;
  if x <= x2 then
    y := -1;
  else
    y := x - x2;
  end if;
end scaled;

model BranchReturn
  Real x(start = -2, fixed = true);
  Real k1 = 2;
  Real k2 = if time < 0.5 then 1 else 0;
  Real k0 = 0;
  Real y = scaled(x, k1, k2);
  Real z = scaled(x, k0, k0);
equation
  der(x) = 4;
end BranchReturn;
"#;

#[test]
fn statements_after_a_partially_returning_conditional_continue_its_other_branches() {
    let compiled = compile_model("BranchReturn", BRANCH_RETURN, "branch_return.mo")
        .expect("a partially returning conditional constructs checked DAE");
    let simulation = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("BranchReturn simulates");
    let column = |name: &str| {
        let index = simulation
            .names
            .iter()
            .position(|candidate| candidate == name)
            .expect("the result records the column");
        &simulation.data[index]
    };
    for (((time, x), y), z) in simulation
        .times
        .iter()
        .zip(column("x"))
        .zip(column("y"))
        .zip(column("z"))
    {
        let x2 = if *time < 0.5 { -0.5 } else { -1.0 };
        let expected = if *x <= x2 { -1.0 } else { x - x2 };
        assert!((y - expected).abs() <= 1.0e-8, "y({time}) = {y}");
        assert!(z.abs() <= 1.0e-12, "z({time}) = {z}");
    }
}
