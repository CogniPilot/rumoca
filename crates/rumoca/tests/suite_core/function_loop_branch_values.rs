//! MLS 3.7 §12.4.4: a function local is undefined until it is assigned. A
//! value that a loop's branch writes whole and only that branch reads belongs
//! to one pass, so the branch keeps it and hands out the sum it updates and
//! nothing else. A branch that computes one number and cannot fail is then
//! one selection; a branch with a call stays a conditional. A value handed
//! out as well is a copy per pass and hides the one use a retained kernel
//! result looks for. A value that a branch opens and a later pass extends
//! crosses passes and keeps its carried slot. OpenModelica gives the same
//! three values.

use rumoca::Compiler;
use rumoca_ir_solve::{SolveOperation, TypedProgram, conditional_regions};
use rumoca_sim::{SimOptions, eval_dae_at};

const SOURCE: &str = r#"
package B
  function local "`t` belongs to one pass: a branch writes it whole and reads it"
    input Real x[64]; output Real s;
  protected Real t[3];
  algorithm
    s := 0;
    for i in 1:64 loop
      if x[i] > 0 then
        t := {x[i], 2 * x[i], 3 * x[i]};
        s := s + t * t;
      end if;
    end for;
  end local;
  function carried "`t` crosses passes: a branch opens it, later passes extend it"
    input Real x[64]; output Real s;
  protected Real t[3];
  algorithm
    s := 0;
    for i in 1:64 loop
      if i == 1 then
        t := {x[1], 2 * x[1], 3 * x[1]};
      else
        t := t + {x[i], 0, 1};
      end if;
      s := s + t * t;
    end for;
  end carried;
  function pair input Real a; output Real v[3]; output Real w;
  algorithm v := {a, 2 * a, 3 * a}; w := a; end pair;
  function called "`t` and `w` belong to one pass: a call in a branch writes both whole"
    input Real x[64]; output Real s;
  protected Real t[3]; Real w;
  algorithm
    s := 0;
    for i in 1:64 loop
      if x[i] > 0 then
        (t, w) := pair(x[i]);
        s := s + t * t + w;
      end if;
    end for;
  end called;
  function samples "-9, -8, ... 54 times u"
    input Real u;
    output Real x[64];
  algorithm
    for i in 1:64 loop
      x[i] := u * (i - 10);
    end for;
  end samples;
  model Local
    parameter Real u = 1;
    Real s = local(samples(u));
  end Local;
  model Called
    parameter Real u = 1;
    Real s = called(samples(u));
  end Called;
  model Carried
    parameter Real u = 1;
    Real s = carried(samples(u));
  end Carried;
end B;
"#;

/// How a branch inside a loop is evaluated.
#[derive(Debug, PartialEq)]
enum Branch {
    /// Both arms in the pass itself, one value chosen.
    Selection,
    /// Only the arm entered, handing out this many values.
    Conditional(usize),
}

/// Every branch inside a loop of `program`.
fn branches(program: &TypedProgram, in_loop: bool, found: &mut Vec<Branch>) {
    for operation in program.operations() {
        match operation.operation() {
            SolveOperation::Fold { transition, .. } => branches(transition.body(), true, found),
            SolveOperation::Select { .. } if in_loop => found.push(Branch::Selection),
            SolveOperation::Conditional {
                destinations,
                if_true,
                else_ifs,
                otherwise,
                ..
            } => {
                if in_loop {
                    found.push(Branch::Conditional(destinations.len()));
                }
                for region in conditional_regions(if_true, else_ifs, otherwise) {
                    branches(region.body(), in_loop, found);
                }
            }
            _ => {}
        }
    }
}

/// The value of `s` and the branches in the loops.
fn probe(model: &str) -> (f64, Vec<Branch>) {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "B.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let lowered = rumoca_phase_solve::lower_solve_model(
        &compiled.dae,
        &std::collections::HashMap::new(),
        |_| {},
    )
    .unwrap_or_else(|error| panic!("{model} lowers: {error:?}"));
    let mut found = Vec::new();
    for owner in lowered.model().pure_calls.owners() {
        branches(owner.body(), false, &mut found);
    }
    let report = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .unwrap_or_else(|error| panic!("{model} evaluates: {error}"))
        .report;
    assert!(report.error.is_none(), "{model}: {:?}", report.error);
    let s = report
        .solver_y
        .iter()
        .find(|slot| slot.name == "s")
        .unwrap_or_else(|| panic!("{model} reports s"));
    (s.value, found)
}

#[test]
fn a_branch_keeps_the_value_that_only_it_writes_and_reads() {
    assert_eq!(probe("B.Local"), (755_370.0, vec![Branch::Selection]));
}

#[test]
fn a_branch_keeps_the_results_of_a_call_that_only_it_reads() {
    assert_eq!(probe("B.Called"), (756_855.0, vec![Branch::Conditional(1)]));
}

#[test]
fn a_value_that_a_branch_opens_and_later_passes_extend_is_carried() {
    assert_eq!(
        probe("B.Carried"),
        (22_821_120.0, vec![Branch::Conditional(1)])
    );
}
