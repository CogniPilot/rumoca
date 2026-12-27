//! An earlier iteration may depend on the current inner binder (MLS §11.2.2).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

use super::undefined_source::assert_refusal;

const SOURCE: &str = r"
model OrderedRead
  function f
    input Real a[:];
    output Real y;
  protected
    Real b[size(a,1),size(a,1)];
  algorithm
    for i in 1:size(a,1) loop
      for j in 1:size(a,1) loop
        if i==1 then
          b[i,j] := a[j];
        elseif j<i then
          b[i,j] := 2*b[j,i];
        else
          b[i,j] := a[i];
        end if;
      end for;
    end for;
    y := sum(b);
  end f;
  Real y=f({1,time,3});
end OrderedRead;
";

#[test]
fn an_earlier_row_is_available_only_after_its_writes() {
    let model = Compiler::new()
        .model("OrderedRead")
        .compile_str(SOURCE, "OrderedRead.mo")
        .expect("every read has j < i");
    let simulation = simulate_dae_with_diagnostics(&model.dae, &SimOptions::default()).unwrap();
    let column = simulation
        .names
        .iter()
        .position(|name| name == "y")
        .unwrap();
    for (time, value) in simulation.times.iter().zip(&simulation.data[column]) {
        assert!(
            (value - (13.0 + 7.0 * time)).abs() < 1e-8,
            "at {time} got {value}"
        );
    }
}

#[test]
fn current_future_and_incomplete_rows_do_not_prove_an_element_read() {
    for source in [
        SOURCE.replace("j<i", "j<=i"),
        SOURCE.replace("j<i", "j>i"),
        SOURCE.replace("b[i,j] := a[j];", "b[i,1] := a[j];"),
        SOURCE.replace("2*b[j,i]", "2*b[i,j]"),
        SOURCE.replace("for i in 1:size(a,1)", "for i in size(a,1):-1:1"),
    ] {
        let error = Compiler::new()
            .model("OrderedRead")
            .compile_str(&source, "OrderedRead.mo")
            .expect_err("an iteration can read an undefined element");
        assert_refusal(
            &error,
            &source,
            "OrderedRead",
            "function element assignment",
            "`f` reads elements of `b` that do not all have a definition",
        );
    }
}
