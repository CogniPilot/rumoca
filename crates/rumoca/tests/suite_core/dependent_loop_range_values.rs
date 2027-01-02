//! MLS 3.7 §11.2.2: a function's for-loop range may start at an enclosing
//! loop index (`for k in i + 1:3` inside `for i in 1:3`), as
//! `Rumoca.Planning.DubinsPolynomial.smoothOffsets` uses it to find the next
//! active segment. The loop keeps its first match and computes the same value
//! as the function read statement by statement.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package L
  function nextActiveTotal
    input Real len[3];
    output Real total;
  protected
    Integer next;
  algorithm
    total := 0;
    for segmentIndex in 1:3 loop
      if len[segmentIndex] > 1e-10 then
        next := 0;
        for candidateIndex in segmentIndex + 1:3 loop
          if next == 0 and len[candidateIndex] > 1e-10 then
            next := candidateIndex;
          end if;
        end for;
        total := total + (if next == 0 then 0 else len[next]);
      end if;
    end for;
  end nextActiveTotal;
  model Skip
    Real len[3] = {1 + time, 0, 2};
    Real total = nextActiveTotal(len);
  end Skip;
  model First
    Real len[3] = {1, 3 + time, 2};
    Real total = nextActiveTotal(len);
  end First;
  record Limits
    constant Integer widths[4] = {2, 3, 1, 2};
  end Limits;
  function weightedTotal
    input Real x;
    output Real result;
  algorithm
    result := 0;
    for i in 1:4 loop
      for j in 1:Limits.widths[i] loop
        result := result + x*i*j;
      end for;
    end for;
  end weightedTotal;
  model Indexed
    Real total = weightedTotal(time);
  end Indexed;
end L;
"#;

fn simulate(model: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "L.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"))
}

fn assert_total(model: &str, expected: impl Fn(f64) -> f64) {
    let result = simulate(model);
    let column = result
        .names
        .iter()
        .position(|name| name == "total")
        .expect("the result records total");
    for (time, value) in result.times.iter().zip(&result.data[column]) {
        assert!(
            (value - expected(*time)).abs() < 1e-12,
            "{model}: total({time}) = {value}"
        );
    }
}

/// Segment 1 finds segment 3 past the empty segment 2; segment 3 finds
/// nothing.
#[test]
fn a_search_past_an_empty_segment_finds_the_next_active_one() {
    assert_total("L.Skip", |_| 2.0);
}

/// Segment 1 must take segment 2, the first active one, not segment 3:
/// 3 + time from segment 1, 2 from segment 2.
#[test]
fn a_search_keeps_its_first_match() {
    assert_total("L.First", |time| 5.0 + time);
}

#[test]
fn a_table_bound_preserves_each_inner_iteration_count() {
    // Row contributions are 3, 12, 3 and 12 multiples of time.
    assert_total("L.Indexed", |time| 30.0 * time);
}
