//! Discrete array coordinates determined element by element.
//!
//! MLS 3.7 §8.6 gives each discrete coordinate one initialization value. A
//! `for` loop of initial equations such as `pre(above[i]) = l0 >= h[i]`
//! determines it element by element, so the elements form one aggregate
//! definition. A loop body that selects its equation through a parameter
//! `if` keeps its rows as ordinary discrete-valued assignments (Appendix B),
//! exactly as the same rows outside a loop. An if-equation whose arms each
//! define the same element, under any guard, is that element's assignment of
//! the conditional value.

use rumoca::Compiler;

const SOURCE: &str = r#"
model InitialPre
  parameter Integer n = 2;
  parameter Real h[n] = {0.5, 1.5};
  parameter Real l0 = 1;
  Real level(start = l0, fixed = true);
  Boolean above[n];
equation
  der(level) = -0.1;
  for i in 1:n loop
    above[i] = level >= h[i] + 0.1 or pre(above[i]) and level >= h[i] - 0.1;
  end for;
initial equation
  for i in 1:n loop
    pre(above[i]) = l0 >= h[i];
  end for;
end InitialPre;

model SelectedRows
  parameter Integer n = 2;
  parameter Boolean stiff = false;
  Real x(start = 1, fixed = true);
  Boolean out[n];
equation
  der(x) = -1;
  for i in 1:n loop
    if stiff then
      out[i] = false;
    else
      out[i] = pre(out[i]) or x < 0.5*i;
    end if;
  end for;
end SelectedRows;

model SelectedConstantRows
  extends SelectedRows(stiff = true);
end SelectedConstantRows;

model GuardedRows
  Real x(start = 1, fixed = true);
  Boolean out[2];
equation
  der(x) = -1;
  for i in 1:2 loop
    if x > 0.7 then
      out[i] = false;
    else
      out[i] = pre(out[i]) or x < 0.5*i;
    end if;
  end for;
end GuardedRows;

model GuardedElement
  Real x(start = 1, fixed = true);
  Boolean b;
  Boolean out[2];
equation
  der(x) = -1;
  if x > 0.7 then
    b = false;
    out[1] = false;
  else
    b = pre(b) or x < 0.5;
    out[1] = true;
  end if;
  out[2] = x < 0.2;
end GuardedElement;

model InitialGrid
  parameter Integer n = 3;
  Integer grid[2, n];
  Integer i;
initial algorithm
  i := 99;
  for i in 1:2, j in 1:n loop
    grid[i, j] := 10*i + j;
  end for;
algorithm
  when time >= 0.1 then
    i := pre(i);
    grid := pre(grid);
  end when;
end InitialGrid;

model Word
  type Bit = enumeration(Unknown, Zero, One);
  parameter Integer n = 3;
  Bit bits[n];
  Integer word(start=0, fixed=true);
  Real decoded(start=0, fixed=true);
initial algorithm
  for i in 1:n loop
    bits[i] := Bit.Unknown;
  end for;
algorithm
  when time >= 0.1 then
    word := 5;
    for i in 1:n loop
      bits[i] := if mod(word, 2) > 0 then Bit.One else Bit.Zero;
      word := div(word, 2);
    end for;
  end when;
algorithm
  when time >= 0.1 then
    decoded := 0;
    for i in 1:n loop
      decoded := if bits[i] == Bit.One then decoded + 2^(i - 1) else decoded;
    end for;
  end when;
end Word;
"#;

fn simulate(model: &str, t_end: f64) -> rumoca_sim::SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "InitialDiscreteArrays.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end,
            ..Default::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"))
}

fn value_at(result: &rumoca_sim::SimResult, name: &str, time: f64) -> f64 {
    let column = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} in {:?}", result.names));
    let row = result
        .times
        .iter()
        .rposition(|t| *t <= time)
        .expect("a sample at or before the time");
    result.data[column][row]
}

#[test]
fn element_wise_initial_pre_definitions_seed_the_whole_boolean_array() {
    let result = simulate("InitialPre", 10.0);
    // above[1] starts true (1 >= 0.5) and holds through the hysteresis band
    // until level falls below 0.4 at t = 6; above[2] starts and stays false.
    assert_eq!(value_at(&result, "above[1]", 0.0), 1.0);
    assert_eq!(value_at(&result, "above[2]", 0.0), 0.0);
    assert_eq!(value_at(&result, "above[1]", 5.5), 1.0);
    assert_eq!(value_at(&result, "above[1]", 6.5), 0.0);
    assert_eq!(value_at(&result, "above[2]", 9.0), 0.0);
}

#[test]
fn parameter_selected_boolean_rows_in_a_loop_keep_their_discrete_owners() {
    let result = simulate("SelectedRows", 1.0);
    assert_eq!(value_at(&result, "out[1]", 0.4), 0.0);
    assert_eq!(value_at(&result, "out[2]", 0.4), 1.0);
    assert_eq!(value_at(&result, "out[1]", 0.6), 1.0);
    let constant = simulate("SelectedConstantRows", 1.0);
    assert_eq!(value_at(&constant, "out[1]", 0.9), 0.0);
    assert_eq!(value_at(&constant, "out[2]", 0.9), 0.0);
}

#[test]
fn conditional_arms_defining_one_element_are_its_assignment() {
    let rows = simulate("GuardedRows", 1.0);
    assert_eq!(value_at(&rows, "out[1]", 0.2), 0.0);
    assert_eq!(value_at(&rows, "out[2]", 0.2), 0.0);
    assert_eq!(value_at(&rows, "out[1]", 0.4), 0.0);
    assert_eq!(value_at(&rows, "out[2]", 0.4), 1.0);
    assert_eq!(value_at(&rows, "out[1]", 0.6), 1.0);
    let element = simulate("GuardedElement", 1.0);
    assert_eq!(value_at(&element, "b", 0.2), 0.0);
    assert_eq!(value_at(&element, "out[1]", 0.2), 0.0);
    assert_eq!(value_at(&element, "b", 0.4), 0.0);
    assert_eq!(value_at(&element, "out[1]", 0.4), 1.0);
    assert_eq!(value_at(&element, "b", 0.6), 1.0);
    assert_eq!(value_at(&element, "out[2]", 0.6), 0.0);
    assert_eq!(value_at(&element, "out[2]", 0.9), 1.0);
}

#[test]
fn a_rectangular_initial_pass_seeds_each_current_and_history_lane_in_order() {
    let grid = simulate("InitialGrid", 0.2);
    assert_eq!(value_at(&grid, "i", 0.2), 99.0);
    for i in 1..=2 {
        for j in 1..=3 {
            let name = format!("grid[{i},{j}]");
            let expected = f64::from(10 * i + j);
            assert_eq!(value_at(&grid, &name, 0.0), expected);
            assert_eq!(value_at(&grid, &name, 0.2), expected);
        }
    }
}

#[test]
fn an_initialized_word_is_read_by_the_decoder_on_the_same_event() {
    let word = simulate("Word", 0.2);
    for (name, bit) in [("bits[1]", 3.0), ("bits[2]", 2.0), ("bits[3]", 3.0)] {
        assert_eq!(value_at(&word, name, 0.0), 1.0);
        assert_eq!(value_at(&word, name, 0.2), bit);
    }
    assert_eq!(value_at(&word, "decoded", 0.2), 5.0);
}

#[test]
fn partial_repeated_and_carried_element_writes_are_not_whole_definitions() {
    for (range, assignment) in [
        ("1:2", "a[i] := i"),
        ("1:3", "a[1] := i"),
        ("1:3", "a[i] := if i == 1 then 0 else a[i - 1]"),
        ("1:n", "a[i] := i"),
    ] {
        let source = format!(
            "model Bad
               parameter Integer n = 3;
               Integer a[3];
             initial algorithm
               for i in {range} loop {assignment}; end for;
             algorithm
               when time >= 1 then a := pre(a); end when;
             end Bad;"
        );
        let error = Compiler::new()
            .model("Bad")
            .compile_str(&source, "Bad.mo")
            .err()
            .unwrap_or_else(|| panic!("accepted {range} with {assignment}"));
        assert!(format!("{error:?}").contains("ED013"), "{error:?}");
    }
}
