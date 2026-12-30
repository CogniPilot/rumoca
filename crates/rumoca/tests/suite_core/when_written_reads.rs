//! Reads of `when`-written values after the `when` statement (MLS §11.1.2,
//! §11.2.7).
//!
//! An algorithm section runs its statements in order. A value written inside
//! a `when` statement and read by a later statement of the same section is,
//! where it is read, the value the algorithm leaves behind whenever no later
//! statement writes it again: the new value at an event that activates the
//! branch, its `pre` value otherwise. `Modelica.Electrical.Digital` delay
//! blocks read their delayed output this way after the scheduling `when`.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

const READ_AFTER_WHEN: &str = r#"
model ReadAfterWhen
  Integer x = if time >= 0.3 then 1 else 0;
  Integer yAux(start = -1, fixed = true);
  Integer y;
  discrete Real tNext(start = 0, fixed = true);
algorithm
  when change(x) then
    tNext := time + 0.2;
  elsewhen time >= tNext then
    yAux := x;
  end when;
  y := yAux + 10;
end ReadAfterWhen;
"#;

fn column<'r>(result: &'r rumoca_sim::SimResult, name: &str) -> &'r [f64] {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("simulation exposes {name}"));
    &result.data[index]
}

#[test]
fn a_later_statement_reads_the_value_the_when_leaves() {
    let compiled = Compiler::new()
        .model("ReadAfterWhen")
        .compile_str(READ_AFTER_WHEN, "ReadAfterWhen.mo")
        .unwrap_or_else(|error| panic!("ReadAfterWhen compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("ReadAfterWhen simulates");
    let y = column(&result, "y");
    let y_aux = column(&result, "yAux");
    for ((time, y), y_aux) in result.times.iter().zip(y).zip(y_aux) {
        assert_eq!(*y, y_aux + 10.0, "y tracks yAux at t = {time}");
        let expected = if *time > 0.5 + 1.0e-9 { 1.0 } else { -1.0 };
        if (*time - 0.5).abs() > 1.0e-6 {
            assert_eq!(*y_aux, expected, "yAux at t = {time}");
        }
    }
}

const RECORD_AFTER_WHEN: &str = r#"
model RecordAfterWhen
  record R
    Real a;
    Real b;
  end R;
  function make
    input Real a;
    input Real b;
    output R r;
  algorithm
    r := R(a, b);
  end make;
  discrete R r(a(start = 0, fixed = true), b(start = 0, fixed = true));
  discrete Real y(start = 0, fixed = true);
  Boolean c = time >= 0.5;
algorithm
  when c then
    r := make(1, 2);
  end when;
  when c then
    y := r.a + 10*r.b;
  end when;
end RecordAfterWhen;
"#;

/// A whole-record write in the `when` releases every field it writes, so a
/// later statement reads each field's current value, not its `pre` value.
#[test]
fn a_later_statement_reads_the_fields_a_whole_record_write_leaves() {
    let compiled = Compiler::new()
        .model("RecordAfterWhen")
        .compile_str(RECORD_AFTER_WHEN, "RecordAfterWhen.mo")
        .unwrap_or_else(|error| panic!("RecordAfterWhen compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("RecordAfterWhen simulates");
    let y = column(&result, "y");
    for (time, y) in result.times.iter().zip(y) {
        if (*time - 0.5).abs() > 1.0e-6 {
            let expected = if *time > 0.5 { 21.0 } else { 0.0 };
            assert_eq!(*y, expected, "y at t = {time}");
        }
    }
}

/// A field the `when` writes as part of the whole record and a later
/// statement writes again has no owner where it is read in between.
#[test]
fn a_field_written_again_after_a_whole_record_write_is_refused_where_read() {
    let source = RECORD_AFTER_WHEN.replace(
        "  when c then\n    y := r.a + 10*r.b;\n  end when;\n",
        "  when c then\n    y := r.a;\n  end when;\n  when c then\n    r.a := 3;\n  end when;\n",
    );
    let error = Compiler::new()
        .model("RecordAfterWhen")
        .compile_str(&source, "RecordAfterWhenRewrite.mo")
        .err()
        .unwrap_or_else(|| panic!("a read between two writes of r.a is refused"));
    let rendered = format!("{error:?}");
    assert!(rendered.contains("sequential read of `r.a`"), "{rendered}");
}

fn simulate_section(source: &str) -> rumoca_sim::SimResult {
    let mut session = rumoca_compile::compile::Session::default();
    session.add_document("Probe.mo", source).unwrap();
    let compiled = session.compile_model("Probe").unwrap();
    simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 0.5625,
            dt: Some(0.0625),
            ..SimOptions::default()
        },
    )
    .unwrap()
}

#[test]
fn an_initial_guard_seeds_discrete_values_for_later_statements_and_events() {
    let result = simulate_section(
        r#"
model Probe
  Integer address(start = 1, fixed = true);
  Integer memory[2](each start = 0, each fixed = true);
  Integer readback(start = 0, fixed = true);
algorithm
  if initial() then
    memory := {1,2};
  end if;
  if time >= 0.25 then
    address := 2;
    if address > 1 then
      memory[address] := address + 10;
    end if;
    address := 1;
  end if;
  readback := memory[2];
end Probe;
"#,
    );
    assert!(column(&result, "address").iter().all(|&v| v == 1.0));
    assert!(column(&result, "memory[1]").iter().all(|&v| v == 1.0));
    let second = column(&result, "memory[2]");
    assert_eq!(column(&result, "readback"), second);
    assert_eq!(second.first(), Some(&2.0));
    assert_eq!(second.last(), Some(&12.0));
    for (&time, &value) in result.times.iter().zip(second) {
        assert_eq!(value, if time < 0.25 { 2.0 } else { 12.0 });
    }
}

#[test]
fn a_nested_if_uses_the_reaching_value_for_its_guard_and_index() {
    let result = simulate_section(
        r#"
model Probe
  Integer address(start = 1, fixed = true);
  Integer memory[2](each start = 0, each fixed = true);
algorithm
  if sample(0.125, 0.25) then
    address := 2;
    if address > 1 then
      memory[address] := address + 10;
    end if;
    address := 1;
  end if;
end Probe;
"#,
    );
    assert!(column(&result, "address").iter().all(|&v| v == 1.0));
    assert!(column(&result, "memory[1]").iter().all(|&v| v == 0.0));
    assert_eq!(column(&result, "memory[2]").last(), Some(&12.0));
}

#[test]
fn a_section_guard_observes_the_reaching_assignment_before_a_rewrite() {
    let result = simulate_section(
        r#"
model Probe
  Integer address(start = 1, fixed = true);
  Integer value(start = 0, fixed = true);
algorithm
  if initial() then
    value := 3;
  end if;
  address := if time >= 0.25 then 2 else 1;
  if address == 2 then
    value := 5;
  elseif address == 1 then
    value := 4;
  end if;
  address := 3;
end Probe;
"#,
    );
    assert!(column(&result, "address").iter().all(|&v| v == 3.0));
    for (&time, &value) in result.times.iter().zip(column(&result, "value")) {
        assert_eq!(value, if time >= 0.25 { 5.0 } else { 4.0 }, "t={time}");
    }
}

#[test]
fn a_compound_section_guard_keeps_its_time_event_and_reaching_value() {
    let result = simulate_section(
        r#"
model Probe
  Integer address(start = 1, fixed = true);
  Integer value(start = 0, fixed = true);
algorithm
  if initial() then
    value := 3;
  end if;
  address := 2;
  if address == 2 and time >= 0.25 then
    value := 5;
  elseif address == 1 then
    value := 4;
  end if;
  address := 1;
end Probe;
"#,
    );
    assert!(column(&result, "address").iter().all(|&v| v == 1.0));
    for (&time, &value) in result.times.iter().zip(column(&result, "value")) {
        assert_eq!(value, if time >= 0.25 { 5.0 } else { 3.0 }, "t={time}");
    }
}

#[test]
fn an_event_only_if_cannot_observe_an_intermediate_write() {
    let source = r#"
model Probe
  Integer address(start = 1, fixed = true);
  Integer value(start = 0, fixed = true);
algorithm
  if sample(0.125, 0.25) then
    address := 2;
    if change(address) then
      value := address;
    end if;
    address := 1;
  end if;
end Probe;
"#;
    assert_refusal(source, "sequential read of `address`");
    let through_call = source
        .replace(
            "model Probe",
            "function enabled
  input Integer index;
  output Boolean active;
algorithm
  active := index > 1;
end enabled;
model Probe",
        )
        .replace("change(address)", "enabled(address)");
    assert_refusal(&through_call, "sequential read of `address`");
}

#[test]
fn coincident_sample_regions_publish_current_values_in_source_order() {
    let advance = "when sample(0,0.125) then ticks:=pre(ticks)+1; end when;";
    for (sampling, expected) in [("0,0.125", 5.5), ("0.25,0.25", 5.5), ("0.0625,0.1875", 4.5)] {
        let read = format!("when sample({sampling}) then marker:=ticks+0.5; end when;");
        for (first, second, at_quarter, at_end) in [
            (advance, read.as_str(), 3.5, expected),
            (read.as_str(), advance, 2.5, 4.5),
        ] {
            let source = format!(
                r#"
model Probe
  Integer ticks(start=0,fixed=true);
  Real marker(start=0,fixed=true);
algorithm
  {first}
  {second}
end Probe;
"#
            );
            let result = simulate_section(&source);
            let quarter = result.times.iter().rposition(|&t| t == 0.25).unwrap();
            let marker = column(&result, "marker");
            assert_eq!(column(&result, "ticks").last(), Some(&5.0));
            assert_eq!(marker[quarter], at_quarter, "{source}");
            assert_eq!(marker.last(), Some(&at_end), "{source}");
        }
    }
}

#[test]
fn terminal_enters_from_the_last_sample_even_at_a_coincident_stop() {
    for (period, expected) in [("0.125", 5.0), ("0.1875", 4.0)] {
        let tick = format!("when sample(0,{period}) then ticks:=pre(ticks)+1; end when;");
        let finish = "when terminal() then marker:=pre(marker)+pre(ticks)+0.5; end when;";
        for (first, separator, last) in [
            (tick.as_str(), "algorithm", finish),
            (tick.as_str(), "", finish),
            (finish, "", tick.as_str()),
        ] {
            let source = format!(
                r#"
model Probe
  Integer ticks(start=0, fixed=true);
  Real marker(start=0, fixed=true);
algorithm
  {first}
{separator}
  {last}
end Probe;
"#
            );
            let result = simulate_section(&source);
            let marker = column(&result, "marker");
            assert!(marker[..marker.len() - 1].iter().all(|&value| value == 0.0));
            assert_eq!(column(&result, "ticks").last(), Some(&expected), "{source}");
            assert_eq!(marker.last(), Some(&(expected + 0.5)), "{source}");
        }
    }
}

#[test]
fn initialization_is_complete_before_the_first_tick_of_the_same_algorithm() {
    let seed = "when initial() then gain:=7; end when;";
    for (start, expected) in [("0", 35.0), ("0.125", 28.0)] {
        let tick = format!("when sample({start},0.125) then sum:=pre(sum)+gain; end when;");
        for (first, second) in [(seed, tick.as_str()), (tick.as_str(), seed)] {
            let source = format!(
                r#"
model Probe
  Integer gain(start=0,fixed=true);
  Integer sum(start=0,fixed=true);
  Integer summary(start=0,fixed=true);
algorithm
  {first}
  {second}
  when terminal() then summary:=gain+sum; end when;
end Probe;
"#
            );
            let result = simulate_section(&source);
            assert!(
                column(&result, "gain").iter().all(|&n| n == 7.0),
                "{source}"
            );
            assert_eq!(column(&result, "sum").last(), Some(&expected), "{source}");
            let (last, before) = column(&result, "summary").split_last().unwrap();
            assert!(before.iter().all(|&value| value == 0.0), "{source}");
            assert_eq!(*last, expected + 7.0, "{source}");
        }
    }
}

#[test]
fn ordinary_statements_on_either_side_of_a_sample_run_in_place() {
    for (threshold, schedule, early, late) in [
        ("0.25", "0,0.125", 16.0, 14.0),
        ("0.2", "0.125,0.25", 6.0, 6.0),
    ] {
        let assign = format!("x := if time >= {threshold} then 4 else 2;");
        let sample = format!("when sample({schedule}) then n := pre(n)+x; end when;");
        for (first, second, expected) in [(&assign, &sample, early), (&sample, &assign, late)] {
            let source = format!(
                r#"
model Probe
  Integer x(start=0,fixed=true);
  Integer n(start=0,fixed=true);
  Integer y(start=0,fixed=true);
algorithm
  {first}
  {second}
  y := 2*n;
end Probe;
"#
            );
            let result = simulate_section(&source);
            assert_eq!(column(&result, "n").last(), Some(&expected), "{source}");
            for (&n, &y) in column(&result, "n").iter().zip(column(&result, "y")) {
                assert_eq!(y, 2.0 * n, "{source}");
            }
        }
    }
}

#[test]
fn a_strict_time_crossing_observes_the_tick_without_repeating_it() {
    let result = simulate_section(
        r#"
model Probe
  Integer value(start=0, fixed=true);
  Integer total(start=0, fixed=true);
algorithm
  value := if time > 0.25 then 4 else 2;
  when sample(0,0.125) then total := pre(total) + value; end when;
end Probe;
"#,
    );
    for (time, value, total) in [
        (0.1875, 2.0, 4.0),
        (0.3125, 4.0, 6.0),
        (0.375, 4.0, 10.0),
        (0.5625, 4.0, 14.0),
    ] {
        let i = result.times.iter().rposition(|&t| t == time).unwrap();
        assert_eq!(column(&result, "value")[i], value, "at {time}");
        assert_eq!(column(&result, "total")[i], total, "at {time}");
    }
}

#[test]
fn a_sampled_section_keeps_initial_and_between_tick_assignments() {
    let result = simulate_section(
        r#"
model Probe
  Integer value(start=0,fixed=true);
  Integer total(start=0,fixed=true);
  Integer display(start=0,fixed=true);
algorithm
  if initial() then value := 2; end if;
  if time >= 0.25 then value := 4; end if;
  when sample(0.125,0.25) then total := pre(total)+value; end when;
  display := 2*total;
end Probe;
"#,
    );
    for (time, value, total) in [
        (0.0, 2.0, 0.0),
        (0.125, 2.0, 2.0),
        (0.25, 4.0, 2.0),
        (0.375, 4.0, 6.0),
    ] {
        let sample = result.times.iter().rposition(|&t| t == time).unwrap();
        assert_eq!(column(&result, "value")[sample], value);
        assert_eq!(column(&result, "total")[sample], total);
        assert_eq!(column(&result, "display")[sample], 2.0 * total);
    }
}

#[test]
fn a_guarded_pulse_updates_only_on_enabled_ticks() {
    for trigger in ["tick and time >= 0.25", "{tick and time >= 0.25}"] {
        let result = simulate_section(&format!(
            r#"
model Probe
  Boolean tick = sample(0.125, 0.125);
  Integer count(start=0, fixed=true);
algorithm
  when {trigger} then
    count := pre(count) + 1;
  end when;
end Probe;
"#
        ));
        for (time, expected) in [(0.125, 0.0), (0.25, 1.0), (0.375, 2.0), (0.5, 3.0)] {
            let row = result.times.iter().rposition(|&t| t == time).unwrap();
            assert_eq!(
                column(&result, "count")[row],
                expected,
                "{trigger} at {time}"
            );
        }
    }
}

#[test]
fn a_sampled_array_write_uses_the_tick_just_assigned() {
    let result = simulate_section(
        r#"
model Probe
  Integer tick(start = 0, fixed = true);
  discrete Real x[3](each start = 0, each fixed = true);
algorithm
  when sample(0.125, 0.125) then
    tick := pre(tick) + 1;
    if tick <= 3 then
      x[tick] := tick + 10;
    end if;
  end when;
end Probe;
"#,
    );
    let ticks = column(&result, "tick");
    assert_eq!(ticks.last(), Some(&4.0));
    for index in 1..=3 {
        let values = column(&result, &format!("x[{index}]"));
        for (&tick, &value) in ticks.iter().zip(values) {
            let index = f64::from(index);
            let expected = if tick >= index { index + 10.0 } else { 0.0 };
            assert_eq!(value, expected, "x[{index}] at tick {tick}");
        }
    }
}

#[test]
fn an_index_between_assignments_distinguishes_current_and_pre_values() {
    let result = simulate_section(
        r#"
model Probe
  Integer tick(start = 1, fixed = true);
  discrete Real x[2](each start = 0, each fixed = true);
algorithm
  when sample(0.125, 0.125) then
    tick := 2;
    x[tick] := tick;
    x[pre(tick)] := 10 + tick;
    tick := 1;
  end when;
end Probe;
"#,
    );
    assert_eq!(column(&result, "tick").last(), Some(&1.0));
    assert_eq!(column(&result, "x[1]").last(), Some(&12.0));
    assert_eq!(column(&result, "x[2]").last(), Some(&2.0));
}

#[test]
fn an_index_between_two_when_writes_keeps_the_refusal() {
    let source = r#"
model Probe
  Integer tick(start = 0, fixed = true);
  discrete Real x[2](each start = 0, each fixed = true);
algorithm
  when sample(0.125, 0.125) then tick := 1; end when;
  when sample(0.125, 0.125) then x[tick] := 1; end when;
  when sample(0.125, 0.125) then tick := 2; end when;
end Probe;
"#;
    assert_refusal(source, "sequential read of `tick`");
}

#[test]
fn an_event_guard_without_a_join_cannot_supply_an_index() {
    let source = r#"
model Probe
  Integer tick(start = 1, fixed = true);
  Boolean b = time >= 0.25;
  discrete Real x[2](each start = 0, each fixed = true);
algorithm
  when sample(0.125, 0.125) then
    if change(b) then tick := 2; end if;
    x[tick] := 7;
  end when;
end Probe;
"#;
    assert_refusal(source, "sequential read of `tick`");
    let top_level = source.replace(
        "  when sample(0.125, 0.125) then\n    if change(b) then tick := 2; end if;",
        "  if change(b) then tick := 2; end if;\n  when sample(0.125, 0.125) then",
    );
    assert_refusal(&top_level, "sequential read of `tick`");
}

#[test]
fn an_index_cannot_read_an_intermediate_value_through_change() {
    let source = r#"
model Probe
  Integer tick(start = 1, fixed = true);
  discrete Real x[2](each start = 0, each fixed = true);
algorithm
  when sample(0.125, 0.125) then
    tick := 2;
    x[if change(tick) then 2 else 1] := 42;
    tick := 1;
  end when;
end Probe;
"#;
    assert_refusal(source, "sequential read of `tick`");
}

#[test]
fn an_index_cannot_recover_an_intermediate_change_through_a_temporary() {
    let source = r#"
model Probe
  Integer tick(start = 1, fixed = true);
  Integer i(start = 1, fixed = true);
  discrete Real x[2](each start = 0, each fixed = true);
algorithm
  when sample(0.125, 0.125) then
    tick := 2;
    i := if change(tick) then 2 else 1;
    x[i] := 42;
    tick := 1;
  end when;
end Probe;
"#;
    assert_refusal(source, "sequential read of `tick`");
    let guard = source.replace(
        "i := if change(tick) then 2 else 1;\n    x[i] := 42;",
        "i := 2;\n    if change(tick) then x[i] := 42; end if;",
    );
    assert_refusal(&guard, "sequential read of `tick`");
    let previous = source.replace("if change(tick) then 2 else 1", "pre(tick)");
    let result = simulate_section(&previous);
    assert_eq!(column(&result, "x[1]").last(), Some(&42.0));
    assert_eq!(column(&result, "x[2]").last(), Some(&0.0));
}

#[test]
fn an_array_index_cannot_rely_on_an_unordered_earlier_when() {
    let source = r#"
model Probe
  Integer x[2](each start = 0, each fixed = true);
  Integer i(start = 1, fixed = true);
  Boolean b = time >= 0.25;
algorithm
  when b then i := 2; end when;
  when b then x[i] := 42; end when;
end Probe;
"#;
    assert_refusal(source, "sequential read of `i`");
    let nested = source.replace("x[i] := 42", "x[1 + pre(x[i])] := 1");
    assert_refusal(&nested, "sequential read of `i`");
}

#[test]
fn an_array_update_also_needs_a_reaching_definition_of_its_base() {
    let source = r#"
model Probe
  Integer i(start = 1, fixed = true);
  Boolean b = time >= 0.25;
  discrete Real x[2](each start = 0, each fixed = true);
algorithm
  when sample(0.125, 0.125) then
    i := 2;
    if change(b) then x[1] := 7; end if;
    x[i] := 8;
  end when;
end Probe;
"#;
    assert_refusal(source, "sequential read of `x`");
    let separate = source.replace(
        "if change(b) then x[1] := 7; end if;",
        "x[1] := 7;\n  end when;\n  when b then",
    );
    assert_refusal(&separate, "sequential read of `x`");
}

#[test]
fn a_discrete_read_after_write_uses_the_word_at_the_assignment() {
    let result = simulate_section(
        r#"
model Probe
  Integer word(start=0, fixed=true);
  Integer mem(start=0, fixed=true);
  Integer outputWord(start=0, fixed=true);
algorithm
  if initial() then
    mem := 2;
  end if;
  if time >= 0.25 then
    word := 11;
    mem := word;
  end if;
  word := mem;
  outputWord := word;
end Probe;
"#,
    );
    for name in ["mem", "word", "outputWord"] {
        let data = column(&result, name);
        assert_eq!((data[0], data.last()), (2., Some(&11.)), "{name}");
    }
}

#[test]
fn reassigning_a_temporary_does_not_change_an_earlier_use() {
    let result = simulate_section(
        r#"
model Probe
  Integer x;
  Integer y;
algorithm
  x := if time >= 0.25 then 1 else 2;
  y := x + 5;
  x := 10*y;
end Probe;
"#,
    );
    let x = column(&result, "x");
    let y = column(&result, "y");
    assert_eq!((x[0], y[0]), (70., 7.));
    assert_eq!((x.last(), y.last()), (Some(&60.), Some(&6.)));
}

#[test]
fn a_cycle_through_an_external_equation_remains_a_current_read() {
    let source = r#"
model Probe
  Integer word(start=0, fixed=true);
  Integer mem(start=0, fixed=true);
  Integer outputWord(start=0, fixed=true);
  Integer other = mem;
algorithm
  if initial() then
    mem := 2;
  end if;
  if time >= 0.25 then
    word := other + 1;
    mem := word;
  end if;
  word := mem;
  outputWord := word;
end Probe;
"#;
    assert_refusal(source, "current-value dependency cycle");
}

#[test]
fn a_true_if_keeps_reading_new_values_while_a_when_holds_its_sample() {
    for (keyword, expected) in [("if", 12.), ("when", 3.)] {
        let result = simulate_section(&format!(
            r#"
model Probe
  Integer memory(start=1, fixed=true);
  Integer readback(start=-1, fixed=true);
algorithm
  if initial() then
    memory := 2;
  end if;
  if time >= 0.25 then
    memory := 11;
  end if;
  {keyword} time >= 0.125 then
    readback := memory + 1;
  end {keyword};
end Probe;
"#,
        ));
        let values = column(&result, "readback");
        assert_eq!(values[0], -1.);
        assert!(values.contains(&3.));
        assert_eq!(values.last(), Some(&expected), "{keyword}");
    }
}

#[test]
fn a_discrete_assignment_sequence_publishes_both_final_values() {
    let result = simulate_section(
        r#"
model Probe
  Integer x;
  Integer y;
algorithm
  x := if time >= 0.25 then 1 else 2;
  x := 10*x + 1;
  y := x + 5;
end Probe;
"#,
    );
    let x = column(&result, "x");
    let y = column(&result, "y");
    assert_eq!((x[0], y[0]), (21.0, 26.0));
    assert_eq!((x.last(), y.last()), (Some(&11.0), Some(&16.0)));
    for (&x, &y) in x.iter().zip(y) {
        assert_eq!(y, x + 5.0);
    }
}

#[test]
fn all_paths_of_a_discrete_section_supply_the_following_read() {
    let source = r#"
model Probe
  Integer address;
  Integer value;
  Integer copy;
algorithm
  address := if time >= 0.25 then 2 else 1;
  if address == 2 then
    value := 5;
  elseif address == 1 then
    value := 4;
  else
    value := 0;
  end if;
  copy := 2*value;
  address := 3;
end Probe;
"#;
    let result = simulate_section(source);
    assert!(column(&result, "address").iter().all(|&v| v == 3.0));
    for ((&t, &v), &copy) in result
        .times
        .iter()
        .zip(column(&result, "value"))
        .zip(column(&result, "copy"))
    {
        assert_eq!(v, if t >= 0.25 { 5.0 } else { 4.0 }, "t={t}");
        assert_eq!(copy, 2.0 * v, "t={t}");
    }
    let missing = source.replace("  else\n    value := 0;\n", "");
    assert_refusal(&missing, "multi-output algorithm");
    let early_read = source.replace("elseif address == 1", "elseif value == 1");
    assert_refusal(&early_read, "multi-output algorithm");
    let missing_arm = source.replace("    value := 4;", "    copy := 4;");
    assert_refusal(&missing_arm, "multi-output algorithm");
}

#[test]
fn a_discrete_sequence_does_not_create_implicit_memory() {
    let source = r#"
model Probe
  Integer x;
  Integer y;
algorithm
  x := y;
  y := 1;
end Probe;
"#;
    assert_refusal(source, "multi-output algorithm");
}

#[test]
fn a_discrete_sequence_cannot_observe_an_intermediate_edge() {
    let source = r#"
model Probe
  Boolean x;
  Boolean y;
algorithm
  x := time >= 0.25;
  y := edge(x);
  x := false;
end Probe;
"#;
    assert_refusal(source, "multi-output algorithm");
}

fn assert_refusal(source: &str, reason: &str) {
    let mut session = rumoca_compile::compile::Session::default();
    session.add_document("Probe.mo", source).unwrap();
    let error = session.compile_model("Probe").unwrap_err().to_string();
    assert!(error.contains(reason), "{error}");
}
