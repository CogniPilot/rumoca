//! Cataloged foreign String functions at translation (MLS 3.7 §12.9;
//! SPEC_0040 FLAT-C06).
//!
//! The comparison, length and substring operations in
//! `Modelica.Utilities.Strings` are external C functions. Their String
//! operands exist only at translation, so their bodies execute there, and a
//! constant bound to their result is the value the C source gives.

use rumoca::Compiler;
use rumoca_core::{Expression, Statement};
use rumoca_sim::{SimOptions, simulate_dae};

const PACKAGE: &str = r#"
package Lib
  type Compare = enumeration(Less, Equal, Greater);
  pure function compare
    input String string1;
    input String string2;
    input Boolean caseSensitive = true;
    output Compare result;
  external "C" result = ModelicaStrings_compare(string1, string2, caseSensitive);
  end compare;
  function isEqual
    input String string1;
    input String string2;
    input Boolean caseSensitive = true;
    output Boolean identical;
  algorithm
    identical := compare(string1, string2, caseSensitive) == Compare.Equal;
  end isEqual;
  pure function length
    input String string;
    output Integer result;
  external "C" result = ModelicaStrings_length(string);
  end length;
  pure function slice
    input String text;
    input Integer start;
    input Integer stop;
    output String part;
  external "C" part = ModelicaStrings_substring(text, start, stop);
  end slice;
  model Slices
    constant String label = "Dy01";
    constant String primary = slice(label, 1, 1);
    parameter String secondary = slice(label, 2, 2);
    parameter Integer suffixSize = length(slice(label, 3, 5));
    parameter Boolean selected = primary == "D" and secondary == "y";
    Real n = if selected then suffixSize else 0;
  end Slices;
  model Equality
    constant Boolean same = isEqual("CO2", "CO2");
    constant Boolean differs = isEqual("CO2", "N2");
    constant Boolean folded = isEqual("co2", "CO2", false);
    constant Boolean exact = isEqual("co2", "CO2");
    Real n = (if same then 1 else 0) + (if differs then 10 else 0)
      + (if folded then 100 else 0) + (if exact then 1000 else 0);
  end Equality;
  model Ordering
    constant Boolean less = compare("CO", "CO2") == Compare.Less;
    constant Boolean greater = compare("N2", "CO2") == Compare.Greater;
    constant Boolean equal = compare("N2", "N2") == Compare.Equal;
    constant Boolean notLess = compare("N2", "CO2") == Compare.Less;
    Real n = (if less then 1 else 0) + (if greater then 10 else 0)
      + (if equal then 100 else 0) + (if notLess then 1000 else 0);
  end Ordering;
  model Length
    constant Integer n = length("CO2");
    constant Integer empty = length("");
    Real count = n + 10*empty;
  end Length;
  function positions
    input String text;
    output Integer indices[length(text)];
  algorithm
    for i in 1:size(indices,1) loop
      indices[i] := i;
    end for;
  end positions;
  model StringExtent
    constant Integer first[:] = positions("πa");
    constant Integer second[:] = positions("ab");
    Real count = 10 * sum(first) + sum(second);
  end StringExtent;
  pure function digest
    input String text;
    output Integer result;
    external "C" result = ModelicaStrings_hashString(text);
  end digest;
  function wrapped
    input String text;
    output Integer result;
  algorithm
    result := digest(text);
  end wrapped;
  model Seeds
    parameter String label = "UniformNoise.uniformNoise1";
    parameter Boolean automatic = true;
    parameter Integer chosen(fixed=false);
    parameter Integer ascii = digest("a");
    parameter Integer unicode = digest("é𝄞");
    parameter Integer empty = digest("");
    Real v = chosen*time;
    Real a = ascii*time;
    Real b = unicode*time;
    Real c = empty*time;
  initial equation
    chosen = if automatic then wrapped(label) else 7;
  end Seeds;
  pure function misdeclared
    input String string1;
    input String string2;
    output Real result;
  external "C" result = ModelicaStrings_compare(string1, string2);
  end misdeclared;
  model Misdeclared
    constant Real r = misdeclared("a", "b");
    Real y = r;
  end Misdeclared;
  pure function octets
    input String text;
    output Integer bytes[:];
  external "builtin" utf8Octets(text, bytes);
  end octets;
  function digit
    input String text;
    input Integer position=1;
    output Integer next;
    output Integer value;
    output Integer byteCount;
  protected
    Integer bytes[:]=octets(text);
  algorithm
    next := position + 1;
    value := bytes[position] - 48;
    byteCount := size(bytes,1);
  end digit;
  function unpack
    input String text;
    input Integer count;
    output Integer values[count];
  protected
    Integer next;
  algorithm
    for i in 1:count loop
      (next,values[i]) := digit(text,2*i-1);
      assert(next == 2*i,"wrong position");
    end for;
  end unpack;
  function checkReceivers
    input String text;
    output Integer result;
  protected
    Integer pair[2];
  algorithm
    (pair[1],pair[2],pair[1]) := digit(text);
    (,pair[2]) := digit(text,3);
    result := 10*pair[1] + pair[2] + digit(text);
  end checkReceivers;
  model Position
    parameter Integer after = digit("7",1);
    Real y = after*time;
  end Position;
  model ScaledPosition
    parameter Integer scale = 3;
    parameter Boolean automatic = true;
    parameter Integer after = scale*digit("7",1);
    parameter Integer position(fixed=false);
    Real y = (after + position)*time;
  initial equation
    position = if automatic then digit("7",1) else 8;
  end ScaledPosition;
  model Digits
    parameter Integer bits[3] = unpack("1 2 3",3);
    Real y = (100*bits[1] + 10*bits[2] + bits[3])*time;
  end Digits;
  model SizedDigits
    parameter Integer width = 3;
    parameter Integer gain = 2;
    parameter String text = "6 2 4";
    parameter Integer bits[width] = unpack(text,width);
    Real y = (100*bits[1] + 10*bits[2] + bits[3])*gain*time;
  end SizedDigits;
  model Receivers
    parameter Integer result = checkReceivers("7 9");
    Real y = result*time;
  end Receivers;
  type Bit = enumeration(Off, On, Unknown);
  type Other = enumeration(On, Off, Unknown);
  function decode
    input String row;
    output Bit bits[3];
  protected
    Integer bytes[:]=octets(row);
  algorithm
    for i in 1:3 loop
      bits[i] := if bytes[i]==48 then Bit.Off elseif bytes[i]==49 then Bit.On else Bit.Unknown;
    end for;
  end decode;
  model Memory
    parameter Bit bits[3]=decode("10x");
    parameter Bit first=bits[1];
    parameter Other other=Other.Off;
    Real y = (if first==Bit.On and bits[2]==Bit.Off and bits[3]==Bit.Unknown and other==Other.Off then 7 else -1)*time;
  end Memory;
  function firstBit
    input String row;
    output Bit first;
  protected
    Bit bits[3]=decode(row);
  algorithm
    first := bits[1];
  end firstBit;
  model InitialBit
    parameter String row="10x";
    parameter Bit first(fixed=false);
    Real y = (if first==Bit.On then 7 else -1)*time;
  initial algorithm
    first := firstBit(row);
    assert(first==Bit.On, "unexpected bit");
  end InitialBit;
  model Packet
    parameter String format;
    parameter Integer value=5;
    Integer bytes[2];
  algorithm
    when initial() then
      bytes := if "v"+format == "v4" then {4,value} else {7,2*value};
    end when;
  end Packet;
  model Packets
    Packet first(format="4");
    Packet second(format="7");
    Real y=1000*first.bytes[1]+100*first.bytes[2]+10*second.bytes[1]+second.bytes[2];
  end Packets;
  pure function scan
    input String text;
    input Integer startIndex = 1;
    input Boolean unsigned = false;
    output Integer following;
    output Integer number;
    external "C" ModelicaStrings_scanInteger(text,startIndex,unsigned,following,number);
  end scan;
  pure function firstToken
    input String text;
    input Integer startIndex = 1;
    output Integer nextIndex;
    external "C" nextIndex = ModelicaStrings_skipWhiteSpace(text,startIndex);
  end firstToken;
  function word
    input String text;
    output Integer value;
  protected
    Integer next, high, low;
  algorithm
    (next,high) := scan(text);
    (next,low) := scan(text,firstToken(text,next),true);
    assert(next == length(text)+1,"bad second number");
    value := 100*high + low;
  end word;
  model IntegerTokens
    parameter Integer bits = word(" -13   42");
    Real y = bits*time;
  end IntegerTokens;
  model InitialFormat
    parameter String format="4";
    parameter Integer value=7;
    parameter Integer tag(fixed=false);
    Real y = tag*time;
  initial algorithm
    tag := if format == "4" then value else 0;
  end InitialFormat;
end Lib;
"#;

#[test]
fn integer_tokens_preserve_the_index_and_value_across_nested_scans() {
    assert_eq!(last("Lib.IntegerTokens", "y"), -1258.0);
}

#[test]
fn folding_a_scanner_requires_its_direct_arguments_in_abi_order() {
    let args = "text,startIndex,unsigned,following,number";
    for (arguments, fold) in [
        (args, true),
        ("text,startIndex,unsigned,number,following", false),
        ("text,startIndex+1,unsigned,following,number", false),
    ] {
        let source = PACKAGE.replace(args, arguments);
        let flat = Compiler::new()
            .model("Lib.IntegerTokens")
            .compile_str_flat(&source, "Tokens.mo")
            .expect("each example has a legal external declaration");
        let binding = &flat.variables[&rumoca_core::VarName::new("bits")].binding;
        if fold {
            assert!(
                matches!(
                    binding,
                    Some(Expression::Literal {
                        value: rumoca_core::Literal::Integer(-1258),
                        ..
                    })
                ),
                "{binding:?}"
            );
        } else {
            assert!(
                matches!(binding, Some(Expression::FunctionCall { .. })),
                "{binding:?}"
            );
        }
    }
}

/// The value of `variable` at the end of a short simulation of `model`.
fn last(model: &str, variable: &str) -> f64 {
    last_with_parameters(model, variable, vec![])
}

fn last_with_parameters(model: &str, variable: &str, param_overrides: Vec<(String, f64)>) -> f64 {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(PACKAGE, "Lib.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            param_overrides,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"));
    let column = result
        .names
        .iter()
        .position(|name| name == variable)
        .unwrap_or_else(|| panic!("{variable} is recorded"));
    *result.data[column].last().expect("trace is nonempty")
}

#[test]
fn an_expression_uses_the_first_output_of_a_translation_call() {
    assert_eq!(last("Lib.Position", "y"), 2.0);
}

#[test]
fn selecting_the_first_output_preserves_the_enclosing_parameters() {
    assert_eq!(last("Lib.ScaledPosition", "y"), 8.0);
    assert_eq!(
        last_with_parameters(
            "Lib.ScaledPosition",
            "y",
            vec![("scale".into(), 5.0), ("automatic".into(), 0.0)],
        ),
        18.0
    );
}

#[test]
fn a_declared_dimension_fixes_the_scanner_width_but_not_an_unrelated_parameter() {
    assert_eq!(last("Lib.SizedDigits", "y"), 1248.);
    assert_eq!(
        last_with_parameters("Lib.SizedDigits", "y", vec![("gain".into(), 3.)]),
        1872.
    );
}

#[test]
fn truncated_tuple_receivers_update_individual_array_elements() {
    assert_eq!(last("Lib.Digits", "y"), 123.0);
}

#[test]
fn omitted_and_repeated_receivers_keep_their_output_positions() {
    assert_eq!(last("Lib.Receivers", "y"), 41.0);
}

#[test]
fn decoded_array_elements_retain_their_declared_enumeration() {
    assert_eq!(last("Lib.Memory", "y"), 7.0);
}

#[test]
fn initial_algorithm_can_decode_a_fixed_string_into_an_enumeration() {
    assert_eq!(last("Lib.InitialBit", "y"), 7.0);
}

#[test]
fn an_event_uses_each_instances_fixed_string_and_keeps_the_payload_tunable() {
    assert_eq!(last("Lib.Packets", "y"), 4580.);
    assert_eq!(
        last_with_parameters(
            "Lib.Packets",
            "y",
            vec![("first.value".into(), 2.), ("second.value".into(), 3.)],
        ),
        4276.
    );
}

#[test]
fn a_fixed_string_in_an_initial_algorithm_leaves_a_numeric_input_tunable() {
    assert_eq!(last("Lib.InitialFormat", "y"), 7.);
    assert_eq!(
        last_with_parameters("Lib.InitialFormat", "y", vec![("value".into(), 2.)]),
        2.
    );
}

#[test]
fn an_event_keeps_unproven_strings_and_translation_only_calls_symbolic() {
    for (condition, is_call) in [
        (r#"version == "4""#, false),
        ("length(fixedName) == 1", true),
    ] {
        let source = format!(
            r#"
model Probe
  pure function length
    input String text;
    output Integer count;
    external "C" count = ModelicaStrings_length(text);
  end length;
  parameter String fixedName = "4";
  parameter Boolean legacy = true;
  parameter String version = if legacy then fixedName else "7";
  Integer code;
algorithm
  when initial() then
    code := if {condition} then 4 else 7;
  end when;
end Probe;
"#
        );
        let mut session = rumoca_compile::Session::default();
        session.add_document("Probe.mo", &source).unwrap();
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery("Probe")
            .unwrap();
        let [Statement::When { blocks, .. }] = flat.algorithms[0].statements.as_slice() else {
            panic!("the event remains an algorithm");
        };
        let Statement::Assignment {
            value: Expression::If { branches, .. },
            ..
        } = &blocks[0].stmts[0]
        else {
            panic!("the event choice remains open for {condition}");
        };
        let Expression::Binary { lhs, .. } = &branches[0].0 else {
            panic!("the comparison remains open for {condition}");
        };
        if is_call {
            assert!(matches!(lhs.as_ref(), Expression::FunctionCall { .. }));
        } else {
            assert!(
                matches!(lhs.as_ref(), Expression::VarRef { name, .. } if name.as_str() == "version")
            );
        }
    }
}

#[test]
fn ap_binding_requires_explicit_purity_and_standard_interface() {
    let source = r#"
      model Signature
        pure function digest
          input String text;
          output Integer code;
          external "C" code = ModelicaStrings_hashString(text);
        end digest;
        parameter Real n = digest("oops");
        Real x = n*time;
      end Signature;
    "#;
    for (from, to) in [
        ("pure function", "function"),
        ("(text);", "(text) annotation(Library=\"Custom\");"),
        ("(text);", "(\"constant\");"),
        ("Integer code", "Real code"),
        ("hashString", "hashOther"),
    ] {
        let mut session = rumoca_compile::Session::default();
        session
            .add_document("Signature.mo", &source.replace(from, to))
            .unwrap();
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery("Signature")
            .unwrap();
        assert!(
            flat.functions
                .values()
                .any(|function| function.external.is_some()),
            "{from} -> {to}"
        );
    }
}

#[test]
fn signed_ap_hash_uses_utf8_and_handles_empty_input() {
    assert_eq!(last("Lib.Seeds", "a"), -357_913_953.0);
    assert_eq!(last("Lib.Seeds", "b"), -1_148_674_835.0);
    assert_eq!(last("Lib.Seeds", "c"), -1_431_655_766.0);
}

#[test]
fn fixed_string_call_leaves_the_enclosing_initial_choice_tunable() {
    assert_eq!(last("Lib.Seeds", "v"), -1_017_887_075.0);
    assert_eq!(
        last_with_parameters("Lib.Seeds", "v", vec![("automatic".into(), 0.0)]),
        7.0
    );
}

#[test]
fn string_equality_of_literals_is_decided_at_translation() {
    assert_eq!(
        last("Lib.Equality", "n"),
        101.0,
        "equal strings and case-folded equal strings are equal; the others are not"
    );
}

#[test]
fn string_comparison_returns_the_literal_of_its_declared_enumeration() {
    assert_eq!(
        last("Lib.Ordering", "n"),
        111.0,
        "a prefix is Less, a later byte is Greater, the same string is Equal"
    );
}

#[test]
fn string_length_is_its_byte_count_at_translation() {
    assert_eq!(last("Lib.Length", "count"), 3.0);
}

#[test]
fn a_string_derived_result_shape_is_local_to_its_call() {
    assert_eq!(last("Lib.StringExtent", "count"), 63.0);
}

#[test]
fn slices_from_a_renamed_external_feed_other_translation_reads() {
    assert_eq!(last("Lib.Slices", "n"), 2.0);
}

#[test]
fn an_interface_outside_the_catalog_row_is_not_evaluated() {
    assert_compare_refused(PACKAGE, "Lib.Misdeclared");
}

#[test]
fn an_ordinal_result_requires_the_declared_literal_order() {
    let reversed = PACKAGE.replace(
        "enumeration(Less, Equal, Greater)",
        "enumeration(Greater, Equal, Less)",
    );
    assert_compare_refused(&reversed, "Lib.Ordering");
}

fn assert_compare_refused(package: &str, model: &str) {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(package, "Lib.mo")
        .expect("the declaration compiles with its call unevaluated");
    let options = SimOptions {
        t_end: 1.0,
        dt: Some(0.5),
        ..SimOptions::default()
    };
    let error = simulate_dae(&compiled.dae, &options)
        .map(|_| ())
        .expect_err("the external declaration does not match the compare interface");
    let text = format!("{error:?}");
    assert!(
        text.contains("ModelicaStrings_compare"),
        "the refusal names the entry point: {text}"
    );
}

const MSL_PROBE: &str = r#"
model MslStrings
  import Modelica.Utilities.Strings;
  import Modelica.Utilities.Types.Compare;
  constant Boolean same = Strings.isEqual("CO2", "CO2");
  constant Boolean folded = Strings.isEqual("co2", "CO2", false);
  constant Boolean exact = Strings.isEqual("co2", "CO2");
  constant Boolean less = Strings.compare("CO", "CO2") == Compare.Less;
  constant Integer n = Strings.length(Strings.substring("gas:CO2", 5, 7));
  Real code = (if same then 1 else 0) + (if folded then 10 else 0)
    + (if exact then 100 else 0) + (if less then 1000 else 0) + 10000*n;
end MslStrings;
"#;

#[test]
fn the_msl_string_functions_fold_at_translation() {
    let root = rumoca_core::required_msl_root(env!("CARGO_MANIFEST_DIR"));
    let compiled = Compiler::new()
        .model("MslStrings")
        .source_root(root.to_string_lossy().as_ref())
        .compile_str(MSL_PROBE, "MslStrings.mo")
        .unwrap_or_else(|error| panic!("MslStrings compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("MslStrings simulates: {error:?}"));
    let column = result
        .names
        .iter()
        .position(|name| name == "code")
        .expect("code is recorded");
    assert_eq!(
        *result.data[column].last().expect("trace is nonempty"),
        31011.0,
        "isEqual, case-folded isEqual, compare Less and the length of an MSL substring"
    );
}
