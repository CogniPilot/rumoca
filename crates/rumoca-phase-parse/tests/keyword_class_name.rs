//! A class named with a reserved keyword (`function outer`) is refused at that
//! name (MLS 3.7 §2.3.3): the error names the keyword and points at it, not at
//! an earlier token the parser's lookahead started from.

const FIRST: &str = "package P\n  function outer\n    input Real x;\n    output Real y;\n  algorithm\n    y := x;\n  end outer;\n  function Matrix\n    input Real x;\n    output Real y;\n  algorithm\n    y := x;\n  end Matrix;\nend P;\n";
const AFTER: &str = "package P\n  constant Real a = 1;\n  function outer\n    input Real x;\n    output Real y;\n  algorithm\n    y := x;\n  end outer;\nend P;\n";
const TOP: &str =
    "function outer\n  input Real x;\n  output Real y;\nalgorithm\n  y := x;\nend outer;\n";

#[track_caller]
fn assert_refused_at_the_name(source: &str) {
    let errors = rumoca_phase_parse::parse_to_ast_with_errors(source, "P.mo")
        .expect_err("a reserved keyword is no class name");
    let first = errors.first().expect("one error at least");
    let text = format!("{first:?}");
    assert!(
        text.contains("`outer`") && text.contains("class name"),
        "{text}"
    );
    let at = source.find("outer").expect("the fixture names outer");
    assert_eq!(first.span().start.0, at, "{text}");
}

#[test]
fn a_keyword_class_name_is_refused_at_the_name() {
    assert_refused_at_the_name(FIRST);
    assert_refused_at_the_name(AFTER);
    assert_refused_at_the_name(TOP);
}

/// `class extends` and `operator function` keep their meaning.
#[test]
fn class_extends_and_operator_functions_still_parse() {
    let source = "package P\n  model A\n    Real x;\n  end A;\n  model B\n    extends A;\n  end B;\n  operator record C\n    Real re;\n    encapsulated operator function '+'\n      import P.C;\n      input C a;\n      input C b;\n      output C c;\n    algorithm\n      c := a;\n    end '+';\n  end C;\nend P;\n";
    rumoca_phase_parse::parse_to_ast_with_errors(source, "P.mo").expect("valid Modelica parses");
}
