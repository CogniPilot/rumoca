//! A function's declaration decides which call shape is checked (MLS §5.3).

use super::Session;

const BASE: &str = r#"
package Algebra
  function pair
    input Real a[1];
    output Real b[2];
  algorithm
    b := {a[1], -a[1]};
  end pair;

  function adjust
    input Real a;
    input Real b;
    output Real y;
  algorithm
    y := a+b;
  end adjust;
end Algebra;
"#;

fn compile(declaration: &str, equation: &str) -> anyhow::Result<()> {
    let mut session = Session::default();
    let source = format!(
        "{BASE}
         model Probe
           {declaration}
           input Real x;
           Real answer[2];
         equation
           {equation}
         end Probe;"
    );
    session.add_document("Probe.mo", &source)?;
    session.compile_model("Probe")?;
    Ok(())
}

#[test]
fn local_short_function_owns_its_array_shape() {
    compile(
        "function diagonal = Algebra.pair;",
        "answer = diagonal({x});",
    )
    .unwrap();
}

#[test]
fn imported_function_owns_its_array_shape() {
    compile("import diagonal = Algebra.pair;", "answer = diagonal({x});").unwrap();
}

#[test]
fn local_short_function_owns_its_arity() {
    compile(
        "function sin = Algebra.adjust;",
        "answer = {sin(x,1), sin(2,x)};",
    )
    .unwrap();
}

#[test]
fn the_intrinsic_still_requires_a_matrix_result() {
    let error = compile("", "answer = diagonal({x});").unwrap_err();
    assert!(format!("{error:#}").contains("ET002"), "{error:#}");
}
