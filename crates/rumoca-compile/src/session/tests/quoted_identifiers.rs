//! MLS §§2.3.1, 5.3. A quoted identifier is one declaration, even with a dot.

use super::Session;
use rumoca_core::VarName;

const PACKAGE: &str = "
package Q
  model 'a.b' Real x(start=1,fixed=true); equation der(x)=-x; end 'a.b';
  model User 'a.b' part; end User;
end Q;";

fn check_variable(source: &str, model: &str, variable: &str) {
    let mut session = Session::default();
    session.add_document("Q.mo", source).expect("source parses");
    let compiled = session
        .compile_model(model)
        .unwrap_or_else(|error| panic!("{model} failed: {error:#}"));
    assert!(
        compiled
            .flat
            .variables
            .contains_key(&VarName::intern(variable))
    );
    let report = session.compile_model_strict_reachable_uncached_with_recovery(model);
    assert!(report.requested_succeeded(), "{report:?}");
    assert_eq!(report.requested_model, model);
}

#[test]
fn packaged_class() {
    check_variable(PACKAGE, "Q.'a.b'", "x");
}

#[test]
fn component_type() {
    check_variable(PACKAGE, "Q.User", "part.x");
}

#[test]
fn top_level_class() {
    check_variable("model 'a.b' Real x=1; end 'a.b';", "'a.b'", "x");
}

#[test]
fn escaped_quote_and_nested_component_keep_their_boundaries() {
    check_variable(
        r#"package 'a.\'b'
          model 't.u' Real 'x.y'=1; end 't.u';
          model User 't.u' 'p.q'; end User;
        end 'a.\'b';"#,
        r#"'a.\'b'.User"#,
        "'p.q'.'x.y'",
    );
}

#[test]
fn bare_name_is_qualified_by_within() {
    let mut session = Session::default();
    session
        .add_document("Q.mo", "within Q; model 'a.b' Real x=1; end 'a.b';")
        .expect("source parses");
    assert_eq!(session.qualify_model_name("Q.mo", "'a.b'"), "Q.'a.b'");
}

#[test]
fn quoted_and_nested_declarations_are_distinct() {
    let source = "package Q
        model 'a.b' Real one=1; end 'a.b';
        package a model b Real two=2; end b; end a;
      end Q;";
    let mut session = Session::default();
    session.add_document("Q.mo", source).expect("source parses");
    let tree = session.resolved().expect("Q resolves").into_inner();
    let quoted = tree.definitions.classes["Q"].classes["'a.b'"]
        .def_id
        .unwrap();
    let nested = tree.definitions.classes["Q"].classes["a"].classes["b"]
        .def_id
        .unwrap();
    assert_ne!(quoted, nested);
    assert_eq!(
        tree.get_class_by_qualified_name("Q.'a.b'").unwrap().def_id,
        Some(quoted)
    );
    assert_eq!(
        tree.get_class_by_qualified_name("Q.a.b").unwrap().def_id,
        Some(nested)
    );
}
