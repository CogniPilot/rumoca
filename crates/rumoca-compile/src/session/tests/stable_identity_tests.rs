//! A declaration's identity does not depend on what the session held before:
//! a model compiled after an edit to a document it does not use is the model
//! a fresh session builds from the same final sources.

use super::*;

const EARLIER_BEFORE: &str = r#"
package PA
  constant Real k = 1;
end PA;
"#;

/// The same package with three classes ahead of its constant: every
/// declaration merged after it used to be renumbered.
const EARLIER_AFTER: &str = r#"
package PA
  model Extra1
    Real q;
  equation
    q = 1;
  end Extra1;
  record Extra2
    Real r;
  end Extra2;
  connector Extra3
    Real e;
    flow Real f;
  end Extra3;
  constant Real k = 1;
end PA;
"#;

const LATER: &str = r#"
connector Pin
  Real v;
  flow Real i;
end Pin;
record Params
  Real R = 2;
  Real C = 3;
end Params;
partial model TwoPin
  Pin p;
  Pin n;
  Real v;
equation
  v = p.v - n.v;
  p.i + n.i = 0;
end TwoPin;
model Res
  extends TwoPin;
  parameter Params par;
equation
  v = par.R * p.i;
end Res;
model Cap
  extends TwoPin;
  parameter Params par;
  Real x(start = 1);
equation
  der(x) = v / par.C;
  x = p.i;
end Cap;
model Gnd
  Pin p;
equation
  p.v = 0;
end Gnd;
model B
  Res r;
  Cap c;
  Gnd g;
equation
  connect(r.p, c.p);
  connect(r.n, c.n);
  connect(r.n, g.p);
end B;
"#;

/// `B`'s DAE in full, identities included.
fn dae_of_b(session: &mut Session) -> String {
    match session.compile_model_phases("B").expect("B compiles") {
        PhaseResult::Success(result) => format!("{:#?}", result.dae),
        other => panic!("expected B to compile, got {other:?}"),
    }
}

fn session_with(earlier: &str) -> Session {
    let mut session = Session::default();
    session.add_document("a.mo", earlier).expect("a.mo parses");
    session.add_document("b.mo", LATER).expect("b.mo parses");
    session
}

/// The fields of a DAE's wire form that still depend on what else the session
/// holds, each with why. The row below compares everything else; a field
/// leaves this list when its cause is fixed.
const STILL_SESSION_DEPENDENT: &[(&str, &str)] = &[
    (
        "source_map",
        "it holds the text of every document, and a reused DAE keeps the old text",
    ),
    (
        "flat_type_ids",
        "a type id is still a counter over the whole tree",
    ),
];

/// `value` without the [`STILL_SESSION_DEPENDENT`] fields, at any depth, and
/// how often each was removed.
fn session_independent_part(value: &mut serde_json::Value, removed: &mut [usize]) {
    match value {
        serde_json::Value::Object(fields) => {
            for (index, (field, _)) in STILL_SESSION_DEPENDENT.iter().enumerate() {
                removed[index] += usize::from(fields.remove(*field).is_some());
            }
            for field in fields.values_mut() {
                session_independent_part(field, removed);
            }
        }
        serde_json::Value::Array(items) => {
            for item in items {
                session_independent_part(item, removed);
            }
        }
        _ => {}
    }
}

/// `B`'s DAE as its wire form, without the fields that are still
/// session-dependent. Each such field must be present, so a renamed field
/// cannot silently widen the exclusion.
fn model_of_b(session: &mut Session) -> serde_json::Value {
    match session.compile_model_phases("B").expect("B compiles") {
        PhaseResult::Success(result) => {
            let mut dae = serde_json::to_value(&result.dae).expect("the DAE serializes");
            let mut removed = vec![0; STILL_SESSION_DEPENDENT.len()];
            session_independent_part(&mut dae, &mut removed);
            for ((field, why), count) in STILL_SESSION_DEPENDENT.iter().zip(removed) {
                assert!(count > 0, "the DAE has no `{field}` ({why})");
            }
            dae
        }
        other => panic!("expected B to compile, got {other:?}"),
    }
}

/// Compile `B`, edit an earlier document `B` does not use, and compile `B`
/// again: the model is the one a fresh session gives for the final sources,
/// in every identity and every field outside [`STILL_SESSION_DEPENDENT`].
#[test]
fn an_edit_to_an_earlier_document_leaves_a_later_model_as_a_fresh_session_builds_it() {
    let expected = model_of_b(&mut session_with(EARLIER_AFTER));

    let mut session = session_with(EARLIER_BEFORE);
    let _ = model_of_b(&mut session);
    assert!(session.update_document("a.mo", EARLIER_AFTER).is_none());
    assert_eq!(model_of_b(&mut session), expected);
}

/// Every declaration identity in a DAE's debug text, in order: the number in
/// each `DefId( .. )`.
fn declaration_ids(dae: &str) -> Vec<String> {
    dae.split("DefId(")
        .skip(1)
        .map(|rest| {
            rest.chars()
                .skip_while(|c| c.is_whitespace())
                .take_while(char::is_ascii_digit)
                .collect()
        })
        .collect()
}

/// The declarations `B` reaches have the same identities whatever an
/// unrelated earlier document holds, in two fresh sessions. (The DAEs differ
/// as wholes: each carries its own session's source map.)
#[test]
fn a_declaration_has_the_same_identity_whatever_an_unrelated_document_holds() {
    let before = declaration_ids(&dae_of_b(&mut session_with(EARLIER_BEFORE)));
    assert!(!before.is_empty(), "the DAE names declarations");
    assert_eq!(
        before,
        declaration_ids(&dae_of_b(&mut session_with(EARLIER_AFTER)))
    );
}

/// Every `field` object in `value`, at any depth.
fn fields_named<'a>(
    value: &'a serde_json::Value,
    field: &str,
    found: &mut Vec<&'a serde_json::Value>,
) {
    match value {
        serde_json::Value::Object(fields) => {
            for (name, inner) in fields {
                if name == field {
                    found.push(inner);
                }
                fields_named(inner, field, found);
            }
        }
        serde_json::Value::Array(items) => {
            for item in items {
                fields_named(item, field, found);
            }
        }
        _ => {}
    }
}

/// An equation's occurrence names the class that declares it by that class's
/// identity, a string in JSON. It carries no scope id: a scope id is a
/// position in one session's scope tree.
#[test]
fn an_occurrence_names_its_declaring_class_and_no_scope() {
    let mut session = session_with(EARLIER_BEFORE);
    let dae = model_of_b(&mut session);
    let mut class_equations = Vec::new();
    fields_named(&dae, "class_equation", &mut class_equations);
    assert!(
        !class_equations.is_empty(),
        "B's equations have occurrences"
    );
    for class_equation in &class_equations {
        assert!(
            class_equation["class"].is_string(),
            "the declaring class is an identity: {class_equation}"
        );
        assert!(class_equation.get("scope").is_none(), "{class_equation}");
    }

    // An inherited equation names the class that declares it, not the one
    // that extends that class.
    let tree = session.resolved().expect("B resolves").into_inner();
    for (class, equation) in [
        ("TwoPin", "v = p.v - n.v;"),
        ("TwoPin", "p.i + n.i = 0;"),
        ("Res", "v = par.R * p.i;"),
        ("Cap", "der(x) = v / par.C;"),
        ("Gnd", "p.v = 0;"),
    ] {
        let at = LATER.find(equation).expect("the equation is in the source") as u64;
        let id = tree.definitions.classes[class].def_id.unwrap();
        let named: Vec<_> = class_equations
            .iter()
            .filter(|occurrence| {
                let offset = |end: &str| occurrence["span"][end].as_u64().unwrap();
                offset("start") <= at && at < offset("end")
            })
            .map(|occurrence| occurrence["class"].as_str().unwrap().to_string())
            .collect();
        assert!(!named.is_empty(), "`{equation}` has an occurrence");
        assert!(
            named.iter().all(|name| *name == id.index().to_string()),
            "`{equation}` is declared in {class}: {named:?}"
        );
    }
}

/// The order documents were added in is session history too: the same
/// documents added the other way round give the same identities.
#[test]
fn a_declaration_has_the_same_identity_whatever_order_documents_were_added_in() {
    let mut reversed = Session::default();
    reversed.add_document("b.mo", LATER).expect("b.mo parses");
    reversed
        .add_document("a.mo", EARLIER_AFTER)
        .expect("a.mo parses");
    let ids = declaration_ids(&dae_of_b(&mut session_with(EARLIER_AFTER)));
    assert!(!ids.is_empty(), "the DAE names declarations");
    assert_eq!(ids, declaration_ids(&dae_of_b(&mut reversed)));
}

/// Every number in `value` that JavaScript cannot hold exactly, with its path.
fn numbers_above_two_to_the_53(value: &serde_json::Value, path: &str, found: &mut Vec<String>) {
    match value {
        serde_json::Value::Number(number) => {
            let exact = number.as_u64().is_none_or(|unsigned| unsigned <= 1 << 53)
                && number
                    .as_i64()
                    .is_none_or(|signed| signed.unsigned_abs() <= 1 << 53);
            if !exact && !number.is_f64() {
                found.push(format!("{path} = {number}"));
            }
        }
        serde_json::Value::Object(fields) => {
            for (name, inner) in fields {
                numbers_above_two_to_the_53(inner, &format!("{path}/{name}"), found);
            }
        }
        serde_json::Value::Array(items) => {
            for (index, inner) in items.iter().enumerate() {
                numbers_above_two_to_the_53(inner, &format!("{path}/{index}"), found);
            }
        }
        _ => {}
    }
}

/// A DAE's JSON holds no integer above 2^53: a browser reads such a number
/// rounded. Every 64-bit id travels as a string, so the next one added as a
/// number is caught here.
#[test]
fn a_dae_in_json_holds_no_integer_a_browser_would_round() {
    let dae = match session_with(EARLIER_BEFORE)
        .compile_model_phases("B")
        .expect("B compiles")
    {
        PhaseResult::Success(result) => {
            serde_json::to_value(&result.dae).expect("the DAE serializes")
        }
        other => panic!("expected B to compile, got {other:?}"),
    };
    let mut found = Vec::new();
    numbers_above_two_to_the_53(&dae, "", &mut found);
    found.truncate(5);
    assert!(found.is_empty(), "{found:#?}");
}
