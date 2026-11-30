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

/// Compile `B`, edit an earlier document `B` does not use, and compile `B`
/// again: the result is the one a fresh session gives for the final sources.
#[test]
fn an_edit_to_an_earlier_document_leaves_a_later_model_as_a_fresh_session_builds_it() {
    let expected = dae_of_b(&mut session_with(EARLIER_AFTER));

    let mut session = session_with(EARLIER_BEFORE);
    let _ = dae_of_b(&mut session);
    assert!(session.update_document("a.mo", EARLIER_AFTER).is_none());
    assert_eq!(dae_of_b(&mut session), expected);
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
