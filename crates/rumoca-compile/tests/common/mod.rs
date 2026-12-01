//! A small source set for the recompute rows: a library root, a file merged
//! before the model's file, the model's file and an unrelated file.

#![allow(dead_code)]

use rumoca_compile::compile::{ParsedSourceDocument, Session, SourceRootKind};

pub(crate) const LIB_URI: &str = "lib/Lib.mo";
pub(crate) const A_URI: &str = "a.mo";
pub(crate) const B_URI: &str = "b.mo";
pub(crate) const C_URI: &str = "c.mo";
pub(crate) const MODEL: &str = "M";

pub(crate) const LIB: &str = "package Lib
  partial model TwoPin
    Real v;
    Real i;
  equation
    v = 0.5 * i;
  end TwoPin;
end Lib;
";

pub(crate) const A: &str = "package PA
  constant Real k = 1;
end PA;
";

pub(crate) const B: &str = "record Params
  Real R = 2;
end Params;
model Res
  extends Lib.TwoPin;
  parameter Params par;
  Real x(start = 1);
equation
  der(x) = -x * par.R + i;
end Res;
model Other
  Real y;
equation
  y = 1;
end Other;
model M
  Res r;
  Real z(start = 0);
equation
  der(z) = r.x;
  r.i = 1;
end M;
";

pub(crate) const C: &str = "model Unrelated
  Real u;
equation
  u = 2;
end Unrelated;
";

/// A session holding the fixture: the library as an external source set and
/// the three workspace documents.
pub(crate) fn session() -> Session {
    let mut session = Session::default();
    let library = ParsedSourceDocument::parse(LIB_URI, LIB).expect("parse the library");
    session.replace_in_memory_source_set(
        "external::lib",
        SourceRootKind::External,
        vec![library],
        None,
    );
    for (uri, text) in [(A_URI, A), (B_URI, B), (C_URI, C)] {
        assert!(session.update_document(uri, text).is_none(), "{uri} parses");
    }
    session
}

/// `text` with `from` replaced by `to` exactly once.
pub(crate) fn edit(text: &str, from: &str, to: &str) -> String {
    assert_eq!(
        text.matches(from).count(),
        1,
        "edit anchor `{from}` is unique"
    );
    text.replacen(from, to, 1)
}
