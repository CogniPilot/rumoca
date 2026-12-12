//! The run-time numerics packages, whose source is part of the compiler.

pub(crate) struct EmbeddedPackage {
    pub(crate) name: &'static str,
    /// Each file's path below the library root, and its text.
    pub(crate) files: &'static [(&'static str, &'static str)],
}

impl EmbeddedPackage {
    pub(crate) fn parse(&self) -> anyhow::Result<Vec<crate::compile::ParsedSourceDocument>> {
        let parse = |(path, source): &(&str, &str)| {
            crate::compile::ParsedSourceDocument::parse(format!("embedded:/{path}"), *source)
        };
        self.files.iter().map(parse).collect()
    }
}

/// The embedded packages whose names `source` contains.
pub(crate) fn names_in(source: &str) -> Vec<&'static str> {
    EMBEDDED_PACKAGES
        .iter()
        .map(|package| package.name)
        .filter(|name| crate::source_root_discovery::source_contains_identifier(source, name))
        .collect()
}

include!(concat!(env!("OUT_DIR"), "/embedded_packages.rs"));

#[cfg(test)]
mod tests {
    use crate::compile::{Session, SessionConfig};

    /// A session whose user documents may load the embedded numerics.
    fn numerics_session() -> Session {
        Session::new(SessionConfig {
            user_numerics: true,
            ..SessionConfig::default()
        })
    }

    const USES_CLIP: &str = "model M\n  Real y = Rumoca.MathUtilities.clip(3, 0, 2);\nend M;\n";
    const OWN_PACKAGE: &str =
        "package Rumoca package MathUtilities constant Real c = 1; end MathUtilities; end Rumoca;";

    #[test]
    fn an_unnamed_package_is_not_loaded() {
        let mut session = Session::default();
        session.update_document("m.mo", "model M\n  Real x = 1;\nend M;\n");
        assert_eq!(session.load_next_embedded_package().unwrap(), None);
    }

    #[test]
    fn a_named_package_is_withheld_unless_asked_for() {
        let mut session = Session::default();
        session.update_document("m.mo", USES_CLIP);
        assert_eq!(session.load_next_embedded_package().unwrap(), None);
        assert!(
            session
                .get_document("embedded:/Rumoca/MathUtilities/package.mo")
                .is_none()
        );
    }

    #[test]
    fn a_named_package_is_loaded_once_when_asked_for() {
        let mut session = numerics_session();
        session.update_document("m.mo", USES_CLIP);
        assert_eq!(
            session.load_next_embedded_package().unwrap(),
            Some("Rumoca")
        );
        assert_eq!(
            session.load_next_embedded_package().unwrap(),
            Some("MathUtilities")
        );
        assert_eq!(session.load_next_embedded_package().unwrap(), None);
        assert!(
            session
                .get_document("embedded:/Rumoca/MathUtilities/package.mo")
                .is_some()
        );
    }

    #[test]
    fn a_package_defined_later_in_the_session_unloads_the_embedded_one() {
        let mut session = numerics_session();
        session.update_document("m.mo", USES_CLIP);
        while session.load_next_embedded_package().unwrap().is_some() {}
        session.update_document("own.mo", OWN_PACKAGE);
        assert_eq!(session.load_next_embedded_package().unwrap(), None);
        assert!(
            session
                .get_document("embedded:/Rumoca/MathUtilities/package.mo")
                .is_none()
        );
        assert!(session.get_document("own.mo").is_some());
    }
}
