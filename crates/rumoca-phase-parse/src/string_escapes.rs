//! Unknown string escapes and the policy that rejects or preserves them.

/// Policy for string escapes outside the Modelica standard escape set.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum StringEscapePolicy {
    /// Reject unknown escapes, matching the Modelica language specification.
    #[default]
    Strict,
    /// Preserve unknown backslash-character pairs and report them as warnings,
    /// matching OpenModelica's compatibility behavior.
    OpenModelica,
}

/// One unknown string escape accepted under [`StringEscapePolicy::OpenModelica`].
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct StringEscapeWarning {
    /// Name supplied to the parser for the source file.
    pub file_name: String,
    /// UTF-8 byte offset of the backslash, inclusive.
    pub byte_start: usize,
    /// UTF-8 byte offset after the escaped character, exclusive.
    pub byte_end: usize,
    /// The raw backslash-character pair from the source.
    pub escape: String,
}

/// The unknown escapes of a raw string token: byte range within the token
/// and the raw backslash-character pair.
pub(crate) fn unknown_string_escapes(raw: &str) -> Vec<(usize, usize, String)> {
    let content_start = usize::from(raw.starts_with('"'));
    let content_end = raw.len().saturating_sub(usize::from(raw.ends_with('"')));
    let contents = raw.get(content_start..content_end).unwrap_or_default();
    let mut unknown = Vec::new();
    let mut chars = contents.char_indices().peekable();
    while let Some((start, ch)) = chars.next() {
        if ch != '\\' {
            continue;
        }
        let Some((escaped_start, escaped)) = chars.next() else {
            break;
        };
        if is_standard_string_escape(escaped) {
            continue;
        }
        let end = content_start + escaped_start + escaped.len_utf8();
        let start = content_start + start;
        unknown.push((start, end, raw[start..end].to_owned()));
    }
    unknown
}

fn is_standard_string_escape(ch: char) -> bool {
    matches!(
        ch,
        '\'' | '"' | '?' | '\\' | 'a' | 'b' | 'f' | 'n' | 'r' | 't' | 'v'
    )
}

#[cfg(test)]
mod tests {
    use crate::{
        ModelicaGrammar, StringEscapePolicy, generated, parse_to_ast,
        parse_to_ast_with_string_escape_policy,
    };
    use rumoca_ir_ast as ast;

    #[test]
    fn unknown_string_escapes_are_strict_by_default_and_omc_compatible_on_request() {
        let source = r#"model EscapePolicyProbe "doc \d Ω"
  parameter String s = "value\dΩ";
  parameter String unicode = "value\Ω";
  parameter String known = "line\nquote\"slash\\";
  parameter String slashD = "literal\\d";
  parameter String multiline = "first
second";
  // Unknown escapes in comments are not string escapes: \q
end EscapePolicyProbe;"#;

        let strict_errors = parse_to_ast_with_string_escape_policy(
            source,
            "escape_policy.mo",
            StringEscapePolicy::Strict,
        )
        .expect_err("strict parsing rejects unknown escapes");
        let escape_offsets = [
            source.find(r#"\d"#).unwrap(),
            source.find(r#"value\dΩ"#).unwrap() + "value".len(),
        ];
        let span = strict_errors[0].span();
        assert_eq!(
            (span.start.0, span.end.0),
            (escape_offsets[0], escape_offsets[0] + 2)
        );
        assert!(parse_to_ast(source, "escape_policy.mo").is_err());

        let mut direct_grammar = ModelicaGrammar::new();
        assert!(
            generated::modelica_parser::parse(source, "escape_policy.mo", &mut direct_grammar)
                .is_err()
        );

        let (parsed, warnings) = parse_to_ast_with_string_escape_policy(
            source,
            "escape_policy.mo",
            StringEscapePolicy::OpenModelica,
        )
        .expect("OpenModelica policy accepts unknown escapes");
        assert_eq!(warnings.len(), 3);
        for (warning, start) in warnings.iter().zip(escape_offsets) {
            assert_eq!(warning.file_name, "escape_policy.mo");
            assert_eq!((warning.byte_start, warning.byte_end), (start, start + 2));
            assert_eq!(warning.escape, r#"\d"#);
        }
        let unicode_escape = source.find(r#"\Ω"#).unwrap();
        assert_eq!(warnings[2].byte_start, unicode_escape);
        assert_eq!(warnings[2].byte_end, unicode_escape + "\\Ω".len());
        assert_eq!(warnings[2].escape, "\\Ω");

        let model = parsed
            .classes
            .get("EscapePolicyProbe")
            .expect("class should parse");
        assert_eq!(model.description[0].text.as_ref(), "doc \\d Ω");
        let ast::Expression::Terminal {
            terminal_type: ast::TerminalType::String,
            token,
            ..
        } = model.components["s"]
            .binding
            .as_ref()
            .expect("string binding should parse")
        else {
            panic!("expected a string terminal");
        };
        assert_eq!(token.text.as_ref(), "value\\dΩ");

        let ast::Expression::Terminal { token, .. } = model.components["known"]
            .binding
            .as_ref()
            .expect("known string binding should parse")
        else {
            panic!("expected a string terminal");
        };
        assert_eq!(token.text.as_ref(), "line\nquote\"slash\\");

        let ast::Expression::Terminal { token, .. } = model.components["slashD"]
            .binding
            .as_ref()
            .expect("escaped slash binding should parse")
        else {
            panic!("expected a string terminal");
        };
        assert_eq!(token.text.as_ref(), "literal\\d");

        let ast::Expression::Terminal { token, .. } = model.components["multiline"]
            .binding
            .as_ref()
            .expect("multiline string binding should parse")
        else {
            panic!("expected a string terminal");
        };
        assert_eq!(token.text.as_ref(), "first\nsecond");
    }

    #[test]
    fn reused_strict_grammar_never_accepts_unknown_escapes() {
        let source = r#"model Invalid parameter String s="\d"; end Invalid;"#;
        let mut grammar = ModelicaGrammar::new();
        for _ in 0..2 {
            assert!(generated::modelica_parser::parse(source, "invalid.mo", &mut grammar).is_err());
        }
    }

    #[test]
    fn string_escape_policy_does_not_accept_unterminated_literals() {
        let source = "model Broken\n  parameter String s = \"unterminated\\\nend Broken;";
        for policy in [StringEscapePolicy::Strict, StringEscapePolicy::OpenModelica] {
            assert!(parse_to_ast_with_string_escape_policy(source, "broken.mo", policy).is_err());
        }
    }
}
