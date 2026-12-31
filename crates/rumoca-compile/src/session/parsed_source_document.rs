use super::*;

/// A parsed in-memory source whose syntax and source text were produced
/// together.
///
/// Keeping the text beside the parsed definition preserves the parser's stable
/// source identity through session assembly and into provenance-bearing IR.
#[derive(Debug, Clone)]
pub struct ParsedSourceDocument {
    uri: String,
    source: Arc<str>,
    definition: Arc<ast::StoredDefinition>,
}

impl ParsedSourceDocument {
    pub fn parse(uri: impl Into<String>, source: impl Into<String>) -> Result<Self> {
        let uri = uri.into();
        let text = source.into();
        // The retained text is the expanded text, so the spans the parse mints
        // are offsets into the text this document carries.
        let source = Arc::<str>::from(
            crate::parse::expanded_document_source(&text, &uri)
                .map_err(anyhow::Error::new)?
                .into_owned(),
        );
        let definition = crate::parse::parse_source_to_ast(&source, &uri)?;
        Ok(Self::from_parsed(uri, source, definition))
    }

    /// Parse a document using an explicit string-escape compatibility policy.
    ///
    /// As with [`Self::parse`], extension expansion happens before the source
    /// text and AST are retained together. Warning spans therefore address
    /// the exact text stored by this document, and `uri` remains the parser's
    /// source identity.
    pub fn parse_with_string_escape_policy(
        uri: impl Into<String>,
        source: impl Into<String>,
        policy: rumoca_phase_parse::StringEscapePolicy,
    ) -> Result<(Self, Vec<rumoca_phase_parse::StringEscapeWarning>)> {
        let uri = uri.into();
        let text = source.into();
        if policy == rumoca_phase_parse::StringEscapePolicy::Strict {
            return Self::parse(uri, text).map(|document| (document, Vec::new()));
        }
        let source = Arc::<str>::from(
            crate::parse::expanded_document_source_with_string_escape_policy(&text, &uri, policy)
                .map_err(anyhow::Error::new)?
                .into_owned(),
        );
        let (definition, warnings) =
            rumoca_phase_parse::parse_to_ast_with_string_escape_policy(&source, &uri, policy)
                .map_err(|errors| {
                    anyhow::anyhow!(
                        "{}",
                        rumoca_phase_parse::format_parse_errors(&errors, &uri, &source)
                    )
                })?;
        Ok((Self::from_parsed(uri, source, definition), warnings))
    }

    pub fn uri(&self) -> &str {
        &self.uri
    }

    /// The retained (expanded) text the definition's spans address.
    pub fn source(&self) -> &str {
        &self.source
    }

    pub fn definition(&self) -> &ast::StoredDefinition {
        &self.definition
    }

    /// The definition this document shares with every session that holds it.
    pub fn shared_definition(&self) -> Arc<ast::StoredDefinition> {
        Arc::clone(&self.definition)
    }

    pub(crate) fn from_parsed(
        uri: String,
        source: Arc<str>,
        definition: impl Into<Arc<ast::StoredDefinition>>,
    ) -> Self {
        Self {
            uri,
            source,
            definition: definition.into(),
        }
    }

    pub(super) fn into_parts(self) -> (String, Arc<str>, Arc<ast::StoredDefinition>) {
        (self.uri, self.source, self.definition)
    }
}

#[derive(Debug, Clone)]
pub struct ParsedSourceRootLoad<'a> {
    pub source_root_kind: SourceRootKind,
    pub source_root_path: &'a Path,
    pub cache_status: SourceRootCacheStatus,
    pub path_key: &'a str,
    pub current_document_path: Option<&'a str>,
    pub documents: Vec<ParsedSourceDocument>,
    pub expected_epoch: u64,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn explicit_string_policy_keeps_raw_document_uri_and_text() {
        let uri = "file:///tmp/RawEscape.mo";
        let source = "model RawEscape\n  parameter String label = \"café\\q\";\nend RawEscape;\n";
        let escape_start = source.find("\\q").expect("unknown escape");
        let (document, warnings) = ParsedSourceDocument::parse_with_string_escape_policy(
            uri,
            source,
            rumoca_phase_parse::StringEscapePolicy::OpenModelica,
        )
        .expect("OpenModelica policy accepts unknown string escape");

        assert_eq!(document.uri(), uri);
        assert_eq!(document.source.as_ref(), source);
        assert_eq!(warnings.len(), 1);
        assert_eq!(warnings[0].file_name, uri);
        assert_eq!(warnings[0].byte_start, escape_start);
        assert_eq!(warnings[0].byte_end, escape_start + 2);
        assert_eq!(warnings[0].escape, "\\q");
        assert!(ParsedSourceDocument::parse(uri, source).is_err());
        assert!(
            ParsedSourceDocument::parse_with_string_escape_policy(
                uri,
                source,
                rumoca_phase_parse::StringEscapePolicy::Strict,
            )
            .is_err()
        );
    }

    #[test]
    fn explicit_strict_policy_matches_existing_document_parser() {
        let uri = "file:///tmp/StrictDocument.mo";
        let source =
            "model StrictDocument\n  parameter String label = \"line\\n\";\nend StrictDocument;\n";
        let original = ParsedSourceDocument::parse(uri, source).expect("existing strict parser");
        let (explicit, warnings) = ParsedSourceDocument::parse_with_string_escape_policy(
            uri,
            source,
            rumoca_phase_parse::StringEscapePolicy::Strict,
        )
        .expect("explicit strict parser");
        assert!(warnings.is_empty());
        assert_eq!(explicit.uri, original.uri);
        assert_eq!(explicit.source, original.source);
        assert_eq!(
            format!("{:?}", explicit.definition),
            format!("{:?}", original.definition)
        );
    }

    const JACOBIAN_PROBE: &str = r#"function fscale "scaled \q"
  input Real x[3];
  input Real k;
  output Real y[2];
algorithm
  y[1] := k*x[1]*x[2];
  y[2] := x[3];
end fscale;

model Probe
  parameter Real x[3] = {0.3, -1.2, 0.7};
  parameter Real k = 2.5;
  Real J[2, 3] = jacobian(fscale(x, k), x);
end Probe;
"#;

    #[test]
    fn explicit_string_policy_expands_documents_it_accepts() {
        let uri = "file:///tmp/JacobianProbe.mo";
        let (document, warnings) = ParsedSourceDocument::parse_with_string_escape_policy(
            uri,
            JACOBIAN_PROBE,
            rumoca_phase_parse::StringEscapePolicy::OpenModelica,
        )
        .expect("OpenModelica policy accepts the unknown escape");

        assert!(
            document
                .source
                .contains("Real J[2, 3] = fscale_jacobian_x(x, k);"),
            "jacobian call not expanded:\n{}",
            document.source
        );
        assert!(
            document
                .definition
                .classes
                .contains_key("fscale_jacobian_x")
        );
        assert_eq!(warnings.len(), 1);
        let escape_start = document.source.find("\\q").expect("escape kept");
        assert_eq!(warnings[0].byte_start, escape_start);
        assert_eq!(warnings[0].byte_end, escape_start + 2);
    }

    #[test]
    fn explicit_string_policy_reports_parse_errors_with_source_context() {
        let uri = "file:///tmp/Broken.mo";
        let error = ParsedSourceDocument::parse_with_string_escape_policy(
            uri,
            "model Broken\n  Real x(\nend Broken;\n",
            rumoca_phase_parse::StringEscapePolicy::OpenModelica,
        )
        .expect_err("syntax error");
        let message = error.to_string();
        assert!(message.contains(uri), "{message}");
        assert!(!message.contains("SyntaxError {"), "{message}");
    }
}
