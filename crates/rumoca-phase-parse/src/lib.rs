//! Modelica parser for the Rumoca compiler.
//!
//! This crate provides parsing of Modelica source code using a parol-generated
//! LL(k) parser. The parser produces an AST that represents the Modelica source.

mod components;
mod definitions;
mod elements;
mod equations;
pub mod errors;
mod expressions;
pub mod generated;
mod grammar;
mod helpers;
mod recovery;
mod references;
mod sections;
mod string_escapes;
mod take_cell;

use generated::modelica_grammar_trait;
use parol_runtime::{Result, Token};
use rumoca_core::{BytePos, Span};
use rumoca_ir_ast as ast;
use std::cell::RefCell;
use std::collections::HashSet;
use std::fmt::{Display, Error, Formatter};
use std::ops::Deref;
use std::path::PathBuf;
use std::sync::Arc;

pub use errors::{ParseError, format_parse_error, format_parse_errors};
pub use recovery::parse_to_recovered_ast;
pub use string_escapes::{StringEscapePolicy, StringEscapeWarning};

// Re-export at crate root for parol-generated code expectations
pub use generated::modelica_grammar_trait as grammar_trait;

// Re-export for convenience
pub use generated::modelica_parser;

pub use components::{ComponentList, TokenList};
pub use definitions::{BoxedClassDef, Composition, ElementList};
pub use equations::{ParsedEquation, ParsedEquationBlock, ParsedStatement, ParsedStatementBlock};
pub use expressions::{
    ArraySubscripts, BoxedExpression, BoxedSubscript, ExpressionList, FunctionArgumentsTail,
    FunctionCallArguments, ModificationArg, OutputExpressions, PrecedenceExpression,
};
pub use sections::{AlgorithmSection, EquationSection};

/// A parsed comment with its location information
#[derive(Debug, Clone, Default)]
pub struct ParsedComment {
    /// The comment text (including // or /* */)
    pub text: String,
    /// Line number (1-based)
    pub line: u32,
    /// Column number (1-based)
    pub column: u32,
    /// Whether this is a line comment (//) or block comment (/* */)
    pub is_line_comment: bool,
}

/// Recoverable per-file syntax artifact.
///
/// This is the parser-owned entry point for editor-safe work. During the
/// migration away from direct AST ownership, the internal tree is still
/// `ast::StoredDefinition`, but callers must treat this as syntax-layer data:
/// parsing never fails here, and parse errors are carried alongside the file.
#[derive(Debug, Clone)]
pub struct SyntaxFile {
    current: CurrentSyntaxTree,
    fallback_parsed: Option<ast::StoredDefinition>,
    parse_errors: Vec<ParseError>,
    parse_error: Option<String>,
}

#[derive(Debug, Clone)]
enum CurrentSyntaxTree {
    Parsed(Arc<ast::StoredDefinition>),
    Recovered(ast::StoredDefinition),
}

impl SyntaxFile {
    pub fn from_parsed(parsed: impl Into<Arc<ast::StoredDefinition>>) -> Self {
        Self {
            current: CurrentSyntaxTree::Parsed(parsed.into()),
            fallback_parsed: None,
            parse_errors: Vec::new(),
            parse_error: None,
        }
    }

    pub fn from_recovered(
        recovered: ast::StoredDefinition,
        parse_errors: Vec<ParseError>,
        parse_error: Option<String>,
        fallback_parsed: Option<ast::StoredDefinition>,
    ) -> Self {
        Self {
            current: CurrentSyntaxTree::Recovered(recovered),
            fallback_parsed,
            parse_errors,
            parse_error,
        }
    }

    pub fn parsed(&self) -> Option<&ast::StoredDefinition> {
        match &self.current {
            CurrentSyntaxTree::Parsed(parsed) => Some(parsed),
            CurrentSyntaxTree::Recovered(_) => self.fallback_parsed.as_ref(),
        }
    }

    pub fn recovered(&self) -> Option<&ast::StoredDefinition> {
        match &self.current {
            CurrentSyntaxTree::Parsed(_) => None,
            CurrentSyntaxTree::Recovered(recovered) => Some(recovered),
        }
    }

    pub fn best_effort(&self) -> &ast::StoredDefinition {
        match &self.current {
            CurrentSyntaxTree::Parsed(parsed) => parsed,
            CurrentSyntaxTree::Recovered(recovered) => recovered,
        }
    }

    pub fn parse_errors(&self) -> &[ParseError] {
        &self.parse_errors
    }

    pub fn parse_error(&self) -> Option<&str> {
        self.parse_error.as_deref()
    }

    pub fn has_errors(&self) -> bool {
        !self.parse_errors.is_empty()
    }

    pub fn with_fallback_parsed(mut self, fallback_parsed: Option<ast::StoredDefinition>) -> Self {
        if matches!(self.current, CurrentSyntaxTree::Recovered(_)) {
            self.fallback_parsed = fallback_parsed;
        }
        self
    }
}

/// Parser-local terminal token type used by the generated grammar actions.
///
/// This keeps Parol coupling in the parser crate while the canonical token
/// definition lives in `rumoca-ir-core` (re-exported by `rumoca-ir-ast`).
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ParserToken(pub rumoca_core::Token);

impl Deref for ParserToken {
    type Target = rumoca_core::Token;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl From<ParserToken> for rumoca_core::Token {
    fn from(value: ParserToken) -> Self {
        value.0
    }
}

impl From<&ParserToken> for rumoca_core::Token {
    fn from(value: &ParserToken) -> Self {
        value.0.clone()
    }
}

thread_local! {
    /// Memoizes the `SourceId` of the file currently being tokenized.
    ///
    /// parol hands every token the same `Arc<PathBuf>` for a given parse, so the
    /// FNV-1a hash of the full path is computed exactly once per file instead of
    /// once per token, and no token owns a copy of the path.
    static PARSE_SOURCE_ID: RefCell<Option<(Arc<PathBuf>, rumoca_core::SourceId)>> =
        const { RefCell::new(None) };
}

/// Resolve the `SourceId` for a parol token path, reusing the per-file memo.
///
/// Real paths hash through `SourceId::from_source_name`; canonical
/// `<source-id:...>` registrations decode to their preassigned identity.
fn parser_source_id(path: &Arc<PathBuf>) -> rumoca_core::SourceId {
    PARSE_SOURCE_ID.with(|cell| {
        let mut slot = cell.borrow_mut();
        if let Some((cached_path, id)) = slot.as_ref()
            && (Arc::ptr_eq(cached_path, path) || cached_path.as_path() == path.as_path())
        {
            return *id;
        }
        let id = rumoca_core::source_id_for_name(path.to_string_lossy().as_ref());
        *slot = Some((Arc::clone(path), id));
        id
    })
}

/// Typed identity established once at the parser boundary for one parse.
struct ParserSourceContext {
    source_id: rumoca_core::SourceId,
}

impl ParserSourceContext {
    fn new(file_name: &str) -> Self {
        let path = Arc::new(PathBuf::from(file_name));
        let source_id = rumoca_core::source_id_for_name(file_name);
        PARSE_SOURCE_ID.with(|cell| {
            *cell.borrow_mut() = Some((path, source_id));
        });
        Self { source_id }
    }
}

impl Drop for ParserSourceContext {
    fn drop(&mut self) {
        PARSE_SOURCE_ID.with(|cell| {
            *cell.borrow_mut() = None;
        });
    }
}

impl TryFrom<&parol_runtime::Token<'_>> for ParserToken {
    type Error = anyhow::Error;

    fn try_from(value: &parol_runtime::Token<'_>) -> std::result::Result<Self, Self::Error> {
        Ok(Self(rumoca_core::Token {
            text: Arc::from(value.text()),
            location: rumoca_core::Location {
                start_line: value.location.start_line,
                start_column: value.location.start_column,
                end_line: value.location.end_line,
                end_column: value.location.end_column,
                start: value.location.start,
                end: value.location.end,
                // Preserve full source path identity so cross-file features (goto
                // definition, diagnostics attribution) can locate the real file;
                // the name itself lives in the `SourceMap`, not in every token.
                source: parser_source_id(&value.location.file_name),
            },
            token_number: value.token_number,
            token_type: value.token_type,
        }))
    }
}

#[derive(Debug, Default)]
pub struct ModelicaGrammar<'t> {
    pub modelica: Option<rumoca_ir_ast::StoredDefinition>,
    /// Comments collected during parsing, in order of appearance
    pub comments: Vec<ParsedComment>,
    file_name: String,
    string_escape_policy: StringEscapePolicy,
    string_escape_warnings: Vec<StringEscapeWarning>,
    _phantom: std::marker::PhantomData<&'t str>,
}

impl<'t> ModelicaGrammar<'t> {
    /// Construct a strict parser grammar, preserving the original public
    /// constructor used by direct generated-parser clients.
    pub fn new() -> Self {
        Self::new_with_string_escape_policy("", StringEscapePolicy::Strict)
    }

    /// Construct a grammar with a per-parse unknown-escape policy.
    pub fn new_with_string_escape_policy(
        file_name: &str,
        string_escape_policy: StringEscapePolicy,
    ) -> Self {
        Self {
            modelica: None,
            comments: Vec::new(),
            file_name: file_name.to_owned(),
            string_escape_policy,
            string_escape_warnings: Vec::new(),
            _phantom: std::marker::PhantomData,
        }
    }

    fn inspect_string_escapes(&mut self, string: &ParserToken) -> parol_runtime::Result<()> {
        let token = &string.0;
        let token_start = token.location.start as usize;
        for (relative_start, relative_end, escape) in
            string_escapes::unknown_string_escapes(&token.text)
        {
            let byte_start = token_start + relative_start;
            let byte_end = token_start + relative_end;
            match self.string_escape_policy {
                StringEscapePolicy::Strict => {
                    let semantic_error = errors::ParseSemanticError {
                        message: format!("invalid Modelica string escape `{escape}`"),
                        span: Span::from_offsets(token.location.source, byte_start, byte_end),
                    };
                    return Err(parol_runtime::ParolError::UserError(anyhow::Error::new(
                        semantic_error,
                    )));
                }
                StringEscapePolicy::OpenModelica => {
                    self.string_escape_warnings.push(StringEscapeWarning {
                        file_name: self.file_name.clone(),
                        byte_start,
                        byte_end,
                        escape,
                    });
                }
            }
        }
        Ok(())
    }
}

impl Display for modelica_grammar_trait::StoredDefinition {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::result::Result<(), Error> {
        write!(f, "{:?}", self)
    }
}

impl Display for ModelicaGrammar<'_> {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::result::Result<(), Error> {
        match &self.modelica {
            Some(modelica) => writeln!(f, "{:#?}", modelica),
            None => write!(f, "No parse result"),
        }
    }
}

impl<'t> modelica_grammar_trait::ModelicaGrammarTrait for ModelicaGrammar<'t> {
    fn stored_definition(&mut self, arg: &modelica_grammar_trait::StoredDefinition) -> Result<()> {
        self.modelica = Some(arg.try_into()?);
        Ok(())
    }

    fn string(&mut self, arg: &modelica_grammar_trait::String) -> Result<()> {
        self.inspect_string_escapes(&arg.string)?;
        Ok(())
    }

    /// Collect comments during parsing for later use (e.g., in formatter)
    fn on_comment(&mut self, token: Token<'_>) {
        let text = token.text().to_string();
        let is_line_comment = text.starts_with("//");

        self.comments.push(ParsedComment {
            text,
            line: token.location.start_line,
            column: token.location.start_column,
            is_line_comment,
        });
    }
}

/// Check syntax without retaining the tree. Use [`parse_to_ast_with_errors`]
/// when a caller needs individual diagnostic spans.
pub fn parse_string(source: &str, file_name: &str) -> anyhow::Result<()> {
    parse_to_ast(source, file_name).map(|_| ())
}

/// Parse a Modelica source string and return the AST.
pub fn parse_to_ast(source: &str, file_name: &str) -> anyhow::Result<ast::StoredDefinition> {
    match parse_to_ast_with_errors(source, file_name) {
        Ok(ast) => Ok(ast),
        Err(parse_errors) => {
            // Keep the source excerpt for callers that only display the error.
            Err(anyhow::anyhow!(
                "{}",
                format_parse_errors(&parse_errors, file_name, source)
            ))
        }
    }
}

/// Parse a Modelica source string and return either AST or structured parse errors.
///
/// Unlike [`parse_to_ast`], this preserves structured error information (including
/// spans) so tooling can render precise diagnostics without parsing formatted text.
pub fn parse_to_ast_with_errors(
    source: &str,
    file_name: &str,
) -> std::result::Result<ast::StoredDefinition, Vec<ParseError>> {
    parse_once_to_ast(source, file_name)
        .map_err(|errors| collect_recovered_parse_errors(source, file_name, errors))
}

/// Parse a Modelica source string under an explicit unknown-string-escape
/// policy. The AST contains decoded standard escapes and, in OpenModelica mode,
/// preserves unknown backslash-character pairs. Warning offsets address the
/// original UTF-8 source bytes; the source itself is never rewritten.
pub fn parse_to_ast_with_string_escape_policy(
    source: &str,
    file_name: &str,
    policy: StringEscapePolicy,
) -> std::result::Result<(ast::StoredDefinition, Vec<StringEscapeWarning>), Vec<ParseError>> {
    parse_once_to_ast_with_string_escape_policy(source, file_name, policy)
}

/// Parse a Modelica source string into a recoverable syntax artifact.
///
/// Architecture note, following rust-analyzer's syntax-layer rule: parsing at
/// the syntax boundary never fails. Failures are carried in the returned value,
/// alongside a best-effort recovered tree for editor-facing queries.
pub fn parse_to_syntax(source: &str, file_name: &str) -> SyntaxFile {
    match parse_once_to_ast(source, file_name) {
        Ok(parsed) => SyntaxFile::from_parsed(parsed),
        Err(initial_errors) => {
            let parse_errors = collect_recovered_parse_errors(source, file_name, initial_errors);
            let parse_error = Some(format_parse_errors(&parse_errors, file_name, source));
            SyntaxFile::from_recovered(
                parse_to_recovered_ast(source, file_name),
                parse_errors,
                parse_error,
                None,
            )
        }
    }
}

const MAX_SEMICOLON_RECOVERY_PASSES: usize = 32;

fn parse_once_to_ast(
    source: &str,
    file_name: &str,
) -> std::result::Result<ast::StoredDefinition, Vec<ParseError>> {
    parse_once_to_ast_with_string_escape_policy(source, file_name, StringEscapePolicy::Strict)
        .map(|(parsed, _)| parsed)
}

fn parse_once_to_ast_with_string_escape_policy(
    source: &str,
    file_name: &str,
    policy: StringEscapePolicy,
) -> std::result::Result<(ast::StoredDefinition, Vec<StringEscapeWarning>), Vec<ParseError>> {
    let parse_source = ParserSourceContext::new(file_name);
    let mut grammar = ModelicaGrammar::new_with_string_escape_policy(file_name, policy);
    let parse_result = generated::modelica_parser::parse(source, file_name, &mut grammar);
    if let Err(parol_err) = parse_result {
        return Err(errors::convert_parol_error(
            parol_err,
            source,
            parse_source.source_id,
        ));
    }
    match grammar.modelica {
        Some(ast) => Ok((ast, grammar.string_escape_warnings)),
        None => Err(vec![ParseError::NoAstProduced {
            span: errors::default_parse_span(parse_source.source_id),
        }]),
    }
}

fn collect_recovered_parse_errors(
    source: &str,
    file_name: &str,
    initial_errors: Vec<ParseError>,
) -> Vec<ParseError> {
    let mut all_errors = Vec::new();
    let mut seen = HashSet::new();

    let mut current_errors = initial_errors;
    let mut patched_source = source.to_string();
    let mut inserted_positions: Vec<usize> = Vec::new();

    for _ in 0..MAX_SEMICOLON_RECOVERY_PASSES {
        append_unique_mapped_errors(
            &mut all_errors,
            &mut seen,
            &current_errors,
            &inserted_positions,
        );

        let Some(insert_pos) =
            next_missing_semicolon_recovery_pos(&current_errors, &inserted_positions)
        else {
            break;
        };

        if !insert_semicolon(&mut patched_source, &mut inserted_positions, insert_pos) {
            break;
        }

        match parse_once_to_ast(&patched_source, file_name) {
            Ok(_) => break,
            Err(next_errors) => current_errors = next_errors,
        }
    }

    all_errors
}

fn append_unique_mapped_errors(
    all_errors: &mut Vec<ParseError>,
    seen: &mut HashSet<String>,
    errors: &[ParseError],
    inserted_positions: &[usize],
) {
    for error in errors {
        let mapped = map_parse_error_to_original(error, inserted_positions);
        let key = parse_error_key(&mapped);
        if seen.insert(key) {
            all_errors.push(mapped);
        }
    }
}

fn map_parse_error_to_original(error: &ParseError, inserted_positions: &[usize]) -> ParseError {
    match error {
        ParseError::SyntaxError {
            message,
            expected,
            unexpected,
            span,
        } => ParseError::SyntaxError {
            message: message.clone(),
            expected: expected.clone(),
            unexpected: unexpected.clone(),
            span: map_span_to_original(*span, inserted_positions),
        },
        ParseError::NoAstProduced { span } => ParseError::NoAstProduced { span: *span },
        ParseError::IoError {
            path,
            message,
            span,
        } => ParseError::IoError {
            path: path.clone(),
            message: message.clone(),
            span: *span,
        },
    }
}

fn map_span_to_original(span: Span, inserted_positions: &[usize]) -> Span {
    let start = map_pos_to_original(span.start.0, inserted_positions);
    let end = map_pos_to_original(span.end.0, inserted_positions);
    Span::new(span.source, BytePos(start), BytePos(end))
}

fn map_pos_to_original(pos: usize, inserted_positions: &[usize]) -> usize {
    let inserted_before = inserted_positions.iter().filter(|&&p| p < pos).count();
    pos.saturating_sub(inserted_before)
}

fn next_missing_semicolon_recovery_pos(
    errors: &[ParseError],
    inserted_positions: &[usize],
) -> Option<usize> {
    errors.iter().find_map(|error| {
        let pos = semicolon_insertion_pos(error)?;
        if inserted_positions.contains(&pos) {
            None
        } else {
            Some(pos)
        }
    })
}

fn semicolon_insertion_pos(error: &ParseError) -> Option<usize> {
    let ParseError::SyntaxError {
        expected,
        unexpected,
        span,
        ..
    } = error
    else {
        return None;
    };

    if !expected.iter().any(|e| e == ";") {
        return None;
    }
    let unexpected_lower = unexpected.as_ref().map(|u| u.to_ascii_lowercase());
    let insert_before_unexpected = unexpected_lower.as_deref().is_some_and(|u| {
        matches!(
            u,
            "equation"
                | "algorithm"
                | "public"
                | "protected"
                | "end"
                | "else"
                | "elseif"
                | "elsewhen"
                | "when"
                | "for"
                | "while"
                | "annotation"
                | "external"
        )
    });

    if insert_before_unexpected {
        Some(span.start.0)
    } else {
        Some(span.end.0)
    }
}

fn insert_semicolon(
    source: &mut String,
    inserted_positions: &mut Vec<usize>,
    insert_pos: usize,
) -> bool {
    if insert_pos > source.len() {
        return false;
    }
    if source
        .as_bytes()
        .get(insert_pos)
        .is_some_and(|&byte| byte == b';')
    {
        return false;
    }

    source.insert(insert_pos, ';');

    for pos in inserted_positions.iter_mut() {
        if *pos >= insert_pos {
            *pos += 1;
        }
    }
    let idx = inserted_positions
        .iter()
        .position(|&pos| pos > insert_pos)
        .unwrap_or(inserted_positions.len());
    inserted_positions.insert(idx, insert_pos);
    true
}

fn parse_error_key(error: &ParseError) -> String {
    match error {
        ParseError::SyntaxError {
            message,
            expected,
            unexpected,
            span,
        } => format!(
            "syntax:{}:{}:{}:{:?}:{:?}",
            span.start.0, span.end.0, message, expected, unexpected
        ),
        ParseError::NoAstProduced { span } => format!("no-ast:{}", span.source.0),
        ParseError::IoError {
            path,
            message,
            span,
        } => format!("io:{}:{}:{}", span.source.0, path, message),
    }
}

#[cfg(test)]
mod argument_target_tests;
#[cfg(test)]
mod expression_source_span_tests;

#[cfg(test)]
mod class_source_span_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_ir_ast as ast;
    use rumoca_ir_ast::{Import, TerminalType};

    fn round_trip_ast(source: &str) -> rumoca_ir_ast::StoredDefinition {
        let ast = parse_to_ast(source, "test.mo").expect("initial parse should succeed");
        let rendered = ast.to_modelica();
        parse_to_ast(&rendered, "roundtrip.mo").expect("round-trip parse should succeed")
    }

    fn source_slice(source: &str, span: Span) -> &str {
        source
            .get(span.start.0..span.end.0)
            .expect("span should slice source")
    }

    #[test]
    fn test_parse_extends() {
        let source = r#"
model Base
    Real x = 1;
end Base;

model Derived
    extends Base;
    Real y = 2;
end Derived;
"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");

        assert_eq!(ast.classes.len(), 2, "Expected 2 definitions");

        let derived = ast.classes.get("Derived").expect("Derived should exist");
        assert_eq!(&*derived.name.text, "Derived");

        assert!(!derived.extends.is_empty(), "Derived should have extends");
        assert_eq!(
            derived.extends[0].base_name.to_string(),
            "Base",
            "Derived should extend Base"
        );
    }

    #[test]
    fn test_parse_import() {
        let source = r#"
model Test
    import MyPackage.SomeClass;
    Real x;
end Test;
"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");

        assert_eq!(ast.classes.len(), 1);
        let model = ast.classes.get("Test").expect("Test should exist");

        assert!(!model.imports.is_empty(), "Model should have imports");
        if let Import::Qualified { path, location, .. } = &model.imports[0] {
            assert_eq!(path.to_string(), "MyPackage.SomeClass");
            // Import span should cover the full qualified path, not just `import`.
            assert!(location.end > location.start);
            assert!(
                location.end_column > location.start_column + 6,
                "import span should extend beyond keyword: {:?}",
                location
            );
        }
    }

    #[test]
    fn test_parse_reinit() {
        let source = r#"
model Test
    Real v;
equation
    when v <= 0 then
        reinit(v, 1.0);
    end when;
end Test;
"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");

        let model = ast.classes.get("Test").expect("Test should exist");

        let mut has_when = false;
        for eq in &model.equations {
            if matches!(eq, ast::Equation::When { .. }) {
                has_when = true;
            }
        }

        assert!(has_when, "Should have when equation");
    }

    #[test]
    fn test_parse_empty_model() {
        let source = r#"model Empty end Empty;"#;
        let result = parse_string(source, "test.mo");
        assert!(result.is_ok());
    }

    #[test]
    fn test_parse_simple_model() {
        let source = r#"
model Ball
  Real x;
  Real v;
equation
  der(x) = v;
  der(v) = -9.81;
end Ball;
"#;
        let result = parse_string(source, "test.mo");
        assert!(result.is_ok());
    }

    #[test]
    fn repeated_exponentiation_is_rejected_instead_of_truncated() {
        let source = "model M\n  Real x;\nequation\n  x = 2^3^2;\nend M;";
        let result = parse_string(source, "test.mo");
        assert!(
            result.is_err(),
            "non-parenthesized repeated exponentiation must fail"
        );
    }

    #[test]
    fn duplicate_top_level_class_names_are_rejected() {
        let source = "model M end M;\nmodel M end M;";
        let error = parse_string(source, "test.mo").expect_err("duplicate class must fail");
        assert!(error.to_string().contains("Duplicate top-level class"));
    }

    #[test]
    fn test_parse_to_ast_simple() {
        let source = r#"model Test end Test;"#;
        let ast = parse_to_ast(source, "test.mo");
        assert!(ast.is_ok());
        let ast = ast.unwrap();
        assert_eq!(ast.classes.len(), 1);
        assert!(ast.classes.contains_key("Test"));
    }

    #[test]
    fn test_parse_simple_equation() {
        let source = r#"model Test equation x = y; end Test;"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");

        let model = ast.classes.get("Test").expect("Test should exist");
        assert_eq!(&*model.name.text, "Test");
        assert!(!model.equations.is_empty(), "Should have equations");
    }

    #[test]
    fn test_parse_unary_expression_span_includes_operator() {
        let source = "model Test\n  parameter Real M[2,2] = [-d, not flag; d, flag];\nend Test;";
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let component = model.components.get("M").expect("M should exist");
        let binding = component.binding.as_ref().expect("binding should exist");
        let ast::Expression::Array { elements, .. } = binding else {
            panic!("expected matrix binding");
        };
        let ast::Expression::Array { elements, .. } = &elements[0] else {
            panic!("expected first matrix row");
        };

        assert_eq!(source_slice(source, elements[0].span()), "-d");
        assert_eq!(source_slice(source, elements[1].span()), "not flag");
    }

    #[test]
    fn test_parse_empty_array_literal_has_brace_span() {
        let source = "model Test\n  parameter Real xs[:] = {};\nend Test;";
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let component = model.components.get("xs").expect("xs should exist");
        let binding = component.binding.as_ref().expect("binding should exist");
        let ast::Expression::Array { span, elements, .. } = binding else {
            panic!("expected empty array binding");
        };

        assert!(elements.is_empty());
        assert_eq!(source_slice(source, *span), "{}");
    }

    #[test]
    fn test_parse_empty_parentheses_has_paren_span() {
        let source = "model Test\n  parameter Real x = ();\nend Test;";
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let component = model.components.get("x").expect("x should exist");
        let binding = component.binding.as_ref().expect("binding should exist");
        let ast::Expression::Empty { span } = binding else {
            panic!("expected empty expression binding");
        };

        assert_eq!(source_slice(source, *span), "()");
    }

    #[test]
    fn test_function_call_spans_include_both_delimiters() {
        let source = "\
model Test
  Real y;
  Real current = pre(y);
  Real empty = marker();
equation
  Connections.root(y);
end Test;";
        let parsed = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = parsed.classes.get("Test").expect("Test should exist");
        for (name, expected) in [("current", "pre(y)"), ("empty", "marker()")] {
            let binding = model.components[name]
                .binding
                .as_ref()
                .expect("binding should exist");
            let ast::Expression::FunctionCall { span, .. } = binding else {
                panic!("expected function-call binding");
            };
            assert_eq!(source_slice(source, *span), expected);
        }
        let ast::Equation::FunctionCall { span, .. } = &model.equations[0] else {
            panic!("expected function-call equation");
        };
        assert_eq!(source_slice(source, *span), "Connections.root(y)");
    }

    #[test]
    fn test_parse_empty_class_modification_has_paren_span() {
        let source = "model Test\n  Real x(foo());\nend Test;";
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let component = model.components.get("x").expect("x should exist");
        let modification = component
            .modifications
            .get("foo")
            .expect("foo modification should exist");
        let ast::Expression::ClassModification { span, .. } = modification else {
            panic!("expected empty class modification");
        };

        assert_eq!(source_slice(source, *span), "foo()");
    }

    #[test]
    fn test_parse_component_declarations() {
        let source = r#"
model Test
  Real h;
  Real v;
  parameter Real g;
end Test;
"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");

        let model = ast.classes.get("Test").expect("Test should exist");
        assert_eq!(&*model.name.text, "Test");
        assert_eq!(model.components.len(), 3, "Should have 3 components");
    }

    #[test]
    fn test_component_dimensions_follow_mls_order() {
        let source = "model Test\n  Real[3] x[2];\nend Test;";
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let x = model.components.get("x").expect("x should exist");

        assert_eq!(x.shape, vec![2, 3]);
        assert_eq!(x.shape_expr.len(), 2);
    }

    #[test]
    fn test_string_escapes_are_decoded_and_reescaped() {
        let source = r#"model Test
  parameter String s = "line\nquote\"slash\\";
end Test;"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let s = model.components.get("s").expect("s should exist");
        let ast::Expression::Terminal {
            terminal_type: ast::TerminalType::String,
            token,
            ..
        } = s.binding.as_ref().expect("binding should exist")
        else {
            panic!("expected string binding");
        };

        assert_eq!(token.text.as_ref(), "line\nquote\"slash\\");
        assert_eq!(
            s.binding.as_ref().expect("binding").to_string(),
            r#""line\nquote\"slash\\""#
        );
    }

    #[test]
    fn test_skipped_function_outputs_preserve_slot_positions() {
        let source = r#"model Test
algorithm
  (x, , z) := f();
end Test;"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let ast::Statement::FunctionCall { outputs, .. } = &model.algorithms[0][0] else {
            panic!("expected function call statement");
        };

        assert_eq!(outputs.len(), 3);
        assert!(matches!(outputs[1], ast::Expression::Empty { .. }));
    }

    #[test]
    fn test_component_declaration_preserves_source_modifications() {
        let source = r#"
model Test
  Real x(start = 1, fixed = true);
end Test;
"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let x = model.components.get("x").expect("x should exist");

        assert_eq!(x.source_modifications.len(), 2);
        assert_eq!(x.source_modification_each_flags, vec![false, false]);
        assert_eq!(x.source_modification_final_flags, vec![false, false]);
        assert_eq!(x.source_modification_redeclare_flags, vec![false, false]);
        assert!(x.start_is_modification);
        assert!(x.modifications.contains_key("fixed"));

        let first_name = match &x.source_modifications[0] {
            ast::Expression::Modification { target, .. } => target.to_string(),
            other => panic!("expected source modification, got {other:?}"),
        };
        let second_name = match &x.source_modifications[1] {
            ast::Expression::Modification { target, .. } => target.to_string(),
            other => panic!("expected source modification, got {other:?}"),
        };
        assert_eq!(first_name, "start");
        assert_eq!(second_name, "fixed");
    }

    #[test]
    fn component_redeclaration_preserves_nested_modifier_prefixes() {
        let parsed = parse_to_ast(
            r#"
model Root
  Holder h(redeclare Box box(each gain=2, final limit=3, redeclare Part data[2]));
end Root;
"#,
            "redeclare_prefixes.mo",
        )
        .expect("parse redeclaration");
        let h = &parsed.classes["Root"].components["h"];
        let ast::Expression::Modification { value, .. } = &h.source_modifications[0] else {
            panic!("component redeclaration");
        };
        let ast::Expression::ClassModification {
            each_flags,
            final_flags,
            redeclare_flags,
            ..
        } = value.as_ref()
        else {
            panic!("replacement's modifiers");
        };
        assert_eq!(each_flags, &[true, false, false]);
        assert_eq!(final_flags, &[false, true, false]);
        assert_eq!(redeclare_flags, &[false, false, true]);
    }

    #[test]
    fn test_parse_replaceable_component_preserves_array_shape() {
        let source = r#"
model Base
  replaceable Real cell[3, 2];
end Base;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let base = ast.classes.get("Base").expect("Base should exist");
        let cell = base.components.get("cell").expect("cell should exist");

        assert!(cell.is_replaceable);
        assert_eq!(cell.shape, vec![3, 2]);
        assert_eq!(cell.shape_expr.len(), 2);
    }

    /// The der-class records `der(g, u1, ...)` and never inherits from `g`.
    fn assert_partial_derivative(class: &rumoca_ir_ast::ClassDef, inputs: &[&str]) {
        assert!(class.extends.is_empty(), "a der-class must not extend g");
        let derivative = class
            .partial_derivative
            .as_ref()
            .expect("der-class records its partial derivative");
        assert_eq!(derivative.function.to_string(), "f");
        let recorded: Vec<&str> = derivative
            .inputs
            .iter()
            .map(|input| input.text.as_ref())
            .collect();
        assert_eq!(recorded, inputs);
    }

    #[test]
    fn test_parse_der_class_specifier_short_form() {
        let source = r#"
function f
  input Real x;
  input Real y;
  output Real z;
algorithm
  z := x*y;
end f;

function f_der = der(f, x);
function f_xy = der(f, x, y) "mixed";
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let f_der = ast.classes.get("f_der").expect("f_der should exist");
        assert_eq!(&*f_der.name.text, "f_der");
        assert_partial_derivative(f_der, &["x"]);
        assert_partial_derivative(ast.classes.get("f_xy").expect("f_xy"), &["x", "y"]);
    }

    #[test]
    fn redundant_identifier_escapes_preserve_identity_and_source_extent() {
        for (spelling, canonical) in [
            (r"'a\?b'", "'a?b'"),
            (r#"'a\"b'"#, r#"'a"b'"#),
            (r"'a\\?b'", r"'a\\?b'"),
            (r"'a\\\?b'", r"'a\\?b'"),
        ] {
            let source = format!("model M Real {spelling}=time; end M;");
            let ast = parse_to_ast(&source, "M.mo").unwrap();
            let token = &ast.classes["M"].components[canonical].name_token;
            assert_eq!(token.text.as_ref(), canonical);
            assert_eq!(
                (token.location.end - token.location.start) as usize,
                spelling.len()
            );
        }
    }

    #[test]
    fn quoted_identifiers_obey_the_q_char_alphabet() {
        for byte in 0_u8..=127 {
            let c = char::from(byte);
            let allowed =
                c.is_ascii_alphanumeric() || r##"_ !"#$%&()*+,-./:;<=>?@[]^{}|~"##.contains(c);
            let source = format!("model M Real 'a{c}z'=time; end M;");
            assert_eq!(parse_to_ast(&source, "M.mo").is_ok(), allowed, "{byte}");
        }
    }

    #[test]
    fn modifier_flags_and_nested_arguments_survive_rendering() {
        let source = "model M model T Real y; end T; T t(y(start=1)); Real x[2](each final start=7,each min=0)={1,2}; end M;";
        let parsed = parse_to_ast(source, "M.mo").unwrap();
        let text = parsed.to_modelica();
        let again = parse_to_ast(&text, "M.mo").unwrap();
        let members = &again.classes["M"].components;
        let x = &members["x"];
        assert!(x.start_has_each && x.start_is_modification, "{text}");
        assert!(x.source_modification_final_flags[0], "{text}");
        assert!(x.has_explicit_binding, "{text}");
        assert_eq!(
            members["t"].source_modifications[0].to_string(),
            "y(start = 1)"
        );
    }

    #[test]
    fn primitive_names_cannot_bind_an_iterator_or_import_alias() {
        for source in [
            "model M Real x[2]={i for i in 1:2}; end M;",
            "model M Real x[2]; equation for i in 1:2 loop x[i]=i; end for; end M;",
            "model M import i=P.T; i x; end M;",
        ] {
            parse_to_ast(source, "M.mo").unwrap();
            let bad = source
                .replace("for i ", "for Integer ")
                .replace("import i=", "import Integer=");
            assert!(parse_to_ast(&bad, "M.mo").is_err(), "{bad}");
        }
    }

    #[test]
    fn binding_and_start_survive_render_and_reparse_independently() {
        let source = "model M Real x(start=7)=time; Real y=42; end M;";
        let emitted = parse_to_ast(source, "M.mo").unwrap().to_modelica();
        let parsed = parse_to_ast(&emitted, "M.mo").unwrap();
        let components = &parsed.classes["M"].components;
        assert_eq!(components["x"].start.to_string(), "7");
        assert_eq!(
            components["x"].binding.as_ref().unwrap().to_string(),
            "time"
        );
        assert_eq!(components["y"].binding.as_ref().unwrap().to_string(), "42");
    }

    #[test]
    fn test_roundtrip_der_class_specifier_short_form() {
        let source = r#"
function f
  input Real x;
  input Real y;
  output Real z;
algorithm
  z := x*y;
end f;

function f_xy = der(f, x, y) "mixed";
"#;

        let reparsed = round_trip_ast(source);
        let f_xy = reparsed.classes.get("f_xy").expect("f_xy should exist");
        assert_partial_derivative(f_xy, &["x", "y"]);
        assert_eq!(f_xy.description.len(), 1);
    }

    #[test]
    fn test_roundtrip_preserves_partial_function_application() {
        let source = r#"
model Test
  Real x;
equation
  x = solve(function f(offset = 1), 0);
end Test;
"#;

        let reparsed = round_trip_ast(source);
        let model = reparsed.classes.get("Test").expect("Test should exist");
        let rhs = match model.equations.first().expect("expected one equation") {
            ast::Equation::Simple { rhs, .. } => rhs,
            other => panic!("expected simple equation, got {other:?}"),
        };
        let args = match rhs {
            ast::Expression::FunctionCall {
                args,
                is_partial_application: false,
                ..
            } => args,
            other => panic!("expected ordinary outer call, got {other:?}"),
        };
        assert!(matches!(
            args.first(),
            Some(ast::Expression::FunctionCall {
                is_partial_application: true,
                ..
            })
        ));
        assert_eq!(args[0].to_string(), "function f(offset = 1)");
    }

    #[test]
    fn test_parse_output_primary_array_subscript_postfix() {
        let source = r#"
model Test
  Real x;
equation
  x = (fill(1.0, 3))[2];
end Test;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let eq = model.equations.first().expect("expected one equation");
        let rhs = match eq {
            ast::Equation::Simple { rhs, .. } => rhs,
            _ => panic!("expected simple equation"),
        };

        match rhs {
            ast::Expression::ArrayIndex {
                base, subscripts, ..
            } => {
                assert_eq!(subscripts.len(), 1, "expected one subscript");
                assert!(
                    matches!(&**base, ast::Expression::Parenthesized { .. }),
                    "expected parenthesized base expression, got: {:?}",
                    base
                );
            }
            other => panic!("expected ArrayIndex RHS, got: {:?}", other),
        }
    }

    #[test]
    fn test_roundtrip_output_primary_array_subscript_postfix() {
        let source = r#"
model Test
  Real x;
equation
  x = (fill(1.0, 3))[2];
end Test;
"#;

        let reparsed = round_trip_ast(source);
        let model = reparsed.classes.get("Test").expect("Test should exist");
        let eq = model.equations.first().expect("expected one equation");
        let rhs = match eq {
            ast::Equation::Simple { rhs, .. } => rhs,
            _ => panic!("expected simple equation"),
        };
        assert!(
            matches!(rhs, ast::Expression::ArrayIndex { .. }),
            "expected round-trip array index rhs, got: {:?}",
            rhs
        );
    }

    #[test]
    fn test_parse_output_primary_dot_ident_postfix() {
        let source = r#"
model Test
  Real x;
equation
  x = (Complex(1, 2)).re;
end Test;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let eq = model.equations.first().expect("expected one equation");
        let rhs = match eq {
            ast::Equation::Simple { rhs, .. } => rhs,
            _ => panic!("expected simple equation"),
        };

        match rhs {
            ast::Expression::FieldAccess { base, field, .. } => {
                assert_eq!(field, "re");
                assert!(
                    matches!(&**base, ast::Expression::Parenthesized { .. }),
                    "expected parenthesized base expression, got: {:?}",
                    base
                );
            }
            other => panic!("expected FieldAccess RHS, got: {:?}", other),
        }
    }

    #[test]
    fn test_roundtrip_output_primary_dot_ident_postfix() {
        let source = r#"
record R
  Real re;
end R;

model Test
  R r;
  Real x;
equation
  x = (r).re;
end Test;
"#;

        let reparsed = round_trip_ast(source);
        let model = reparsed.classes.get("Test").expect("Test should exist");
        let eq = model.equations.first().expect("expected one equation");
        let rhs = match eq {
            ast::Equation::Simple { rhs, .. } => rhs,
            _ => panic!("expected simple equation"),
        };
        assert!(
            matches!(rhs, ast::Expression::FieldAccess { .. }),
            "expected round-trip field access rhs, got: {:?}",
            rhs
        );
    }

    #[test]
    fn test_parse_class_modification_replaceable_argument() {
        let source = r#"
model DefaultVariant
  Real x;
end DefaultVariant;

model Base
  replaceable model Variant = DefaultVariant;
end Base;

model Test
  Base base(replaceable model Variant = DefaultVariant);
end Test;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let base = model.components.get("base").expect("base should exist");
        let variant_mod = base
            .modifications
            .get("Variant")
            .expect("replaceable class argument should be preserved as component modification");

        assert!(
            matches!(
                variant_mod,
                ast::Expression::ClassModification { .. }
                    | ast::Expression::Modification { .. }
                    | ast::Expression::Binary { .. }
            ),
            "expected replaceable class argument expression, got: {:?}",
            variant_mod
        );
    }

    #[test]
    fn test_roundtrip_class_modification_replaceable_argument() {
        let source = r#"
model DefaultVariant
  Real x;
end DefaultVariant;

model Base
  replaceable model Variant = DefaultVariant;
end Base;

model Test
  Base base(replaceable model Variant = DefaultVariant);
end Test;
"#;

        let reparsed = round_trip_ast(source);
        let model = reparsed.classes.get("Test").expect("Test should exist");
        let base = model.components.get("base").expect("base should exist");
        assert!(
            base.modifications.contains_key("Variant"),
            "round-trip should preserve Variant modification key, got {:?}",
            base.modifications.keys().collect::<Vec<_>>()
        );
    }

    #[test]
    fn test_boolean_component_default_start_is_false() {
        let source = r#"
model Test
  Boolean flag;
end Test;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let flag = model.components.get("flag").expect("flag should exist");

        match &flag.start {
            ast::Expression::Terminal {
                terminal_type,
                token,
                ..
            } => {
                assert_eq!(*terminal_type, TerminalType::Bool);
                assert_eq!(&*token.text, "false");
            }
            other => panic!("expected Boolean default terminal start, got: {:?}", other),
        }
    }

    #[test]
    fn test_declaration_binding_does_not_replace_start_attribute() {
        let source = r#"
model Test
  Real x = 5;
end Test;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let x = model.components.get("x").expect("x should exist");

        assert!(
            matches!(
                &x.start,
                ast::Expression::Terminal {
                    terminal_type: TerminalType::UnsignedReal,
                    token,
                    ..
                } if &*token.text == "0.0"
            ),
            "declaration binding must not be copied into start, got {:?}",
            x.start
        );
        assert!(
            matches!(
                &x.binding,
                Some(ast::Expression::Terminal {
                    terminal_type: TerminalType::UnsignedInteger,
                    token,
                    ..
                }) if &*token.text == "5"
            ),
            "declaration binding should remain in binding field, got {:?}",
            x.binding
        );
    }

    #[test]
    fn test_parse_der_equation() {
        let source = r#"
model Test
  Real v;
equation
  der(v) = -9.81;
end Test;
"#;
        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");

        let model = ast.classes.get("Test").expect("Test should exist");
        assert!(!model.equations.is_empty(), "Should have equations");
    }

    #[test]
    fn test_parse_bouncing_ball_ast() {
        let source = r#"
model BouncingBall "A bouncing ball model"
  Real h(start = 1) "height above ground";
  Real v(start = 0) "velocity";
  parameter Real g = 9.81 "gravitational acceleration";
  parameter Real e = 0.8 "coefficient of restitution";
equation
  der(h) = v;
  der(v) = -g;
  when h <= 0 then
    reinit(v, -e * pre(v));
  end when;
end BouncingBall;
"#;
        let result = parse_to_ast(source, "bouncing_ball.mo");
        assert!(result.is_ok(), "Parse failed: {:?}", result);
        let ast = result.unwrap();

        // Verify we have one definition
        assert_eq!(ast.classes.len(), 1, "Expected 1 definition");

        let model = ast
            .classes
            .get("BouncingBall")
            .expect("BouncingBall should exist");
        assert_eq!(&*model.name.text, "BouncingBall");

        // Verify component count
        assert_eq!(
            model.components.len(),
            4,
            "Expected 4 components (h, v, g, e)"
        );

        // Verify equation count (2 simple + 1 when)
        assert_eq!(
            model.equations.len(),
            3,
            "Expected 3 equations (2 der() + 1 when)"
        );

        // Count equation types
        let mut simple_count = 0;
        let mut when_count = 0;
        for eq in &model.equations {
            match eq {
                ast::Equation::Simple { .. } => simple_count += 1,
                ast::Equation::When { .. } => when_count += 1,
                _ => {}
            }
        }
        assert_eq!(simple_count, 2, "Expected 2 simple equations");
        assert_eq!(when_count, 1, "Expected 1 when equation");
    }

    #[test]
    fn test_case_sensitivity_keywords() {
        // MLS §2.3.3: Modelica is case-sensitive
        // "Outer" should be a valid identifier, not confused with keyword "outer"
        let source = r#"
model Outer
    Real x;
equation
    x = 1;
end Outer;
"#;
        let result = parse_to_ast(source, "test.mo");
        assert!(
            result.is_ok(),
            "Model named 'Outer' should parse - got: {:?}",
            result
        );

        let ast = result.unwrap();
        assert!(
            ast.classes.contains_key("Outer"),
            "Should have model named 'Outer'"
        );
    }

    #[test]
    fn test_case_sensitivity_inner_outer() {
        // Both "Inner" and "Outer" should be valid model names
        // Note: "inner" (lowercase) IS a keyword, so we can't use it as a variable name
        let source = r#"
model Inner
    Real x(start = 5);
equation
    der(x) = -x;
end Inner;

model Outer
    Inner sub;
end Outer;
"#;
        let result = parse_to_ast(source, "test.mo");
        assert!(
            result.is_ok(),
            "Models named 'Inner' and 'Outer' should parse - got: {:?}",
            result
        );

        let ast = result.unwrap();
        assert!(
            ast.classes.contains_key("Inner"),
            "Should have model named 'Inner'"
        );
        assert!(
            ast.classes.contains_key("Outer"),
            "Should have model named 'Outer'"
        );
    }

    #[test]
    fn test_nested_modification_parsing() {
        // Test how nested modifications like `sub(x(start = 10))` are parsed
        let source = r#"
model Inner
    Real x(start = 5);
equation
    der(x) = -x;
end Inner;

model Outer
    Inner sub(x(start = 10));
end Outer;
"#;
        let result = parse_to_ast(source, "test.mo");
        assert!(result.is_ok(), "Parse failed: {:?}", result);

        let ast = result.unwrap();
        let outer = ast.classes.get("Outer").expect("Outer should exist");
        let sub = outer.components.get("sub").expect("sub should exist");

        println!("sub.modifications = {:?}", sub.modifications);
        println!("sub.start = {:?}", sub.start);

        // The modification should be captured in modifications map
        // For `sub(x(start = 10))`, we expect modifications to have "x" key
        // or start to be stored somewhere
        println!("sub.annotation = {:?}", sub.annotation);
    }

    #[test]
    fn test_alias_component_start_is_parsed_as_start_value() {
        let source = r#"
type Voltage = Real;

model Test
    Voltage v(start = 1.25);
end Test;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");
        let v = model.components.get("v").expect("v should exist");

        match &v.start {
            ast::Expression::Terminal {
                terminal_type,
                token,
                ..
            } => {
                assert_eq!(*terminal_type, ast::TerminalType::UnsignedReal);
                assert_eq!(&*token.text, "1.25");
            }
            other => panic!(
                "expected start expression for alias component, got: {:?}",
                other
            ),
        }

        assert!(
            v.modifications.contains_key("start"),
            "Alias start modifier should still be preserved for non-builtins"
        );
    }

    #[test]
    fn test_nested_class_inner_outer_prefixes_are_preserved() {
        let source = r#"
model Test
    inner model LocalInner
        Real x;
    end LocalInner;

    outer model LocalOuter
        Real x;
    end LocalOuter;
end Test;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");

        let local_inner = model
            .classes
            .get("LocalInner")
            .expect("inner nested class should exist");
        assert!(local_inner.is_inner);
        assert!(!local_inner.is_outer);

        let local_outer = model
            .classes
            .get("LocalOuter")
            .expect("outer nested class should exist");
        assert!(local_outer.is_outer);
        assert!(!local_outer.is_inner);
    }

    #[test]
    fn test_element_level_redeclare_prefix_is_preserved() {
        let source = r#"
model Test
    redeclare model Local
        Real x;
    end Local;

    redeclare Test.Local c;
end Test;
"#;

        let ast = parse_to_ast(source, "test.mo").expect("Parse should succeed");
        let model = ast.classes.get("Test").expect("Test should exist");

        assert!(
            model
                .classes
                .get("Local")
                .is_some_and(|class| class.is_redeclare)
        );
        assert!(
            model
                .components
                .get("c")
                .is_some_and(|component| component.is_redeclare)
        );
    }

    #[test]
    fn test_inner_keyword_vs_identifier() {
        // "inner" (lowercase) is a keyword, but "Inner" (capital) should be a valid identifier
        let source = r#"
model Test
    inner Real x;
end Test;
"#;
        let result = parse_to_ast(source, "test.mo");
        assert!(
            result.is_ok(),
            "'inner Real x' should parse as inner-prefixed component - got: {:?}",
            result
        );
    }

    #[test]
    fn test_parse_reports_multiple_missing_semicolons() {
        let source = r#"
model Broken
  Real a
  Real b
equation
  a = 1
  b = 2
end Broken
"#;

        let result = parse_to_ast_with_errors(source, "test.mo");
        assert!(result.is_err(), "Expected parse failure");

        let errors = result.expect_err("parse should fail");
        assert!(
            errors.len() >= 3,
            "expected multiple syntax errors, got {}",
            errors.len()
        );
    }

    #[test]
    fn test_missing_semicolon_does_not_mislabel_reserved_keyword() {
        let source = r#"
model A
  Real a
equation
  a = 1;
end A;
"#;

        let err = parse_to_ast(source, "test.mo").expect_err("Expected parse failure");
        let msg = err.to_string();
        assert!(
            !msg.contains("`equation` is a reserved keyword"),
            "should report missing semicolon, not reserved keyword misuse:\n{}",
            msg
        );
    }

    #[test]
    fn test_missing_semicolon_before_end_has_non_dummy_span() {
        let source = r#"
model Ball
  Real x(start=0);
  Real v(start=1);
equation
  der(x) = v;
  der(v) = -9.81
end Ball;
"#;

        let errors =
            parse_to_ast_with_errors(source, "test.mo").expect_err("Expected parse failure");
        let end_error = errors
            .iter()
            .find_map(|error| {
                let ParseError::SyntaxError { message, span, .. } = error else {
                    return None;
                };
                (message.contains("`end`") || message.contains("'end'")).then_some(*span)
            })
            .expect("expected reserved/end parse error");
        assert!(
            end_error.start.0 > 0 || end_error.end.0 > 1,
            "expected non-dummy span for missing semicolon before `end`, got {:?}",
            end_error
        );
    }

    #[test]
    fn test_missing_semicolon_between_equations_before_der_has_non_dummy_span() {
        let source = r#"
model Ball
  Real x(start=0);
  Real v(start=1);
equation
  der(x) = v
  der(v) = -9.81;
end Ball;
"#;

        let errors =
            parse_to_ast_with_errors(source, "test.mo").expect_err("Expected parse failure");
        let der_error = errors
            .iter()
            .find_map(|error| {
                let ParseError::SyntaxError { message, span, .. } = error else {
                    return None;
                };
                (message.contains("`der`") || message.contains("'der'")).then_some(*span)
            })
            .expect("expected der-related parse error");
        assert!(
            der_error.start.0 > 1 || der_error.end.0 > 2,
            "expected non-origin span for missing semicolon before `der`, got {:?}",
            der_error
        );
    }

    #[test]
    fn test_duplicate_declaration_has_non_dummy_identifier_span() {
        let source = r#"
model Ball
  Real x(start=0);
  Real x;
  Real v(start=1);
equation
  der(x) = v;
  der(v) = -9.81;
end Ball;
"#;
        let errors =
            parse_to_ast_with_errors(source, "test.mo").expect_err("Expected parse failure");
        let duplicate_span = errors
            .iter()
            .find_map(|error| {
                let ParseError::SyntaxError { message, span, .. } = error else {
                    return None;
                };
                message
                    .contains("Duplicate declaration of 'x'")
                    .then_some(*span)
            })
            .expect("expected duplicate declaration error");
        assert!(
            duplicate_span.start.0 > 0 && duplicate_span.end.0 > duplicate_span.start.0,
            "expected non-dummy duplicate declaration span, got {:?}",
            duplicate_span
        );
        let highlighted = &source[duplicate_span.start.0..duplicate_span.end.0];
        assert_eq!(
            highlighted, "x",
            "expected duplicate identifier span to point at `x`, got {:?}",
            highlighted
        );
    }

    #[test]
    fn test_predefined_type_redeclaration_has_identifier_span() {
        let source = r#"
model Real
  Real x;
equation
  der(x) = 1;
end Real;
"#;

        let errors =
            parse_to_ast_with_errors(source, "test.mo").expect_err("Expected parse failure");
        let redeclare_span = errors
            .iter()
            .find_map(|error| {
                let ParseError::SyntaxError { message, span, .. } = error else {
                    return None;
                };
                message
                    .contains("Cannot redeclare predefined type 'Real'")
                    .then_some(*span)
            })
            .expect("expected predefined-type redeclaration error");
        assert!(
            redeclare_span.start.0 > 0 && redeclare_span.end.0 > redeclare_span.start.0,
            "expected non-dummy redeclaration span, got {:?}",
            redeclare_span
        );
        let highlighted = &source[redeclare_span.start.0..redeclare_span.end.0];
        assert_eq!(
            highlighted, "Real",
            "expected redeclared type span to point at class name, got {:?}",
            highlighted
        );
    }
}
