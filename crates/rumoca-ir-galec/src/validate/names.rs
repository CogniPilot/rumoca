//! Name analysis (trap T13, S-2.1/S-2.5, GAL-015 collision surface).
//!
//! Checks every DECLARATION site: identifier legality (ASCII-letter-first,
//! `[A-Za-z0-9_]` continuation, no reserved-name collision per namespace),
//! quoted-identifier well-formedness against the full `quoted-identifier`
//! grammar (literal positive indices, no whitespace), declaration
//! uniqueness per namespace, and block-interface ordering.
//!
//! Beta 2 §3.7 requires block variables and functions to have distinct
//! names. Locals can shadow block variables, never functions. Iterator
//! names can be reused in sibling loops, never nested loops.
//!
//! Reference sites are NOT name-checked here — they legitimately name
//! reserved things (builtin calls, predefined signals) and are covered by
//! resolution in the other analyses. Matching `end` names (S-2.1) are
//! guaranteed by construction: the AST stores each block/compartment/
//! function name exactly once and templates render that identity at both ends.

use crate::ast::{
    Condition, Identifier, InterfaceKind, Name, Spanned, Statement, UserFunction,
    VariableDeclaration,
};
use crate::builtins::{is_lexically_reserved, is_reserved_name};
use crate::diagnostic::{GalecError, Location, PathSegment};
use crate::lexical::plain_identifier_shape_error;

use super::context::{BlockContext, lexeme};

/// Which reserved-name surface applies at a declaration site (S-2.5).
#[derive(Clone, Copy)]
enum ReservedSurface {
    /// The function namespace: keywords plus builtins, Appendix C names,
    /// and predefined signals.
    Full,
    /// Legacy compartments, rejected separately in the lifecycle check.
    Lexical,
}

impl ReservedSurface {
    fn is_reserved(self, name: &str) -> bool {
        match self {
            Self::Full => is_reserved_name(name),
            Self::Lexical => is_lexically_reserved(name),
        }
    }
}

pub(super) fn check(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    let block = ctx.block;
    let block_path = || vec![PathSegment::Block(lexeme(&block.name))];
    check_name(
        &block.name,
        &Location::at(block_path()),
        ReservedSurface::Full,
        diags,
    );
    check_interface(ctx, diags);
    check_state_entities(ctx, diags);
    check_compartments(ctx, diags);
    check_error_signals(ctx, diags);
    check_functions(ctx, diags);
    for body in ctx.bodies() {
        check_body_names(ctx, &body, diags);
    }
}

/// Check a declared [`Name`] (plain or quoted) at a location.
fn check_name(
    name: &Name,
    location: &Location,
    surface: ReservedSurface,
    diags: &mut Vec<GalecError>,
) {
    match name {
        Name::Ident(id, _) => check_identifier(id, location, surface, diags),
        Name::Quoted(content, _) => check_quoted(content, location, diags),
    }
}

fn check_identifier(
    id: &Identifier,
    location: &Location,
    surface: ReservedSurface,
    diags: &mut Vec<GalecError>,
) {
    let name = id.as_str();
    if name.is_empty() {
        diags.push(GalecError::EmptyIdentifier {
            location: location.clone(),
        });
        return;
    }
    if let Some(reason) = plain_identifier_shape_error(name) {
        diags.push(GalecError::IllegalIdentifier {
            location: location.clone(),
            name: name.to_string(),
            reason,
        });
        return;
    }
    if surface.is_reserved(name) {
        diags.push(GalecError::ReservedName {
            location: location.clone(),
            name: name.to_string(),
        });
    }
}

/// Check quoted names against §3.2, including groups and dimensions.
fn check_quoted(content: &str, location: &Location, diags: &mut Vec<GalecError>) {
    if let Some(reason) = quoted_content_error(content) {
        diags.push(GalecError::MalformedQuotedIdentifier {
            location: location.clone(),
            content: content.to_string(),
            reason,
        });
    }
}

fn quoted_content_error(content: &str) -> Option<&'static str> {
    if content.is_empty() {
        return Some("empty quoted identifier");
    }
    if content.chars().any(|c| c.is_whitespace() || c.is_control()) {
        return Some("whitespace is not allowed inside quoted identifiers");
    }
    if content.contains('\'') {
        return Some("quote character inside quoted identifier");
    }
    check_quoted_form(content)
}

/// Parse nested qualifiers iteratively. A closing parenthesis completes
/// an element, which can itself carry dimensions or end a containing group.
fn check_quoted_form(mut rest: &str) -> Option<&'static str> {
    let mut depth = 0usize;
    loop {
        let end = rest.find(['(', '[', '.', ',', ')']).unwrap_or(rest.len());
        let (part, tail) = rest.split_at(end);
        let body = part.trim_start_matches('_');
        if !body.is_empty() && plain_identifier_shape_error(body).is_some() {
            return Some("invalid name in quoted qualifier");
        }
        if let Some(inner) = tail.strip_prefix('(') {
            depth += 1;
            rest = inner;
            continue;
        }
        if part.is_empty() {
            return Some("empty element in quoted qualifier");
        }
        match quoted_suffix(tail, depth) {
            Ok(next) => (rest, depth) = next,
            Err(reason) => return Some(reason),
        }
        if rest.is_empty() {
            return (depth != 0).then_some("unterminated group in quoted qualifier");
        }
        if !rest.starts_with('.') && !(depth > 0 && rest.starts_with(',')) {
            return Some("unexpected separator in quoted qualifier");
        }
        rest = &rest[1..];
    }
}

/// Consume dimensions and closing groups for the just-completed element.
fn quoted_suffix(mut rest: &str, mut depth: usize) -> Result<(&str, usize), &'static str> {
    loop {
        if let Some(dims) = rest.strip_prefix('[') {
            let (indices, tail) = dims
                .split_once(']')
                .ok_or("unterminated dimensions in quoted qualifier")?;
            if !indices.split(',').all(is_positive_integer) {
                return Err("indices must be literal positive integers");
            }
            rest = tail;
        }
        let Some(tail) = rest.strip_prefix(')') else {
            return Ok((rest, depth));
        };
        depth = depth
            .checked_sub(1)
            .ok_or("unmatched closing parenthesis in quoted qualifier")?;
        rest = tail;
    }
}

fn is_positive_integer(text: &str) -> bool {
    let mut chars = text.chars();
    chars.next().is_some_and(|c| c.is_ascii_digit() && c != '0')
        && chars.all(|c| c.is_ascii_digit())
}

fn check_interface(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    let rank = |kind: InterfaceKind| match kind {
        InterfaceKind::Input => 0,
        InterfaceKind::Output => 1,
        InterfaceKind::TunableParameter => 2,
    };
    let mut highest = 0;
    for var in &ctx.block.interface {
        if rank(var.kind) < highest {
            diags.push(GalecError::InterfaceVariableOrder {
                location: variable_location(ctx, &var.decl),
                name: lexeme(&var.decl.name),
            });
        }
        highest = highest.max(rank(var.kind));
    }
}

/// Block variables and functions share one namespace (§3.7).
fn check_state_entities(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    let mut seen: Vec<String> = Vec::new();
    let decls = ctx
        .block
        .interface
        .iter()
        .map(|v| &v.decl)
        .chain(ctx.block.protected.iter().map(|e| &e.decl));
    for decl in decls {
        let location = variable_location(ctx, decl);
        check_name(&decl.name, &location, ReservedSurface::Full, diags);
        note_duplicate(
            &mut seen,
            lexeme(&decl.name),
            "block state entities",
            &location,
            diags,
        );
    }
}

fn check_compartments(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    let mut seen_compartments: Vec<String> = Vec::new();
    for compartment in &ctx.block.compartments {
        let path = vec![
            PathSegment::Block(lexeme(&ctx.block.name)),
            PathSegment::Compartment(lexeme(&compartment.name)),
        ];
        let location = Location::at(path.clone());
        check_name(&compartment.name, &location, ReservedSurface::Full, diags);
        note_duplicate(
            &mut seen_compartments,
            lexeme(&compartment.name),
            "functions and compartments",
            &location,
            diags,
        );
        let mut seen: Vec<String> = Vec::new();
        for entity in &compartment.entities {
            let mut entity_path = path.clone();
            entity_path.push(PathSegment::Variable(lexeme(&entity.decl.name)));
            let entity_location = Location::at(entity_path);
            // Compartment entities are state entities: lexical surface only.
            check_name(
                &entity.decl.name,
                &entity_location,
                ReservedSurface::Lexical,
                diags,
            );
            note_duplicate(
                &mut seen,
                lexeme(&entity.decl.name),
                "compartment entities",
                &entity_location,
                diags,
            );
        }
    }
}

fn check_error_signals(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    let mut seen: Vec<String> = Vec::new();
    for signal in &ctx.block.error_signals {
        let location = Location::at(vec![
            PathSegment::Block(lexeme(&ctx.block.name)),
            PathSegment::Variable(signal.0.clone()),
        ]);
        check_identifier(signal, &location, ReservedSurface::Full, diags);
        note_duplicate(
            &mut seen,
            signal.0.clone(),
            "error signals",
            &location,
            diags,
        );
    }
}

/// Include block variables in collision checks for user functions.
fn check_functions(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    let mut seen: Vec<String> = ctx
        .block
        .compartments
        .iter()
        .map(|c| lexeme(&c.name))
        .collect();
    seen.extend(ctx.entities.keys().cloned());
    let functions = ctx
        .block
        .protected_functions
        .iter()
        .chain(&ctx.block.public_functions);
    for function in functions {
        let location = function_location(ctx, function);
        check_name(&function.name, &location, ReservedSurface::Full, diags);
        note_duplicate(
            &mut seen,
            lexeme(&function.name),
            "block variables and functions",
            &location,
            diags,
        );
    }
}

/// Parameter/local names within one body: legality, mutual uniqueness, and
/// no collision with function/compartment names (S-2.5). Loop iterators and
/// signal closures are declaration sites too.
fn check_body_names(
    ctx: &BlockContext<'_>,
    body: &super::context::BodyView<'_>,
    diags: &mut Vec<GalecError>,
) {
    let base = vec![
        PathSegment::Block(lexeme(&ctx.block.name)),
        body.segment.clone(),
    ];
    let mut seen: Vec<String> = Vec::new();
    let decls = body
        .parameters
        .iter()
        .map(|p| &p.decl)
        .chain(body.locals.iter());
    for decl in decls {
        let mut path = base.clone();
        path.push(PathSegment::Local(lexeme(&decl.name)));
        let location = Location::at(path);
        check_name(&decl.name, &location, ReservedSurface::Full, diags);
        let name = lexeme(&decl.name);
        if ctx.functions.contains_key(&name) || ctx.compartments.contains_key(&name) {
            diags.push(GalecError::DuplicateName {
                location: location.clone(),
                name: name.clone(),
                namespace: "parameters/locals vs functions/compartments",
            });
        }
        note_duplicate(&mut seen, name, "parameters and locals", &location, diags);
    }
    seen.extend(ctx.functions.keys().cloned());
    check_statement_declarations(body.statements, &base, &mut seen, diags);
}

fn check_statement_declarations(
    statements: &[Spanned<Statement>],
    base: &[PathSegment],
    seen: &mut Vec<String>,
    diags: &mut Vec<GalecError>,
) {
    for (index, statement) in statements.iter().enumerate() {
        let mut path = base.to_vec();
        path.push(PathSegment::Statement(index));
        match &statement.node {
            Statement::For(for_loop) => {
                let outer = seen.len();
                if let Some(iterator) = &for_loop.iterator {
                    note_duplicate(
                        seen,
                        lexeme(iterator),
                        "loop scope",
                        &Location::at(path.clone()),
                        diags,
                    );
                    check_name(
                        iterator,
                        &Location::at(path.clone()),
                        ReservedSurface::Full,
                        diags,
                    );
                }
                check_statement_declarations(&for_loop.body, &path, seen, diags);
                seen.truncate(outer);
            }
            Statement::If(if_statement) => {
                check_if_declarations(if_statement, &path, seen, diags);
            }
            Statement::Assignment { .. }
            | Statement::MultiAssignment { .. }
            | Statement::Call(_)
            | Statement::Limit(_)
            | Statement::Signal(_) => {}
        }
    }
}

/// Signal-closures are declaration sites (scoped to the branch body).
fn check_if_declarations(
    if_statement: &crate::ast::IfStatement,
    path: &[PathSegment],
    seen: &mut Vec<String>,
    diags: &mut Vec<GalecError>,
) {
    for (branch_index, branch) in if_statement.branches.iter().enumerate() {
        let mut branch_path = path.to_vec();
        branch_path.push(PathSegment::Branch(branch_index));
        if let Condition::SignalCheck(check) = &branch.condition
            && let Some(closure) = &check.closure
        {
            let mut closure_path = branch_path.clone();
            closure_path.push(PathSegment::Condition);
            check_identifier(
                closure,
                &Location::at(closure_path),
                ReservedSurface::Full,
                diags,
            );
        }
        check_statement_declarations(&branch.body, &branch_path, seen, diags);
    }
    if let Some(else_body) = &if_statement.else_body {
        let mut else_path = path.to_vec();
        else_path.push(PathSegment::Else);
        check_statement_declarations(else_body, &else_path, seen, diags);
    }
}

fn note_duplicate(
    seen: &mut Vec<String>,
    name: String,
    namespace: &'static str,
    location: &Location,
    diags: &mut Vec<GalecError>,
) {
    // GALEC distinguishes x from 'x', while the execution and export
    // tables key entries on unquoted content. Refuse ambiguous spellings
    // in the same active namespace before any table can shadow a binding.
    if seen
        .iter()
        .any(|prior| prior.trim_matches('\'') == name.trim_matches('\''))
    {
        diags.push(GalecError::DuplicateName {
            location: location.clone(),
            name,
            namespace,
        });
    } else {
        seen.push(name);
    }
}

fn variable_location(ctx: &BlockContext<'_>, decl: &VariableDeclaration) -> Location {
    Location::at(vec![
        PathSegment::Block(lexeme(&ctx.block.name)),
        PathSegment::Variable(lexeme(&decl.name)),
    ])
}

fn function_location(ctx: &BlockContext<'_>, function: &UserFunction) -> Location {
    Location::at(vec![
        PathSegment::Block(lexeme(&ctx.block.name)),
        PathSegment::Function(lexeme(&function.name)),
    ])
}
