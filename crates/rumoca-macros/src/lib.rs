//! `model!(pub mod plant = "models/Plant.mo");` declares the module `plant`
//! holding the typed API (`Parameters`, `Inputs`, `States`, `Outputs`,
//! `Discretes`, `Model`) and `SimError` of the model named by the file stem,
//! and the whole module Rumoca's `rust-fixed-ode` target renders as
//! `plant::raw`. The path is relative to the crate's manifest. The executable
//! is `RUMOCA`, else `rumoca` on `PATH`, when this crate is built.
//!
//! Renders are cached under the system temp directory by model source and
//! executable identity, so recompiling the crate does not rerun Rumoca. Editing
//! the `.mo` file or replacing the executable rebuilds the module. Files the
//! model loads from library source roots are not tracked.

use std::collections::hash_map::DefaultHasher;
use std::fs;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::{SystemTime, UNIX_EPOCH};

use proc_macro::{Delimiter, Group, Ident, Literal, Punct, Spacing, Span, TokenStream, TokenTree};

include!(concat!(env!("OUT_DIR"), "/binary.rs"));

/// `model!(ATTRS VIS mod NAME = "path/Model.mo");`
#[proc_macro]
pub fn model(input: TokenStream) -> TokenStream {
    match expand(input) {
        Ok(tokens) => tokens,
        Err((span, message)) => compile_error(span, &message),
    }
}

type Failure = (Span, String);

fn expand(input: TokenStream) -> Result<TokenStream, Failure> {
    let tokens = flatten(input);
    let at = |i: usize| tokens.get(i).map_or_else(Span::call_site, TokenTree::span);
    let mut i = 0;
    let mut attributes = String::new();
    while matches!(tokens.get(i), Some(TokenTree::Punct(p)) if p.as_char() == '#') {
        let Some(TokenTree::Group(body)) = tokens.get(i + 1) else {
            return Err((at(i + 1), "expected an attribute".into()));
        };
        attributes.push_str(&format!("#{body} "));
        i += 2;
    }
    let mut vis = String::new();
    if is_ident(tokens.get(i), "pub") {
        vis.push_str("pub");
        i += 1;
        if let Some(TokenTree::Group(group)) = tokens.get(i)
            && group.delimiter() == Delimiter::Parenthesis
        {
            vis.push_str(&group.to_string());
            i += 1;
        }
    }
    if !is_ident(tokens.get(i), "mod") {
        return Err((at(i), "expected `mod NAME = \"path/Model.mo\"`".into()));
    }
    let Some(TokenTree::Ident(name)) = tokens.get(i + 1) else {
        return Err((at(i + 1), "expected the module name".into()));
    };
    if !matches!(tokens.get(i + 2), Some(TokenTree::Punct(p)) if p.as_char() == '=') {
        return Err((at(i + 2), "expected `=`".into()));
    }
    let Some(TokenTree::Literal(literal)) = tokens.get(i + 3) else {
        return Err((at(i + 3), "expected a string path to a `.mo` file".into()));
    };
    if tokens.len() > i + 4 {
        return Err((at(i + 4), "unexpected tokens after the path".into()));
    }
    let span = literal.span();
    let fail = |message: String| (span, message);
    let relative =
        string_literal(literal).ok_or_else(|| fail("expected a plain string literal".into()))?;
    let manifest = std::env::var_os("CARGO_MANIFEST_DIR")
        .ok_or_else(|| fail("CARGO_MANIFEST_DIR is not set".into()))?;
    let source = Path::new(&manifest).join(&relative);
    let rendered = render(&source).map_err(fail)?;
    format!(
        "{attributes}{vis} mod {name} {{\n\
             #[allow(clippy::all, unused_parens)] #[path = {rendered:?}] pub mod raw;\n\
             pub use raw::typed::*;\n\
             pub use raw::SimError;\n\
             const _: &[u8] = include_bytes!({source:?});\n\
         }}",
        rendered = rendered.display().to_string(),
        source = source.display().to_string(),
    )
    .parse()
    .map_err(|error| fail(format!("expansion does not parse: {error}")))
}

/// Renders `source` once per (model source, executable) and returns the module file.
fn render(source: &Path) -> Result<PathBuf, String> {
    if BINARY.is_empty() {
        return Err(
            "no Rumoca executable: set RUMOCA or put `rumoca` on PATH, then rebuild".into(),
        );
    }
    let bytes = fs::read(source).map_err(|error| format!("read {}: {error}", source.display()))?;
    let model = source
        .file_stem()
        .and_then(|stem| stem.to_str())
        .ok_or_else(|| format!("{} has no model name", source.display()))?;
    let mut hasher = DefaultHasher::new();
    (env!("CARGO_PKG_VERSION"), BINARY, BINARY_ID, model, &bytes).hash(&mut hasher);
    let cache = std::env::temp_dir()
        .join("rumoca-macros")
        .join(format!("{:016x}", hasher.finish()));
    let module = cache.join(format!("{model}_fixed_ode.rs"));
    if module.is_file() {
        return Ok(module);
    }
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |time| time.as_nanos());
    let staging = cache.with_extension(format!("{}-{nanos}", std::process::id()));
    fs::create_dir_all(&staging)
        .map_err(|error| format!("create {}: {error}", staging.display()))?;
    let mut command = Command::new(BINARY);
    command
        .arg("compile")
        .arg(source)
        .args(["--model", model, "--target", "rust-fixed-ode", "--output"])
        .arg(&staging);
    let output = command
        .output()
        .map_err(|error| format!("run {BINARY}: {error}"))?;
    if !output.status.success() {
        let _ = fs::remove_dir_all(&staging);
        return Err(format!(
            "{command:?} failed ({}):\n{}",
            output.status,
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    // Another expansion may have published the same render first; either copy is identical.
    if fs::rename(&staging, &cache).is_err() {
        let _ = fs::remove_dir_all(&staging);
    }
    if module.is_file() {
        Ok(module)
    } else {
        Err(format!("{command:?} did not write {}", module.display()))
    }
}

/// Tokens with `None`-delimited groups (from `macro_rules!` fragments) spliced in.
fn flatten(input: TokenStream) -> Vec<TokenTree> {
    input
        .into_iter()
        .flat_map(|token| match token {
            TokenTree::Group(group) if group.delimiter() == Delimiter::None => {
                flatten(group.stream())
            }
            token => vec![token],
        })
        .collect()
}

fn is_ident(token: Option<&TokenTree>, word: &str) -> bool {
    matches!(token, Some(TokenTree::Ident(ident)) if ident.to_string() == word)
}

/// The contents of `"..."` without escapes.
fn string_literal(literal: &Literal) -> Option<String> {
    let text = literal.to_string();
    let inner = text.strip_prefix('"')?.strip_suffix('"')?;
    (!inner.contains('\\')).then(|| inner.to_owned())
}

fn compile_error(span: Span, message: &str) -> TokenStream {
    let mut text = Literal::string(message);
    text.set_span(span);
    let mut args = Group::new(Delimiter::Parenthesis, TokenTree::Literal(text).into());
    args.set_span(span);
    let mut bang = Punct::new('!', Spacing::Alone);
    bang.set_span(span);
    let mut semi = Punct::new(';', Spacing::Alone);
    semi.set_span(span);
    [
        TokenTree::Ident(Ident::new("compile_error", span)),
        TokenTree::Punct(bang),
        TokenTree::Group(args),
        TokenTree::Punct(semi),
    ]
    .into_iter()
    .collect()
}
