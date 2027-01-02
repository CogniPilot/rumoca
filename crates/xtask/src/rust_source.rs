//! Token pairs used by source review, including the bodies of unexpanded macros.
use anyhow::{Result, anyhow};
use proc_macro2::{Delimiter, Group, TokenStream, TokenTree};

/// Return the inclusive line span from the prefix token to the closing delimiter.
/// Only siblings can form a pair. Rust's tokenizer keeps literals opaque and
/// skips comments without moving the original source coordinates.
pub(crate) fn matching_groups(
    text: &str,
    delimiter: Delimiter,
    matches: impl Fn(&TokenTree, &Group) -> bool,
) -> Result<Vec<(usize, usize)>> {
    let tokens = text.parse::<TokenStream>().map_err(|err| {
        anyhow!(
            "Rust tokenization failed at {:?}: {err}",
            err.span().start()
        )
    })?;
    let mut spans = Vec::new();
    let mut pending = vec![tokens];
    while let Some(stream) = pending.pop() {
        let mut current = None;
        for token in stream {
            let previous = current.replace(token);
            let Some(TokenTree::Group(group)) = &current else {
                continue;
            };
            pending.push(group.stream());
            if group.delimiter() == delimiter
                && let Some(prefix) = previous
                && matches(&prefix, group)
            {
                spans.push((prefix.span().start().line, group.span_close().end().line));
            }
        }
    }
    spans.sort_unstable();
    Ok(spans)
}
