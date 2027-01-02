//! Check Rust source attributes across configurations, independent of the host.

use proc_macro2::TokenTree;
use syn::Meta;
use syn::ext::IdentExt;
use syn::parse::Parser;
use syn::punctuated::Punctuated;

pub(super) fn named(path: &syn::Path, name: &str) -> bool {
    path.get_ident().is_some_and(|ident| ident.unraw() == name)
}

pub(super) fn any(meta: &Meta, matches: fn(&Meta) -> syn::Result<bool>) -> syn::Result<bool> {
    let Meta::List(list) = meta else {
        return matches(meta);
    };
    if !named(&list.path, "cfg_attr") {
        return matches(meta);
    }
    // A predicate can be a boolean literal, not a Meta. Commas in all/any
    // belong to a token group, so only the first top-level comma separates it.
    let mut tokens = list.tokens.clone().into_iter();
    if !tokens.any(|t| matches!(t, TokenTree::Punct(p) if p.as_char() == ',')) {
        return Err(syn::Error::new_spanned(meta, "missing cfg_attr arguments"));
    }
    let parse = Punctuated::<Meta, syn::Token![,]>::parse_terminated;
    for attr in parse.parse2(tokens.collect())? {
        if any(&attr, matches)? {
            return Ok(true);
        }
    }
    Ok(false)
}
