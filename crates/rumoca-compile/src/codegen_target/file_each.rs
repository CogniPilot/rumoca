//! Per-item expansion of a `[[files]]` entry (`each = "function"`).
//!
//! A plain entry renders one product file. An `each` entry renders one file
//! per item of a template-context collection, with that item bound to a
//! context name in both the output path and the template. The binding is a
//! `{% set %}` prefix on the template source, so every render path that
//! renders a template string honors it without a second context schema, and
//! the items are exactly the ones the template context exposes.

use anyhow::{Context, Result, bail};
use serde::Deserialize;

use super::TargetFile;

/// Collection an `each` `[[files]]` entry renders one file per item of.
#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum TargetFileEach {
    /// Every entry of `dae.functions`, bound to `function`.
    Function,
}

impl TargetFileEach {
    /// The context name an item is bound to.
    pub fn item_name(self) -> &'static str {
        match self {
            Self::Function => "function",
        }
    }

    fn count_template(self) -> &'static str {
        match self {
            Self::Function => "{{ dae.functions | length }}",
        }
    }

    fn binding(self, index: usize) -> String {
        match self {
            Self::Function => format!("{{% set function = dae.functions[{index}] %}}"),
        }
    }
}

/// The template prefixes one `[[files]]` entry renders with: a single empty
/// prefix for a plain entry, one item binding per item for an `each` entry
/// (none when the collection is empty).
///
/// `render` renders a template string against the same context the entry's
/// own templates see.
pub fn target_file_bindings(
    file: &TargetFile,
    render: impl FnOnce(&str) -> Result<String>,
) -> Result<Vec<String>> {
    let Some(each) = file.each else {
        return Ok(vec![String::new()]);
    };
    let count = render(each.count_template())?;
    let count: usize = count
        .trim()
        .parse()
        .with_context(|| format!("count `each` items for target file '{}'", file.path))?;
    Ok((0..count).map(|index| each.binding(index)).collect())
}

/// `source` with an item binding in front (borrowed when there is none).
pub fn bind_template<'a>(binding: &str, source: &'a str) -> std::borrow::Cow<'a, str> {
    if binding.is_empty() {
        std::borrow::Cow::Borrowed(source)
    } else {
        std::borrow::Cow::Owned(format!("{binding}{source}"))
    }
}

/// Where an `each` entry's files live and how their paths look: the entry's
/// path is `<directory>/<prefix><item part><suffix>`, where the item part
/// starts at the first template tag naming the item (`function`) and may
/// contain directories, the directory may name `model_name`, and the suffix
/// is fixed (such as `.lean`). A compile removes the files a previous compile
/// wrote there (those below the directory whose relative path matches)
/// before it writes, so a failed compile or one with fewer items leaves no
/// stale per-item file behind.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EachOutputPattern {
    /// Directory template, relative to the output directory.
    pub dir: String,
    /// Fixed start of a file's path relative to `dir`.
    pub prefix: String,
    /// Fixed end of a file's path; never empty.
    pub suffix: String,
}

impl EachOutputPattern {
    /// The pattern of an `each` entry's `path`.
    pub fn of(path: &str, each: TargetFileEach) -> Result<Self> {
        let refuse = |why: &str| -> Result<Self> {
            bail!(
                "[[files]] `each` path '{path}' {why}; write it as \
                 `<directory>/<path naming the item><suffix>`, e.g. \
                 `fn/{{{{ function.name }}}}.lean`"
            )
        };
        let item = each.item_name();
        let mut tags = path.match_indices('{').map(|(start, _)| start);
        let Some(item_start) = tags.find(|&start| {
            path[start..]
                .find('}')
                .is_some_and(|end| path[start..start + end].contains(item))
        }) else {
            return refuse("does not name the item");
        };
        let Some((dir, prefix)) = path[..item_start].rsplit_once('/') else {
            return refuse("names no directory before the item");
        };
        let suffix = &path[path.rfind('}').map_or(path.len(), |end| end + 1)..];
        if dir.trim().is_empty() || suffix.is_empty() || suffix.contains('/') {
            return refuse("needs a directory and a fixed file-name suffix");
        }
        if prefix.contains(['{', '}']) {
            return refuse("has template syntax between the directory and the item");
        }
        Ok(Self {
            dir: dir.to_string(),
            prefix: prefix.to_string(),
            suffix: suffix.to_string(),
        })
    }

    /// Whether a file at `relative` (below `dir`, `/`-separated) is one this
    /// entry renders.
    pub fn matches(&self, relative: &str) -> bool {
        relative.len() > self.prefix.len() + self.suffix.len()
            && relative.starts_with(&self.prefix)
            && relative.ends_with(&self.suffix)
    }
}
