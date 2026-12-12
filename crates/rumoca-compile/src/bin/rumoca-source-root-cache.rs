//! Build a portable source-root cache for a detached Rumoca client.

use std::ffi::OsString;
use std::path::PathBuf;

use anyhow::{Context, Result, bail};
use rumoca_compile::source_roots::{
    PortableSourceRoot, PortableSourceRootCacheIssue, write_model_source_root_cache,
    write_portable_source_root_cache,
};

fn main() -> Result<()> {
    let Args {
        model,
        entries,
        output,
        roots,
    } = parse_args(std::env::args_os().skip(1))?;
    let report = match &model {
        Some(model) => write_model_source_root_cache(&output, &roots, model, &entries)?,
        None => write_portable_source_root_cache(&output, &roots)?,
    };
    for issue in report.issues {
        match issue {
            PortableSourceRootCacheIssue::MissingRoot { key, path } => {
                eprintln!(
                    "source-root cache: skipping missing root {key}={}",
                    path.display()
                );
            }
            PortableSourceRootCacheIssue::ParseFailed { uri, message } => {
                eprintln!("source-root cache: skipping {uri}: {message}");
            }
        }
    }
    if report.wrote_cache {
        eprintln!(
            "source-root cache: wrote {} definitions to {}",
            report.definition_count,
            output.display()
        );
    } else {
        eprintln!(
            "source-root cache: no Modelica sources parsed; did not write {}",
            output.display()
        );
    }
    Ok(())
}

#[derive(Debug)]
struct Args {
    /// Only the documents a strict compile of this model reads.
    model: Option<String>,
    /// Files the client supplies itself: read for the closure, not cached.
    entries: Vec<PathBuf>,
    output: PathBuf,
    roots: Vec<PortableSourceRoot>,
}

const USAGE: &str =
    "usage: rumoca-source-root-cache [--model CLASS [--entry FILE]...] OUTPUT [KEY PATH]...";

fn parse_args(args: impl Iterator<Item = OsString>) -> Result<Args> {
    let mut args = args.peekable();
    let model = if args.peek().is_some_and(|arg| arg == "--model") {
        args.next();
        let class = args.next().context(USAGE)?;
        Some(
            class
                .into_string()
                .map_err(|_| anyhow::anyhow!("--model CLASS must be valid UTF-8"))?,
        )
    } else {
        None
    };
    let mut entries = Vec::new();
    while args.peek().is_some_and(|arg| arg == "--entry") {
        args.next();
        entries.push(PathBuf::from(args.next().context(USAGE)?));
    }
    if !entries.is_empty() && model.is_none() {
        bail!("--entry needs --model");
    }
    let output = args.next().map(PathBuf::from).context(USAGE)?;
    let mut roots = Vec::new();
    while let Some(key) = args.next() {
        let path = args
            .next()
            .context("each source-root KEY must be followed by PATH")?;
        let key = key
            .into_string()
            .map_err(|_| anyhow::anyhow!("source-root KEY must be valid UTF-8"))?;
        roots.push(PortableSourceRoot::new(key, PathBuf::from(path))?);
    }
    if roots.is_empty() {
        bail!("at least one source-root KEY PATH pair is required");
    }
    Ok(Args {
        model,
        entries,
        output,
        roots,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_output_and_source_root_pairs() {
        let Args {
            model,
            entries,
            output,
            roots,
        } = parse_args(
            ["cache.bin.gz", "msl", "/tmp/msl", "cmm", "/tmp/cmm"]
                .into_iter()
                .map(OsString::from),
        )
        .expect("parse args");
        assert_eq!(model, None);
        assert!(entries.is_empty());
        assert_eq!(output, PathBuf::from("cache.bin.gz"));
        assert_eq!(roots.len(), 2);
        assert_eq!(roots[0].key(), "msl");
        assert_eq!(roots[1].path(), PathBuf::from("/tmp/cmm"));
    }

    #[test]
    fn parses_a_model_scope() {
        let args = parse_args(
            ["--model", "Lib.Plant", "plant.bin.gz", "lib", "/tmp/lib"]
                .into_iter()
                .map(OsString::from),
        )
        .expect("parse args");
        assert_eq!(args.model.as_deref(), Some("Lib.Plant"));
        assert_eq!(args.output, PathBuf::from("plant.bin.gz"));
        assert!(parse_args(["--model"].into_iter().map(OsString::from)).is_err());
        let args = parse_args(
            [
                "--model",
                "Example",
                "--entry",
                "a.mo",
                "--entry",
                "b.mo",
                "out.bin.gz",
                "lib",
                "/tmp/lib",
            ]
            .into_iter()
            .map(OsString::from),
        )
        .expect("parse args");
        assert_eq!(args.entries, [PathBuf::from("a.mo"), PathBuf::from("b.mo")]);
        assert!(
            parse_args(
                ["--entry", "a.mo", "out.bin.gz", "lib", "/tmp/lib"]
                    .into_iter()
                    .map(OsString::from)
            )
            .is_err()
        );
    }

    #[test]
    fn rejects_unpaired_source_root() {
        let error = parse_args(["cache.bin.gz", "msl"].into_iter().map(OsString::from))
            .expect_err("missing path must fail");
        assert!(error.to_string().contains("followed by PATH"));
    }
}
