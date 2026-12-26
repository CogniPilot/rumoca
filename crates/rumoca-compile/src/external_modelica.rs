//! Supply private Modelica sources to the ordinary resolver before it issues
//! declaration and iterator identities. User source roots cannot override them.

use anyhow::{Context, Result, ensure};
use rumoca_core::SourceMap;
use rumoca_ir_ast as ast;
use rumoca_phase_flatten::external_modelica::{FFT_PACKAGE, needs_fft};

use crate::embedded_packages::EMBEDDED_PACKAGES;

pub(crate) fn parsed_tree(
    mut definition: ast::StoredDefinition,
    mut sources: SourceMap,
) -> Result<ast::ParsedTree> {
    if definition.classes.values().any(uses_fft) {
        let package = fft_package(&mut sources)?;
        ensure!(
            definition
                .classes
                .insert(FFT_PACKAGE.to_owned(), package)
                .is_none(),
            "reserved private package {FFT_PACKAGE}"
        );
    }
    let mut tree = ast::ClassTree::from_parsed(definition);
    tree.source_map = sources;
    Ok(ast::ParsedTree::new(tree))
}

fn uses_fft(class: &ast::ClassDef) -> bool {
    needs_fft(class) || class.classes.values().any(uses_fft)
}

fn fft_package(sources: &mut SourceMap) -> Result<ast::ClassDef> {
    let fft = EMBEDDED_PACKAGES
        .iter()
        .find(|package| package.name == "FFT")
        .context("missing embedded FFT package")?;
    // Only the real transform closure is self-contained. Grid helpers refer
    // to the public Rumoca and Modelica packages.
    let mut members = ast::AstIndexMap::default();
    for file in [
        "package",
        "amplitudesAndPhases",
        "realForward",
        "twiddles",
        "transform",
        "mixedRadix",
        "factors",
        "powerOfTwo",
    ] {
        let path = format!("Rumoca/FFT/{file}.mo");
        let (_, source) = fft
            .files
            .iter()
            .find(|(name, _)| *name == path)
            .with_context(|| format!("missing embedded {path}"))?;
        let uri = format!("embedded:/{path}");
        sources.add(&uri, source);
        let parsed = crate::parse::parse_source_to_ast(source, &uri)?;
        members.extend(parsed.classes);
    }
    let mut package = members
        .shift_remove("FFT")
        .context("missing FFT declaration")?;
    package.name.text = FFT_PACKAGE.into();
    package.encapsulated = true;
    package.classes = members;
    Ok(package)
}
