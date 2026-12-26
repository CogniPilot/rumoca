//! Supply private Modelica sources to the ordinary resolver before it issues
//! declaration and iterator identities. User source roots cannot override them.

use anyhow::{Context, Result, ensure};
use rumoca_core::SourceMap;
use rumoca_ir_ast as ast;
use rumoca_phase_flatten::external_modelica::Implementation;

use crate::embedded_packages::EMBEDDED_PACKAGES;

pub(crate) fn parsed_tree(
    mut definition: ast::StoredDefinition,
    mut sources: SourceMap,
) -> Result<ast::ParsedTree> {
    let mut required = Vec::new();
    collect_implementations(&definition.classes, &mut required);
    for implementation in required {
        let name = implementation.private_package();
        let package = private_package(implementation, &mut sources)?;
        ensure!(
            definition
                .classes
                .insert(name.to_owned(), package)
                .is_none(),
            "reserved private package {name}"
        );
    }
    let mut tree = ast::ClassTree::from_parsed(definition);
    tree.source_map = sources;
    Ok(ast::ParsedTree::new(tree))
}

fn collect_implementations(
    classes: &ast::AstIndexMap<String, ast::ClassDef>,
    required: &mut Vec<Implementation>,
) {
    for class in classes.values() {
        if let Some(implementation) = Implementation::requested_by(class)
            && !required.contains(&implementation)
        {
            required.push(implementation);
        }
        collect_implementations(&class.classes, required);
    }
}

fn private_package(
    implementation: Implementation,
    sources: &mut SourceMap,
) -> Result<ast::ClassDef> {
    // Include only self-contained closures. FFT grid helpers, for example,
    // refer to the public Rumoca and Modelica packages.
    let (name, files): (&str, &[&str]) = match implementation {
        Implementation::Fft => (
            "FFT",
            &[
                "package",
                "amplitudesAndPhases",
                "realForward",
                "twiddles",
                "transform",
                "mixedRadix",
                "factors",
                "powerOfTwo",
            ],
        ),
        Implementation::StringHash => ("MathUtilities", &["package", "hashAP"]),
        Implementation::GlobalSeed => ("MathUtilities", &["package", "seedFromHost"]),
    };
    let embedded = EMBEDDED_PACKAGES
        .iter()
        .find(|package| package.name == name)
        .with_context(|| format!("missing embedded {name} package"))?;
    let mut members = ast::AstIndexMap::default();
    for file in files {
        let path = format!("Rumoca/{name}/{file}.mo");
        let (_, source) = embedded
            .files
            .iter()
            .find(|(name, _)| *name == path)
            .with_context(|| format!("missing embedded {path}"))?;
        let uri = format!("embedded:/{path}");
        sources.add(&uri, source);
        members.extend(crate::parse::parse_source_to_ast(source, &uri)?.classes);
    }
    if implementation == Implementation::StringHash {
        let uri = "embedded:/external_modelica/strings.mo";
        let source = include_str!("external_modelica/strings.mo");
        sources.add(uri, source);
        members.extend(crate::parse::parse_source_to_ast(source, uri)?.classes);
    }
    let mut package = members
        .shift_remove(name)
        .with_context(|| format!("missing {name} declaration"))?;
    package.name.text = implementation.private_package().into();
    package.encapsulated = true;
    package.classes = members;
    Ok(package)
}
