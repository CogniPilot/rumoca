//! Project the metadata readers in Rumoca.IO.GLB onto native JSON tokens.
//! Modelica returns one-based references. The host keeps glTF's zero-based
//! convention and checks them against the same referenced tables.
use crate::{Host, Outputs};
use anyhow::{Context, Result, bail, ensure};
use rumoca_compile::parsing::{
    ClassDef, Expression, TerminalType, ast::Statement, parse_source_to_ast,
};
use std::fmt::Write;

const GLB: &str = "modelica/Rumoca/IO/GLB.mo";
const TARGET: &str = "crates/rumoca-lab/src/scene/assets/generated/glb.rs";

fn literal(value: &Expression) -> Result<&str> {
    let Expression::Terminal { token, .. } = value else {
        bail!("expected GLB metadata literal");
    };
    Ok(token.text.trim_matches('"'))
}

fn call(value: &Expression) -> Result<(String, &[Expression])> {
    let Expression::FunctionCall { comp, args, .. } = value else {
        bail!("expected metadata reader call");
    };
    Ok((comp.to_string(), args))
}

fn array(value: &Expression) -> Result<&[Expression]> {
    let Expression::Array { elements, .. } = value else {
        bail!("expected literal GLB table");
    };
    Ok(elements)
}

fn member(value: &Expression) -> Result<&str> {
    let (name, args) = call(value)?;
    ensure!(
        name == "J.member" && args.len() == 3,
        "expected JSON member access"
    );
    literal(&args[2])
}

fn extraction(value: &Expression) -> Result<(&str, String)> {
    if let Expression::Binary {
        op: rumoca_core::OpBinary::Neq,
        lhs,
        rhs,
        ..
    } = value
    {
        ensure!(literal(rhs)? == "0", "expected member presence test");
        return Ok((member(lhs)?, "Present".to_owned()));
    }
    let (reader, args) = call(value)?;
    let rule = match (reader.as_str(), args) {
        ("J.member", _) => (member(value)?, "Member".to_owned()),
        ("refField" | "refArray", [_, _, key, target]) => {
            let kind = if reader == "refField" { "Ref" } else { "Refs" };
            (literal(key)?, format!("{kind}({:?})", literal(target)?))
        }
        ("vecField", [_, _, key, defaults]) => {
            let coordinates = array(defaults)?
                .iter()
                .map(|v| Ok(literal(v)?.parse::<f64>()?))
                .collect::<Result<Vec<_>>>()?;
            (literal(key)?, format!("Vector(&{coordinates:?})"))
        }
        ("J.natural", [_, field, Expression::ComponentReference(fallback)]) => {
            let part = fallback.parts.last().context("missing fallback field")?;
            let key = &part.ident.text;
            (member(field)?, format!("Inherit({key:?})"))
        }
        (_, [_, field, default]) => {
            let text = literal(default)?;
            let kind = match reader.as_str() {
                "J.natural" => format!("Natural({})", text.parse::<u32>()?),
                "J.realValue" => format!("Real({:?})", text.parse::<f64>()?),
                "J.booleanValue" => format!("Bool({})", text.parse::<bool>()?),
                "J.stringValue" => format!("Text({text:?})"),
                _ => bail!("unsupported GLB reader {reader}"),
            };
            (member(field)?, kind)
        }
        _ => bail!("unsupported GLB reader {reader}"),
    };
    Ok(rule)
}

fn member_path(mut path: &str) -> Result<Vec<&str>> {
    let mut members = Vec::new();
    while let Some((key, rest)) = rumoca_core::split_first_top_level(path) {
        ensure!(!key.is_empty(), "missing GLB member name");
        members.push(key);
        path = rest;
    }
    ensure!(!path.is_empty(), "missing GLB member name");
    members.push(path);
    Ok(members)
}

fn metadata(source: &mut String, name: &str, reader: &ClassDef) -> Result<()> {
    writeln!(source, "const {}: &[Field] = &[", name.to_uppercase())?;
    for statement in reader.algorithms.iter().flatten() {
        let Statement::Assignment { comp, value } = statement else {
            bail!("unsupported statement in GLB.{name}Info");
        };
        let [_, member] = comp.parts.as_slice() else {
            bail!("expected a record field");
        };
        let field = &member.ident.text;
        let (path, kind) = extraction(value).with_context(|| format!("GLB.{name}Info {field}"))?;
        let path = member_path(path)?;
        writeln!(source, "    Field({field:?}, &{path:?}, Rule::{kind}),")?;
    }
    writeln!(source, "];")?;
    Ok(())
}

fn table(source: &mut String, name: &str, value: &Expression) -> Result<()> {
    let data = array(value)?;
    let strings = matches!(
        data.first(),
        Some(Expression::Terminal {
            terminal_type: TerminalType::String,
            ..
        })
    );
    let ty = if strings { "&str" } else { "usize" };
    write!(source, "const {}: &[{ty}] = &[", name.to_uppercase())?;
    for element in data {
        if strings {
            write!(source, "{:?},", literal(element)?)?;
        } else {
            write!(source, "{},", literal(element)?.parse::<usize>()?)?;
        }
    }
    writeln!(source, "];")?;
    Ok(())
}

fn lower(model: &str) -> Result<String> {
    let ast = parse_source_to_ast(model, GLB).map_err(|e| anyhow::anyhow!("{GLB}: {e}"))?;
    let package = ast.classes.get("GLB").context("missing GLB package")?;
    let mut source = String::new();
    for (name, field) in &package.components {
        let binding = field.binding.as_ref().context("missing GLB table")?;
        table(&mut source, name, binding)?;
    }
    for (name, class) in &package.classes {
        if let Some(key) = name
            .strip_suffix("Info")
            .filter(|s| s.starts_with(char::is_lowercase))
        {
            metadata(&mut source, key, class)?;
        }
    }
    Ok(source)
}

pub(super) fn render(outputs: &Outputs) -> Result<()> {
    if outputs.includes(Host::View) {
        let model = std::fs::read_to_string(outputs.root.join(GLB))?;
        outputs.write(TARGET, lower(&model)?)?;
    }
    Ok(())
}
