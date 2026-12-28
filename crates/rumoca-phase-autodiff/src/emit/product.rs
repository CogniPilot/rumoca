//! Portable products. A reverse product evaluates the directional function on unit inputs
//! and contract immediately. The source size is independent of the extents.

use super::{Generated, tangent_name, wrapper_arguments, wrapper_head};
use crate::model::{Dimension, FunctionModel, Port};
use crate::refusal::{Refusable, Refusal, Rule, Site};
use crate::sites::Surface;

pub(crate) fn wrapper(
    model: &FunctionModel,
    input: &Port,
    output: &Port,
    at: &Site,
    provenance: &str,
    form: Surface,
) -> Refusable<Generated> {
    let mode = if form == Surface::Jvp { "jvp" } else { "vjp" };
    let name = format!("{}_{mode}_{}", model.name, input.name);
    let indices = (1..=input.rank())
        .map(|axis| format!("index_ad{axis}"))
        .collect::<Vec<_>>();
    check_names(model, &indices, at)?;
    if output
        .dims
        .iter()
        .any(|dim| matches!(dim, Dimension::Deferred))
    {
        return Err(Refusal::new(
            Rule::Signature,
            at.clone(),
            "a derivative product requires a stated output shape",
        ));
    }
    let mut lines = wrapper_head(model, &name, provenance);
    if form == Surface::Jvp {
        let args = wrapper_arguments(model, input, "seed_ad").join(", ");
        lines.push(format!("  input Real seed_ad{};", input_extents(input)));
        lines.push(format!(
            "  output Real product_ad{};",
            output.dimension_text()
        ));
        lines.push("algorithm".into());
        lines.push(format!(
            "  product_ad := {}({args});",
            tangent_name(&model.name)
        ));
    } else {
        reverse_product(&mut lines, model, input, output, &indices);
    }
    lines.push(format!("end {name};"));
    Ok(Generated {
        name,
        text: lines.join("\n"),
        requested: vec![model.name.clone()],
    })
}

fn input_extents(input: &Port) -> String {
    if input.rank() == 0 {
        String::new()
    } else {
        format!("[{}]", axes(input).join(", "))
    }
}

fn axes(input: &Port) -> Vec<String> {
    (1..=input.rank())
        .map(|axis| format!("size({}, {axis})", input.name))
        .collect()
}

fn reverse_product(
    lines: &mut Vec<String>,
    model: &FunctionModel,
    input: &Port,
    output: &Port,
    indices: &[String],
) {
    lines.push(format!("  input Real seed_ad{};", output.dimension_text()));
    let direction = if indices.is_empty() {
        "1.0"
    } else {
        "direction_ad"
    };
    let args = wrapper_arguments(model, input, direction);
    let tangent = format!("{}({})", tangent_name(&model.name), args.join(", "));
    let contraction = if output.rank() == 0 {
        format!("seed_ad * {tangent}")
    } else {
        format!("sum(seed_ad .* {tangent})")
    };
    if indices.is_empty() {
        lines.push("  output Real product_ad;".into());
        lines.push("algorithm".into());
        lines.push(format!("  product_ad := {contraction};"));
    } else {
        array_product(lines, input, indices, &contraction);
    }
}

fn check_names(model: &FunctionModel, indices: &[String], at: &Site) -> Refusable<()> {
    for name in ["seed_ad", "product_ad", "direction_ad"]
        .into_iter()
        .chain(indices.iter().map(String::as_str))
    {
        if model.port(name).is_some() {
            return Err(Refusal::new(
                Rule::NameCollision,
                at.clone(),
                format!("`{}` declares `{name}`", model.name),
            ));
        }
    }
    Ok(())
}

fn array_product(lines: &mut Vec<String>, input: &Port, indices: &[String], contraction: &str) {
    let axes = axes(input);
    let dims = axes.join(", ");
    let selector = indices.join(", ");
    lines.push(format!("  output Real product_ad[{dims}];"));
    lines.push("protected".into());
    lines.push(format!("  Real direction_ad[{dims}];"));
    lines.push("algorithm".into());
    lines.push(format!("  direction_ad := zeros({dims});"));
    let mut pad = "  ".to_owned();
    for (index, extent) in indices.iter().zip(&axes) {
        lines.push(format!("{pad}for {index} in 1:{extent} loop"));
        pad.push_str("  ");
    }
    lines.push(format!("{pad}direction_ad[{selector}] := 1.0;"));
    lines.push(format!("{pad}product_ad[{selector}] := {contraction};"));
    lines.push(format!("{pad}direction_ad[{selector}] := 0.0;"));
    for _ in indices {
        pad.truncate(pad.len() - 2);
        lines.push(format!("{pad}end for;"));
    }
}
