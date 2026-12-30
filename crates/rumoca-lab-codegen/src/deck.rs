//! Validate cross-record references and tokens interpolated into the deck templates.
use anyhow::{Context, Result, ensure};
use rumoca_core::{Expression, Literal};
use rumoca_ir_flat::Model;
use std::collections::{BTreeMap, BTreeSet};

type Fields<'a> = BTreeMap<&'a str, &'a Literal>;

fn identifier(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_alphabetic())
        && name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
}

fn text<'a>(fields: &Fields<'a>, name: &str) -> Result<&'a str> {
    match fields.get(name) {
        Some(Literal::String(value)) => Ok(value),
        _ => anyhow::bail!("Expected a string literal at {name}"),
    }
}

fn integer(fields: &Fields<'_>, name: &str) -> Result<i64> {
    match fields.get(name) {
        Some(Literal::Integer(value)) => Ok(*value),
        _ => anyhow::bail!("Expected an integer literal at {name}"),
    }
}

fn unique_indices(
    fields: &Fields<'_>,
    suffix: &str,
    expected: impl Iterator<Item = i64>,
) -> Result<()> {
    let mut actual = fields
        .keys()
        .filter(|k| k.ends_with(suffix))
        .map(|key| integer(fields, key))
        .collect::<Result<Vec<_>>>()?;
    actual.sort_unstable();
    ensure!(
        actual.iter().copied().eq(expected),
        "Missing or duplicate {suffix} in {actual:?}"
    );
    Ok(())
}

fn check_tokens(fields: &Fields<'_>) -> Result<()> {
    for name in fields.keys() {
        let mut path = *name;
        while let Some((prefix, rest)) = rumoca_core::split_first_top_level(path) {
            ensure!(identifier(prefix), "Invalid display field {name}");
            path = rest;
        }
        ensure!(identifier(path), "Invalid display field {name}");
        let Some((id, field)) = rumoca_core::split_last_top_level(name) else {
            continue;
        };
        let token = match field {
            "page" | "entryId" | "onPage" | "action" => true,
            "pen" | "visible" => fields.contains_key(format!("{id}.onPage").as_str()),
            "left" | "right" | "gamePage" | "returnPage" | "home" | "listPage" | "inputPage" => {
                id == "controller"
            }
            "first" | "second" => {
                fields.contains_key(format!("{id}.onPage").as_str())
                    && !text(fields, name)?.is_empty()
            }
            "target" | "alternate" if fields.contains_key(format!("{id}.position").as_str()) => {
                let action = text(fields, &format!("{id}.action"))?;
                match action {
                    "Type" if field == "target" => {
                        let digit = text(fields, name)?;
                        ensure!(
                            digit.len() == 1 && digit.is_ascii(),
                            "{name} must be one ASCII character"
                        );
                        false
                    }
                    "Entry" | "Encoder" | "Show" | "ZoomOut" | "ZoomIn" | "TrackUp"
                    | "RightNext" => field == "target",
                    "Primary" | "Pair" | "TogglePage" | "RightToggle" => true,
                    _ => false,
                }
            }
            _ => false,
        };
        if token {
            ensure!(
                identifier(text(fields, name)?),
                "Expected an identifier at {name}"
            );
        }
    }
    Ok(())
}

fn check_shortcuts(fields: &Fields<'_>) -> Result<()> {
    let mut seen = BTreeSet::new();
    for id in fields.keys().filter_map(|key| key.strip_suffix(".keyCode")) {
        let code = text(fields, &format!("{id}.keyCode"))?;
        if code.is_empty() {
            continue;
        }
        let Some(Literal::Boolean(shift)) = fields.get(format!("{id}.withShift").as_str()) else {
            anyhow::bail!("Missing shortcut modifier for {id}");
        };
        ensure!(
            identifier(code) && seen.insert((code, *shift)),
            "Invalid or duplicate cockpit shortcut {code} at {id}"
        );
    }
    Ok(())
}

fn check_lights(fields: &Fields<'_>) -> Result<()> {
    let number = |field: &str| -> Result<f64> {
        match fields.get(format!("cockpit.{field}").as_str()) {
            Some(Literal::Real(v)) => Ok(*v),
            Some(Literal::Integer(v)) => Ok(*v as f64),
            _ => anyhow::bail!("Missing cockpit light setting {field}"),
        }
    };
    for light in ["lamp", "flood"] {
        let color = text(fields, &format!("cockpit.{light}Color"))?;
        ensure!(
            color.len() == 6 && color.bytes().all(|c| c.is_ascii_hexdigit()),
            "Expected a six-digit sRGB color for {light}"
        );
        for quantity in ["Range", "Intensity"] {
            let value = number(&format!("{light}{quantity}"))?;
            ensure!(value.is_finite() && value > 0., "Invalid {light}{quantity}");
        }
    }
    let angle = number("lampAngle")?;
    ensure!(
        angle > 0.
            && angle < std::f64::consts::FRAC_PI_2
            && (0.0..=1.0).contains(&number("lampPenumbra")?),
        "Invalid cockpit lamp cone"
    );
    Ok(())
}

fn check_meshes(fields: &Fields<'_>) -> Result<()> {
    let mut meshes = BTreeSet::new();
    let mut register = |name: &str| -> Result<()> {
        let mesh = text(fields, name)?;
        ensure!(
            !mesh.is_empty() && meshes.insert(mesh),
            "Empty or repeated cockpit mesh at {name}"
        );
        Ok(())
    };
    for name in [
        "tape.supply",
        "tape.takeUp",
        "tape.indicator",
        "tape.window",
    ] {
        register(name)?;
    }
    for key in fields.keys() {
        if let Some(id) = key.strip_suffix(".transportIndex") {
            register(&format!("{id}.mesh"))?;
        }
        let Some(id) = key.strip_suffix(".displayIndex") else {
            continue;
        };
        register(&format!("{id}.mesh"))?;
        for axis in ["width", "height"] {
            ensure!(
                integer(fields, &format!("{id}.{axis}"))? > 0,
                "{id}.{axis} must be positive"
            );
        }
    }
    Ok(())
}

fn check_views(fields: &Fields<'_>) -> Result<()> {
    unique_indices(fields, ".displayIndex", 0..6)?;
    unique_indices(fields, ".transportIndex", 0..6)?;
    ensure!(
        integer(fields, "keys.tapRadius")? > 0,
        "Invalid panel tap radius"
    );
    // Seven component channels and the overall health meter.
    unique_indices(fields, ".rosterIndex", 0..=7)?;
    for axis in ["action", "feature"] {
        let count = integer(fields, &format!("training.{axis}s"))?;
        ensure!(count > 0, "Missing training {axis} labels");
        unique_indices(fields, &format!(".{axis}Index"), 1..=count)?;
    }
    let mut calls = BTreeSet::new();
    for name in fields.keys().filter(|name| name.ends_with(".eventName")) {
        let event = text(fields, name)?;
        ensure!(
            identifier(event) && calls.insert(event),
            "Invalid or duplicate radio event at {name}"
        );
    }
    check_meshes(fields)?;
    let count = integer(fields, "keys.keys")?;
    let rim = integer(fields, "controller.bezelCount")?;
    ensure!(
        rim > 0 && rim <= count / 2,
        "The two bezels must fit on the key bank"
    );
    // Both numbered bezels share one set of declarations.
    unique_indices(fields, ".position", (1..=rim).chain((2 * rim + 1)..=count))?;
    ensure!(
        integer(fields, "visor.fadeStart")? < integer(fields, "visor.fadeEnd")?,
        "Empty visor fade interval"
    );
    Ok(())
}

fn check_silhouette(binding: &Expression) -> Result<()> {
    let Expression::Array { elements, .. } = binding else {
        anyhow::bail!("Expected a matrix of chart vertices")
    };
    let valid = |row: &Expression| {
        let Expression::Array { elements, .. } = row else {
            return false;
        };
        elements.len() == 2
            && elements.iter().all(|v| {
                matches!(
                    v,
                    Expression::Literal {
                        value: Literal::Integer(0..=100),
                        ..
                    }
                )
            })
    };
    ensure!(
        elements.len() >= 3 && elements.iter().all(valid),
        "Chart silhouette requires at least three pairs of integer percentages"
    );
    Ok(())
}

pub(super) fn validate(model: &Model) -> Result<()> {
    let mut fields = Fields::new();
    for (name, var) in &model.variables {
        let name = name.as_str();
        let binding = var
            .binding
            .as_ref()
            .with_context(|| format!("Missing binding for {name}"))?;
        if name == "tracks.silhouette" {
            check_silhouette(binding)?;
            continue;
        }
        let Expression::Literal { value, .. } = binding else {
            anyhow::bail!("Expected literal panel configuration at {name}")
        };
        fields.insert(name, value);
    }
    check_tokens(&fields)?;
    check_shortcuts(&fields)?;
    check_lights(&fields)?;
    check_views(&fields)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn deck_shortcuts_are_unique_per_modifier() {
        let code = Literal::String("KeyI".into());
        let shift = Literal::Boolean(true);
        let plain = Literal::Boolean(false);
        let mut fields = Fields::from([
            ("first.keyCode", &code),
            ("second.keyCode", &code),
            ("first.withShift", &shift),
            ("second.withShift", &plain),
        ]);
        assert!(check_shortcuts(&fields).is_ok());
        fields.insert("first.withShift", &plain);
        assert!(check_shortcuts(&fields).is_err());
    }

    #[test]
    fn camera_lights_need_valid_srgb_and_a_spotlight_cone() {
        let color = Literal::String("ffe3b5".into());
        let bad = Literal::String("red".into());
        let positive = Literal::Real(0.3);
        let wide = Literal::Real(2.0);
        let mut fields = Fields::from([
            ("cockpit.lampColor", &color),
            ("cockpit.floodColor", &color),
            ("cockpit.lampRange", &positive),
            ("cockpit.floodRange", &positive),
            ("cockpit.lampIntensity", &positive),
            ("cockpit.floodIntensity", &positive),
            ("cockpit.lampAngle", &positive),
            ("cockpit.lampPenumbra", &positive),
        ]);
        assert!(check_lights(&fields).is_ok());
        fields.insert("cockpit.lampAngle", &wide);
        assert!(check_lights(&fields).is_err());
        fields.insert("cockpit.lampAngle", &positive);
        fields.insert("cockpit.floodColor", &bad);
        assert!(check_lights(&fields).is_err());
    }

    #[test]
    fn cassette_parts_and_keys_must_be_distinct_pick_targets() {
        let [supply, take_up, indicator, window, button] =
            ["Supply", "TakeUp", "Indicator", "Window", "Button"]
                .map(|s| Literal::String(s.into()));
        let index = Literal::Integer(0);
        let mut fields = Fields::from([
            ("tape.supply", &supply),
            ("tape.takeUp", &take_up),
            ("tape.indicator", &indicator),
            ("tape.window", &window),
            ("menu.transportIndex", &index),
            ("menu.mesh", &button),
        ]);
        assert!(check_meshes(&fields).is_ok());
        fields.insert("menu.mesh", &window);
        assert!(check_meshes(&fields).is_err());
        fields.remove("tape.supply");
        fields.insert("menu.mesh", &button);
        assert!(check_meshes(&fields).is_err());
    }

    #[test]
    fn deck_positions_are_complete_and_unique() {
        let i = Literal::Integer(0);
        let fields = Fields::from([("a.slot", &i), ("b.slot", &i)]);
        assert!(unique_indices(&fields, ".slot", 0..2).is_err());
        assert!(unique_indices(&fields, ".slot", 0..3).is_err());
    }

    #[test]
    fn actions_and_references_are_tokens_but_labels_are_text() {
        let label = Literal::String("Fuel (lb)".into());
        let empty = Literal::String(String::new());
        let mut fields = Fields::from([("a.caption", &label)]);
        assert!(check_tokens(&fields).is_ok());
        fields.insert("a.page", &label);
        assert!(check_tokens(&fields).is_err());
        fields.insert("a.page", &empty);
        assert!(check_tokens(&fields).is_err());
    }
}
