//! Apply the IO reader's field paths and defaults to the host's indexed JSON.
//! No reserialization or separate JSON document per mesh.
use super::{Result, layout::integer};
use serde_json::{Map, Value};
use std::collections::BTreeMap;

#[derive(Clone, Copy)]
struct Field(&'static str, &'static [&'static str], Rule);

#[derive(Clone, Copy)]
enum Rule {
    Ref(&'static str),
    Refs(&'static str),
    Natural(u32),
    Real(f64),
    Bool(bool),
    Text(&'static str),
    Vector(&'static [f64]),
    Inherit(&'static str),
    Member,
    Present,
}

include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/scene/assets/generated/glb.rs"));

const LIGHTS: &str = "extensions.KHR_lights_punctual.lights";
const TABLES: &[(&str, &[Field])] = &[
    ("scenes", SCENE),
    ("nodes", NODE),
    ("meshes", MESH),
    ("skins", SKIN),
    ("accessors", ACCESSOR),
    ("bufferViews", BUFFERVIEW),
    ("materials", MATERIAL),
    ("images", IMAGE),
    ("textures", TEXTURESOURCE),
    ("samplers", SAMPLER),
    ("lights", LIGHT),
];

type Counts = BTreeMap<&'static str, usize>;

pub(super) fn array<'a>(row: &'a Value, key: &str) -> Result<&'a [Value]> {
    match row.get(key) {
        Some(Value::Array(items)) => Ok(items),
        None => Ok(&[]),
        _ => Err(format!("Expected glTF array {key}")),
    }
}

fn lookup<'a>(row: &'a Value, path: &[&str]) -> Option<&'a Value> {
    path.iter().try_fold(row, |v, &k| v.get(k))
}

fn lookup_mut<'a>(row: &'a mut Value, path: &[&str]) -> Option<&'a mut Value> {
    path.iter().try_fold(row, |v, &k| v.get_mut(k))
}

fn valid_ref(v: &Value, table: &str, counts: &Counts) -> bool {
    integer(v).is_ok_and(|n| n < counts.get(table).copied().unwrap_or_default())
}

impl Rule {
    fn valid(self, v: &Value, counts: &Counts) -> bool {
        match self {
            Self::Ref(t) => valid_ref(v, t, counts),
            Self::Refs(t) => v
                .as_array()
                .is_some_and(|a| a.iter().all(|x| valid_ref(x, t, counts))),
            Self::Natural(_) | Self::Inherit(_) => {
                v.as_u64().is_some_and(|n| u32::try_from(n).is_ok())
            }
            Self::Real(_) => v.is_number(),
            Self::Bool(_) => v.is_boolean(),
            Self::Text(_) => v.is_string(),
            Self::Vector(d) => v
                .as_array()
                .is_some_and(|a| a.len() == d.len() && a.iter().all(Value::is_number)),
            Self::Member => v.is_object() || v.is_array(),
            Self::Present => true,
        }
    }

    fn fallback(self, row: &Value) -> Option<Value> {
        match self {
            Self::Ref(_) | Self::Member | Self::Present => None,
            Self::Refs(_) => Some(Value::Array(Vec::new())),
            Self::Natural(d) => Some(d.into()),
            Self::Real(d) => Some(d.into()),
            Self::Bool(d) => Some(d.into()),
            Self::Text(d) => Some(d.into()),
            Self::Vector(d) => Some(d.to_vec().into()),
            Self::Inherit(key) => row.get(key).cloned(),
        }
    }
}

fn insert_default(row: &mut Value, path: &[&str], rule: Rule) -> Result<()> {
    let (&key, parent) = path.split_last().ok_or("Missing glTF member")?;
    let Some(value) = rule.fallback(row) else {
        return Ok(());
    };
    let Some(target) = lookup_mut(row, parent) else {
        return Ok(());
    };
    target
        .as_object_mut()
        .ok_or_else(|| format!("Expected glTF object {}", parent.join(".")))?
        .insert(key.into(), value);
    Ok(())
}

fn read_fields(row: &mut Value, fields: &[Field], counts: &Counts) -> Result<()> {
    if !row.is_object() {
        return Err("Expected glTF object".into());
    }
    for &Field(name, path, rule) in fields {
        let value = lookup(row, path);
        if matches!(rule, Rule::Present) {
            row[name] = Value::Bool(value.is_some());
        } else if let Some(value) = value {
            if !rule.valid(value, counts) {
                return Err(format!("Invalid glTF field {}", path.join(".")));
            }
            if path.len() > 1 && matches!(rule, Rule::Ref(_) | Rule::Member) {
                row[name] = value.clone();
            }
        } else if !fields
            .iter()
            .any(|f| matches!(f.2, Rule::Present) && f.1 == path)
        {
            insert_default(row, path, rule)?;
        }
    }
    Ok(())
}

fn material(row: &mut Value, counts: &Counts) -> Result<()> {
    let object = row.as_object_mut().ok_or("Expected glTF material")?;
    object
        .entry("pbrMetallicRoughness")
        .or_insert_with(|| Value::Object(Map::new()));
    read_fields(row, MATERIAL, counts)?;
    for &Field(name, path, rule) in MATERIAL {
        if !matches!(rule, Rule::Member) || !name.ends_with("Texture") {
            continue;
        }
        if let Some(info) = lookup_mut(row, path) {
            read_fields(info, TEXTURE, counts)?;
            if info.get("index").is_none() {
                return Err(format!("Missing {} index", path.join(".")));
            }
        }
    }
    Ok(())
}

fn read_row(key: &str, row: &mut Value, fields: &[Field], counts: &Counts) -> Result<()> {
    if key == "materials" {
        return material(row, counts);
    }
    read_fields(row, fields, counts)?;
    match key {
        "meshes" => {
            let primitives = row
                .get_mut("primitives")
                .and_then(Value::as_array_mut)
                .ok_or("Missing mesh primitives")?;
            for primitive in primitives {
                read_fields(primitive, PRIMITIVE, counts)?;
            }
        }
        "textures" => {
            if let Some(webp) = row.get("webp") {
                row["source"] = webp.clone();
            }
            if row.get("source").is_none() {
                return Err("Missing glTF texture image".into());
            }
        }
        _ => (),
    }
    Ok(())
}

pub(super) fn read(root: &mut Value) -> Result<()> {
    if root["asset"]["version"] != "2.0" {
        return Err("Expected glTF 2.0 asset".into());
    }
    for ext in array(root, "extensionsRequired")? {
        if !ext
            .as_str()
            .is_some_and(|s| SUPPORTEDEXTENSIONS.contains(&s))
        {
            return Err(format!("Unsupported required glTF extension {ext}"));
        }
    }
    let mut counts = Counts::new();
    for &(key, _) in TABLES {
        if key != "lights" {
            counts.insert(key, array(root, key)?.len());
        }
    }
    counts.insert("buffers", array(root, "buffers")?.len());
    read_fields(root, CATALOG, &counts)?;
    // The catalog lifts extension members into their addressable tables.
    let lights = array(root, "lights")?.len();
    counts.insert("lights", lights);
    counts.insert(LIGHTS, lights);
    for &(key, fields) in TABLES {
        if root.get(key).is_none() {
            root[key] = Value::Array(Vec::new());
        }
        let rows = root[key].as_array_mut().unwrap();
        for (i, row) in rows.iter_mut().enumerate() {
            read_row(key, row, fields, &counts).map_err(|e| format!("{key}[{i}]: {e}"))?;
        }
    }
    Ok(())
}

pub(super) fn format(accessor: &Value) -> Result<(usize, usize, usize)> {
    let component = integer(&accessor["componentType"])?;
    let kind = accessor["type"]
        .as_str()
        .ok_or("Invalid glTF accessor type")?;
    let width = COMPONENTTYPES
        .iter()
        .position(|&c| c == component)
        .ok_or("Unsupported glTF component")?;
    let size = ACCESSORTYPES
        .iter()
        .position(|&s| s == kind)
        .ok_or("Unsupported glTF accessor shape")?;
    Ok((component, COMPONENTBYTES[width], ACCESSORSIZES[size]))
}
