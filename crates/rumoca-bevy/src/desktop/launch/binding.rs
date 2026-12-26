//! Select a checked Modelica system in declaration order. Spawn tags affect sorting only.
use super::catalog::Item;
use rumoca_bevy::Result;
use serde::Deserialize;
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Debug, PartialEq)]
pub enum Binding {
    Preset {
        model: String,
        world: Option<String>,
    },
    Standalone {
        world: String,
        system: String,
    },
    Missing(Vec<String>),
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Index {
    schema: u32,
    variants: Vec<String>,
    worlds: BTreeMap<String, BTreeMap<String, Vec<String>>>,
}

impl Index {
    fn resolve(&self, world: &Item, entity: &Item) -> Option<Binding> {
        if let Some(model) = world.scenarios.get(&entity.id) {
            return Some(Binding::Preset {
                model: model.clone(),
                world: None,
            });
        }
        let services = self.worlds.get(&world.model)?;
        let mut missing: Option<&Vec<String>> = None;
        for model in &entity.adapters {
            if !self.variants.contains(model) {
                continue;
            }
            let requirements = services.get(model).map(Vec::as_slice).unwrap_or_default();
            if requirements.is_empty() {
                return Some(match &entity.session_model {
                    Some(controller) => Binding::Preset {
                        model: controller.clone(),
                        world: Some(world.model.clone()),
                    },
                    None => Binding::Standalone {
                        world: world.model.clone(),
                        system: model.clone(),
                    },
                });
            }
            if missing.is_none_or(|m| m.len() > requirements.len()) {
                missing = services.get(model);
            }
        }
        missing.cloned().map(Binding::Missing)
    }
}

pub fn load(root: &Path, worlds: &mut [Item], entities: &[Item]) -> Result<()> {
    let data = fs::read(root.join("modelica/packs/scene-index.json"))?;
    let index: Index = serde_json::from_slice(&data)?;
    if index.schema != 1 {
        return Err("Unsupported scene index version".into());
    }
    for world in worlds {
        for entity in entities {
            if let Some(binding) = index.resolve(world, entity) {
                world.bindings.insert(entity.id.clone(), binding);
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn missing_and_unchecked_are_distinct_and_an_alternate_can_run() {
        let index: Index = serde_json::from_str(
            r#"{"schema":1,"variants":["Sail","Dry"],
            "worlds":{"City":{"Sail":["water field"]},"Sea":{}}}"#,
        )
        .unwrap();
        let mut world = Item::default();
        world.model = "City".into();
        let mut item = Item::default();
        item.adapters.push("New".into());
        assert_eq!(index.resolve(&world, &item), None);
        item.adapters.push("Sail".into());
        assert_eq!(
            index.resolve(&world, &item),
            Some(Binding::Missing(vec!["water field".into()]))
        );
        item.adapters.push("Dry".into());
        for (place, system) in [("City", "Dry"), ("Sea", "Sail")] {
            world.model = place.into();
            assert_eq!(
                index.resolve(&world, &item),
                Some(Binding::Standalone {
                    world: place.into(),
                    system: system.into(),
                })
            );
        }
    }
}
