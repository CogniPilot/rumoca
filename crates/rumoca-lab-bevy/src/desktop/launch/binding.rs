//! Select a checked Modelica system in declaration order. Spawn tags affect sorting only.
use super::catalog::Item;
use rumoca_lab_bevy::Result;
use serde::Deserialize;
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Physics {
    pub(super) rk4_step: Option<f64>,
    pub(super) parameters: BTreeMap<String, super::fidelity::Parameter>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Binding {
    Preset {
        model: String,
        world: Option<String>,
        physics: Physics,
    },
    Standalone {
        world: String,
        system: String,
        physics: Physics,
    },
    Missing(Vec<String>),
}

impl Binding {
    pub(super) fn has_controls(&self, item: &Item) -> bool {
        matches!(self, Self::Preset { .. }) && item.panel.is_some()
    }

    pub(super) fn physics(&self) -> Option<&Physics> {
        match self {
            Self::Preset { physics, .. } | Self::Standalone { physics, .. } => Some(physics),
            Self::Missing(_) => None,
        }
    }

    pub(super) fn rk4_step(&self) -> Option<f64> {
        self.physics()?.rk4_step
    }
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
        let physics = Physics {
            rk4_step: entity.session_rk4_step,
            ..Physics::default()
        };
        if let Some(model) = world.scenarios.get(&entity.id) {
            return Some(Binding::Preset {
                model: model.clone(),
                world: None,
                physics,
            });
        }
        let services = self.worlds.get(&world.model)?;
        let mut missing: Option<&Vec<String>> = None;
        for model in &entity.adapters {
            if !self.variants.contains(model) {
                continue;
            }
            let requirements = services.get(model).map(Vec::as_slice).unwrap_or_default();
            let choice = rumoca_lab::placement::VariantChoice {
                missing: requirements.len() as f64,
                previous: missing.map_or(-1., |m| m.len() as f64),
            }
            .project();
            if choice.connected > 0. {
                return Some(match &entity.session_model {
                    Some(controller) if entity.adapters.first() == Some(model) => Binding::Preset {
                        model: controller.clone(),
                        world: Some(world.model.clone()),
                        physics,
                    },
                    _ => Binding::Standalone {
                        world: world.model.clone(),
                        system: model.clone(),
                        physics: if entity.adapters.first() == Some(model) {
                            physics
                        } else {
                            Physics::default()
                        },
                    },
                });
            }
            if choice.selectVariant > 0. {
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
        item.adapters.remove(0);
        for (place, system) in [("City", "Dry"), ("Sea", "Sail")] {
            world.model = place.into();
            assert_eq!(
                index.resolve(&world, &item),
                Some(Binding::Standalone {
                    world: place.into(),
                    system: system.into(),
                    physics: Physics::default(),
                })
            );
        }
        item.session_model = Some("Cruise".into());
        assert_eq!(
            index.resolve(&world, &item),
            Some(Binding::Preset {
                model: "Cruise".into(),
                world: Some("Sea".into()),
                physics: Physics::default(),
            })
        );
        world.model = "City".into();
        assert_eq!(
            index.resolve(&world, &item),
            Some(Binding::Standalone {
                world: "City".into(),
                system: "Dry".into(),
                physics: Physics::default(),
            })
        );
    }
}
