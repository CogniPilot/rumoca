//! A placement can offer more than one implementation of the same controls and rig.
use super::{
    Catalog, Picker,
    binding::{Binding, Physics},
    catalog::{Item, Point},
};
use rumoca_lab::actions::{FIDELITY_ORDER, Id, Relaunch};
use rumoca_lab_bevy::Result;
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Label {
    pub id: String,
    pub label: String,
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub detail: String,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Fidelity {
    id: String,
    label: String,
    #[serde(default)]
    detail: String,
    scenario: Option<String>,
    #[serde(default)]
    parameters: BTreeMap<String, Parameter>,
    rk4_step: Option<f64>,
    #[serde(default)]
    spawns: Vec<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq)]
#[serde(untagged)]
pub(super) enum Parameter {
    Flag(bool),
    Number(f64),
    Component(BTreeMap<String, Parameter>),
}

impl std::fmt::Display for Parameter {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Flag(x) => write!(f, "={x}"),
            Self::Number(x) => write!(f, "={x}"),
            Self::Component(fields) => {
                f.write_str("(")?;
                for (index, (name, value)) in fields.iter().enumerate() {
                    if index > 0 {
                        f.write_str(",")?;
                    }
                    write!(f, "{name}{value}")?;
                }
                f.write_str(")")
            }
        }
    }
}

pub(super) fn valid_parameter(name: &str, value: &Parameter) -> bool {
    !matches!(
        name,
        "positionENU" | "heading" | "spawn" | "Environment" | "PlatformType"
    ) && !name.contains('.')
        && rumoca_core::is_plain_class_path(name)
        && match value {
            Parameter::Flag(_) => true,
            Parameter::Number(x) => x.is_finite(),
            Parameter::Component(fields) => {
                !fields.is_empty()
                    && fields
                        .iter()
                        .all(|(key, child)| valid_parameter(key, child))
            }
        }
}

impl Fidelity {
    pub(super) fn id(&self) -> &str {
        &self.id
    }

    pub fn label(&self) -> Label {
        Label {
            id: self.id.clone(),
            label: self.label.clone(),
            detail: self.detail.clone(),
        }
    }

    pub fn binding(&self, base: &Binding) -> Binding {
        let physics = Physics {
            rk4_step: if self.scenario.is_some() {
                self.rk4_step
            } else {
                self.rk4_step.or(base.rk4_step())
            },
            parameters: self.parameters.clone(),
        };
        if let Some(model) = &self.scenario {
            return Binding::Preset {
                model: model.clone(),
                world: None,
                physics,
            };
        }
        match base {
            Binding::Preset { model, world, .. } => Binding::Preset {
                model: model.clone(),
                world: world.clone(),
                physics,
            },
            Binding::Standalone { world, system, .. } => Binding::Standalone {
                world: world.clone(),
                system: system.clone(),
                physics,
            },
            Binding::Missing(_) => base.clone(),
        }
    }

    fn valid(&self) -> bool {
        self.id.starts_with(|ch: char| ch.is_ascii_lowercase())
            && self
                .id
                .bytes()
                .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'-')
            && self.id != Id::Fidelity.widget().initial_value
            && !self.label.trim().is_empty()
            && self.parameters.iter().all(|(k, v)| valid_parameter(k, v))
            && self.rk4_step.is_none_or(|s| s.is_finite() && s > 0.)
    }
}

impl Item {
    pub fn qualify_fidelities(&mut self, base: &str, path: &Path) -> Result<()> {
        let mut inherited = BTreeSet::new();
        for choice in &self.session_fidelities {
            if !choice.valid()
                || choice.scenario.is_some()
                || !choice.spawns.is_empty()
                || !inherited.insert(&choice.id)
                || (choice.parameters.is_empty()
                    && (choice.rk4_step.is_none() || choice.rk4_step == self.session_rk4_step))
            {
                return Err(format!("Invalid session fidelity {} in {base}", choice.id).into());
            }
        }
        for (entity, choices) in &mut self.fidelities {
            let mut ids = BTreeSet::new();
            for choice in choices {
                let valid_spawns = !choice.spawns.is_empty()
                    && choice
                        .spawns
                        .iter()
                        .all(|id| self.spawn_points.iter().any(|point| &point.id == id));
                if !choice.valid()
                    || !valid_spawns
                    || !ids.insert(&choice.id)
                    || !choice.scenario.as_ref().is_some_and(|model| {
                        !model.contains('.')
                            && rumoca_core::is_plain_class_path(model)
                            && path.join(format!("{model}.mo")).is_file()
                    })
                {
                    return Err(format!(
                        "Invalid model fidelity {} for {entity} in {base}",
                        choice.id
                    )
                    .into());
                }
                if let Some(model) = &mut choice.scenario {
                    *model = format!("{base}.{model}");
                }
            }
        }
        Ok(())
    }

    pub fn alternatives<'a>(
        &'a self,
        entity: &'a Item,
        point: &'a Point,
    ) -> impl Iterator<Item = &'a Fidelity> + use<'a> {
        let local = self
            .fidelities
            .get(&entity.id)
            .into_iter()
            .flatten()
            .filter(move |f| f.spawns.contains(&point.id));
        let primary = match self.bindings.get(&entity.id) {
            Some(Binding::Standalone { system, .. }) => entity.adapters.first() == Some(system),
            Some(Binding::Missing(_)) => false,
            _ => true,
        };
        let scoped = local.clone();
        local.chain(
            entity
                .session_fidelities
                .iter()
                .filter(move |choice| primary && !scoped.clone().any(|f| f.id == choice.id)),
        )
    }
}

impl Picker {
    pub(super) fn fidelities<'a>(
        &self,
        catalog: &'a Catalog,
    ) -> impl Iterator<Item = &'a Fidelity> + use<'a> {
        let world = &catalog.worlds[self.world];
        let mut tiers: Vec<_> = world
            .alternatives(
                &catalog.entities[self.entity],
                &world.spawn_points[self.point],
            )
            .collect();
        tiers.sort_unstable_by_key(|tier| {
            let rank = FIDELITY_ORDER
                .iter()
                .position(|id| *id == tier.id)
                .unwrap_or(FIDELITY_ORDER.len());
            (rank, tier.label.as_str(), tier.id())
        });
        tiers.into_iter()
    }

    pub(super) fn selected_fidelity<'a>(&self, catalog: &'a Catalog) -> Option<&'a Fidelity> {
        self.fidelities(catalog).nth(self.fidelity.checked_sub(1)?)
    }

    pub(super) fn select_fidelity(&mut self, id: &str, catalog: &Catalog) -> Result<()> {
        self.fidelity = if id == Id::Fidelity.widget().initial_value {
            0
        } else {
            self.fidelities(catalog)
                .position(|f| f.id == id)
                .map(|index| index + 1)
                .ok_or_else(|| {
                    let world = &catalog.worlds[self.world];
                    let entity = &catalog.entities[self.entity].id;
                    let spawn = &world.spawn_points[self.point].id;
                    format!("Unknown fidelity {id} for {entity} at {}/{spawn}", world.id)
                })?
        };
        Ok(())
    }

    pub(super) fn leave_match(&mut self) {
        self.formation = None;
        self.npc_fidelity.clear();
        self.unarmed = false;
    }

    pub(super) fn relocate(&mut self, point: usize, catalog: &Catalog) {
        let previous = self.selected_fidelity(catalog).map(Fidelity::id);
        self.point = point;
        self.explicit_point = true;
        let spawn = &catalog.worlds[self.world].spawn_points[point].id;
        let seat = self
            .contest(catalog)
            .and_then(|pilot| pilot.formation.as_ref())
            .is_some_and(|plan| plan.spawn.contains(spawn));
        let plan = Relaunch::at_spawn(
            self.formation.is_some(),
            seat,
            previous,
            self.fidelities(catalog).map(Fidelity::id),
        );
        self.fidelity = plan.fidelity;
        if !plan.formation {
            self.leave_match();
        }
        self.overlay.section = None;
        self.overlay.reset += 1;
        self.overlay.reset_view();
    }

    pub(super) fn cycle_fidelity(&mut self, catalog: &Catalog) {
        if self.fleet.is_none() {
            self.fidelity = (self.fidelity + 1) % (1 + self.fidelities(catalog).count());
            self.overlay.part = None;
            self.overlay.page = 0;
        }
    }
}

#[cfg(test)]
mod tests;
