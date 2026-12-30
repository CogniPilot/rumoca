//! Resolve every seat against the same placement catalog used for solo play.
use super::{Catalog, Picker, binding::Binding, catalog::Point};
use rumoca_lab::traffic::formation::{FleetCamera, FleetSlot, Seat, Traffic};

#[derive(Clone, Copy, Debug, clap::ValueEnum, Eq, PartialEq)]
pub(super) enum Mode {
    Fly,
    Watch,
}

pub(super) struct Flight<'a> {
    pub seat: Seat,
    pub point: &'a Point,
    pub binding: Binding,
    pub fidelity: Option<&'a super::fidelity::Fidelity>,
}

impl Picker {
    pub(super) fn contest<'a>(&self, c: &'a Catalog) -> Option<&'a Traffic> {
        let entity = &c.entities[self.entity];
        let world = &c.worlds[self.world];
        world.traffic.iter().find(|def| {
            self.fleet.is_none()
                && def.formation.is_some()
                && def.entity == entity.id
                && entity.model.ends_with(&format!(".{}", def.model))
                && matches!(world.bindings.get(&entity.id), Some(Binding::Preset { .. }))
        })
    }

    pub(super) fn choose_match(
        &mut self,
        c: &Catalog,
        mode: Mode,
        at: Option<&str>,
    ) -> Result<(), String> {
        let def = self
            .contest(c)
            .ok_or("This placement does not offer a local match")?;
        let seats = def.roster(&c.worlds[self.world].model, mode == Mode::Fly, at)?;
        let first = &seats[0].spawn;
        self.point = c.worlds[self.world]
            .spawn_points
            .iter()
            .position(|p| p.id == *first)
            .ok_or_else(|| format!("Unknown spawn {first}"))?;
        self.formation = Some(mode);
        self.overlay.view = FleetCamera {
            manual: (mode == Mode::Fly).into(),
            armed: (!self.unarmed).into(),
            cockpit: 1.,
            wide: 0.,
        }
        .project()
        .view as usize;
        self.overlay.camera_reset = self.overlay.camera_reset.wrapping_add(1);
        self.screen = super::Screen::Running;
        Ok(())
    }

    pub(super) fn lineup<'a>(&self, c: &'a Catalog) -> Result<Vec<Flight<'a>>, String> {
        let entity = &c.entities[self.entity];
        let world = &c.worlds[self.world];
        let def = self
            .contest(c)
            .ok_or("This placement does not offer a local match")?;
        let base = &world.bindings[&entity.id];
        let spawn = &world.spawn_points[self.point].id;
        let seats = def.roster(&world.model, self.formation == Some(Mode::Fly), Some(spawn))?;
        let count = seats.len() as f64;
        let overrides = self.npc_fidelity.len() as f64;
        let selected = self.selected_fidelity(c).map_or("full", |f| f.id());
        seats
            .into_iter()
            .enumerate()
            .map(|(i, seat)| {
                let point = world
                    .spawn_points
                    .iter()
                    .find(|p| p.id == seat.spawn)
                    .ok_or_else(|| format!("Unknown spawn {}", seat.spawn))?;
                let slot = FleetSlot {
                    seat: i as f64,
                    count,
                    overrides,
                }
                .project();
                if slot.valid <= 0. {
                    return Err("Choose one NPC fidelity or one per supporting pilot".into());
                }
                let id = if slot.profile < 0. {
                    selected
                } else {
                    self.npc_fidelity[slot.profile as usize].as_str()
                };
                let fidelity = if id == "full" {
                    None
                } else {
                    Some(
                        world
                            .alternatives(entity, point)
                            .find(|f| f.id() == id)
                            .ok_or_else(|| format!("Unknown {id} fidelity at {}", seat.spawn))?,
                    )
                };
                Ok(Flight {
                    seat,
                    point,
                    binding: fidelity.map_or_else(|| base.clone(), |f| f.binding(base)),
                    fidelity,
                })
            })
            .collect()
    }
}
