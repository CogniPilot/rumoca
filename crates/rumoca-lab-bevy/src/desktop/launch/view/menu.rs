//! Resolve the authored camera slots once per selection, independently of rendering.
use super::super::catalog::{Camera, Item};
use super::{Catalog, Picker, selection};
use rumoca_lab::{actions::LEGEND, placement::CameraMenu};

#[derive(Clone, Copy, Default, Debug, PartialEq)]
pub(in super::super) enum Mount {
    #[default]
    Follow,
    Onboard(Option<usize>),
    Walking,
    Overview,
    Pair,
    Observer(usize),
}

#[derive(Clone, Copy)]
pub(in super::super) struct Choice {
    pub mount: Mount,
    pub count: usize,
}

impl Choice {
    fn resolve(entity: &Item, world: &Item, formation: bool, slot: usize) -> Self {
        let seats = entity
            .cameras
            .iter()
            .enumerate()
            .filter(|(_, c)| entity.camera_access(Some(c)).project().seat > 0.);
        let observers = world
            .cameras
            .iter()
            .enumerate()
            .filter(|(_, c)| entity.camera_access(Some(c)).project().observer > 0.);
        let row = CameraMenu {
            seats: seats.clone().count() as f64,
            observers: observers.clone().count() as f64,
            formation: formation.into(),
            slot: slot as f64,
        }
        .project();
        let mount = if row.onboard > 0. && entity.id == "none" {
            Mount::Walking
        } else if row.onboard > 0. {
            Mount::Onboard(seats.map(|(index, _)| index).nth(row.seatIndex as usize))
        } else if row.overview > 0. {
            Mount::Overview
        } else if row.sharedView > 0. {
            Mount::Pair
        } else if row.observerIndex >= 0. {
            Mount::Observer(
                observers
                    .map(|(index, _)| index)
                    .nth(row.observerIndex as usize)
                    .expect("world camera slot"),
            )
        } else {
            Mount::Follow
        };
        Self {
            mount,
            count: row.count as usize,
        }
    }
}

impl Mount {
    pub fn onboard(self) -> bool {
        matches!(self, Self::Walking | Self::Onboard(_))
    }

    pub fn fixed(self) -> bool {
        matches!(self, Self::Onboard(_) | Self::Observer(_))
    }

    pub fn camera<'a>(self, picker: &Picker, c: &'a Catalog) -> Option<&'a Camera> {
        match self {
            Self::Onboard(Some(i)) => c.entities.get(picker.entity)?.cameras.get(i),
            Self::Observer(i) => c.worlds.get(picker.world)?.cameras.get(i),
            _ => None,
        }
    }

    pub fn label<'a>(self, picker: &Picker, c: &'a Catalog) -> &'a str {
        if let Some(camera) = self.camera(picker, c) {
            return &camera.view.label;
        }
        let [follow, onboard, overview] = LEGEND.cameras;
        match self {
            Self::Onboard(_) | Self::Walking => onboard,
            Self::Overview => overview,
            Self::Pair => LEGEND.duel_camera,
            _ => follow,
        }
    }
}

impl Picker {
    pub(in super::super) fn camera_choice(&self, c: &Catalog) -> Choice {
        Choice::resolve(
            &c.entities[self.entity],
            &c.worlds[self.world],
            self.formation.is_some(),
            self.overlay.view,
        )
    }

    pub(in super::super) fn cycle_camera(&mut self, c: &Catalog, direction: f64) {
        if self.entity >= c.entities.len() || self.world >= c.worlds.len() {
            return;
        }
        let count = self.camera_choice(c).count;
        self.overlay.view = selection::project(
            count as f64,
            self.overlay.view as f64,
            direction,
            -1.,
            0.,
            -1.,
        )
        .selected as usize;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bevy::prelude::{Quat, Transform, Vec3};

    fn item(key: &str) -> Item {
        let pack = std::path::Path::new(super::super::super::options::WORKSPACE)
            .join("modelica/packs/RumPakStd")
            .join(key);
        let mut item: Item =
            serde_json::from_slice(&std::fs::read(pack.join("model.json")).unwrap()).unwrap();
        item.id = pack.file_name().unwrap().to_string_lossy().into_owned();
        item
    }

    #[test]
    fn flight_menu_preserves_observers_across_impacts_and_skips_them_for_an_empty_world() {
        let aircraft = item("Entities/F16");
        let world = item("Worlds/PurdueAirport");
        let solo = |slot| Choice::resolve(&aircraft, &world, false, slot);
        let flight = |slot| Choice::resolve(&aircraft, &world, true, slot);
        assert_eq!(solo(0).count, 5);
        assert_eq!(flight(0).count, 6);
        assert_eq!(solo(3).mount, flight(4).mount);
        assert_eq!(flight(3).mount, Mount::Pair);
        let Mount::Onboard(Some(i)) = flight(1).mount else {
            panic!("missing cockpit")
        };
        assert_eq!(aircraft.cameras[i].view.id, "cockpit");
        let count = flight(0).count;
        let last = selection::project(count as f64, 0., -1., -1., 0., -1.).selected as usize;
        assert_eq!(last, 5);
        let mut prior = None;
        assert_eq!(
            super::super::impact_camera(last, &mut prior, true, count),
            Some(0)
        );
        assert_eq!(
            super::super::impact_camera(0, &mut prior, false, count),
            Some(last)
        );
        let mut none = Item::default();
        none.id = "none".into();
        assert_eq!(Choice::resolve(&none, &world, false, 0).count, 3);
        assert_eq!(
            Choice::resolve(&none, &world, false, 1).mount,
            Mount::Walking
        );
        assert_eq!(
            Choice::resolve(&item("Entities/Hobie16"), &Item::default(), false, 1).mount,
            Mount::Onboard(None)
        );
    }

    #[test]
    fn purdue_tower_tracks_from_a_fixed_enu_point_and_balcony_keeps_its_bearing() {
        let world = item("Worlds/PurdueAirport");
        let at = |id: &str| world.cameras.iter().find(|c| c.view.id == id).unwrap();
        let tower = at("tower");
        let balcony = at("balcony");
        let near = Transform::from_xyz(370., 0., -250.);
        let far = Transform::from_xyz(2800., 100., 300.).with_rotation(Quat::from_rotation_y(1.2));
        let eye = tower.pose(far, 0., 0.);
        assert!(eye.translation.distance(Vec3::new(398.88, 18.25, -259.08)) < 0.001);
        assert_eq!(eye.translation, tower.pose(near, 0., 0.).translation);
        assert!(
            eye.forward()
                .dot((far.translation - eye.translation).normalize())
                > 0.9999
        );
        assert_eq!(balcony.pose(near, 0., 0.), balcony.pose(far, 0., 0.));
        assert_eq!(tower.near, Some(0.18));
        let panned = balcony.pose(far, 0.3, 0.1);
        assert_eq!(panned.translation, eye.translation);
        assert_ne!(panned.rotation, eye.rotation);
        let mut look = super::super::Look {
            view: Mount::Observer(0),
            zoom: 0.5,
            ..Default::default()
        };
        assert!(look.field(56., 1.6) < 30.);
        look.view = Mount::Follow;
        assert_eq!(look.field(56., 1.6), 56.);
        assert_eq!(tower.field(1., eye.translation, Some(&near)), 46.);
        assert!(tower.field(1., eye.translation, Some(&far)) < 2.);
        assert_eq!(balcony.field(1., eye.translation, Some(&far)), 56.);
    }
}
