//! A validated local roster sourced from the selected world's traffic component.
macro_rules! evaluator {
    ($name:ident) => {
        #[allow(dead_code, non_snake_case, unused_variables)]
        mod $name {
            include!(concat!(
                env!("OUT_DIR"),
                "/crates/rumoca-lab/src/traffic/generated/",
                stringify!($name),
                ".rs"
            ));

            pub(super) fn sample<const N: usize>(
                fields: [(&str, f64); N],
            ) -> Result<impl Fn(&str) -> f64, &'static str> {
                let mut inputs = DEFAULT_P;
                for (name, value) in fields {
                    inputs[p_slot(name).expect("formation input")] = value;
                }
                let mut values = [0.; Y_LEN];
                refresh_algebraics(0., &mut values, &inputs)
                    .map_err(|_| concat!("Invalid formation input for ", stringify!($name)))?;
                Ok(move |name: &str| values[y_slot(name).expect("formation output")])
            }
        }
    };
}

pub mod clock;
mod display;
pub mod equipment;
pub mod radio;
use crate::deck;
pub use deck::instruments::{FleetCamera::Input as FleetCamera, FleetSlot::Input as FleetSlot};
use deck::instruments::{FleetPlacement, FleetPlan, FleetSeat};
pub use display::{Director, RadioSample};
use serde::Deserialize;
use std::collections::BTreeSet;

#[derive(Default, Deserialize)]
#[serde(default)]
pub struct Traffic {
    pub id: String,
    pub entity: String,
    pub model: String,
    pub spawn: String,
    pub runway: String,
    pub controllers: Vec<Controller>,
    #[serde(rename = "match")]
    pub formation: Option<Formation>,
}

#[derive(Deserialize)]
pub struct Controller {
    pub value: String,
    #[serde(default)]
    weights: Vec<[f64; deck::POLICY_FEATURES]>,
}

#[derive(Deserialize)]
pub struct Formation {
    pub spawn: Vec<String>,
    seats: Vec<(u8, String, String)>,
}

pub struct Seat {
    pub name: String,
    pub team: u8,
    pub spawn: String,
    pub pilot: Option<super::Circuit>,
}

pub(super) fn roster_plan(
    teams: impl ExactSizeIterator<Item = u8>,
    armed: bool,
) -> FleetPlan::Output {
    FleetPlan::Input {
        count: teams.len() as f64,
        capacity: deck::helmet::CAPACITY as f64,
        groups: teams.collect::<BTreeSet<_>>().len() as f64,
        armed: armed.into(),
    }
    .project()
}

impl Traffic {
    pub fn roster(&self, world: &str, fly: bool, start: Option<&str>) -> Result<Vec<Seat>, String> {
        let plan = self
            .formation
            .as_ref()
            .ok_or("No local match for this placement")?;
        let rows = &plan.seats;
        if roster_plan(rows.iter().map(|r| r.0), false).valid <= 0. {
            return Err(deck::SIZE_HINT.into());
        }
        let start = start.or_else(|| fly.then_some(self.spawn.as_str()));
        let occupant = start.and_then(|id| rows.iter().position(|row| row.1 == id));
        let mut used = BTreeSet::new();
        let mut blue_before = 0.;
        let mut seats = Vec::with_capacity(rows.len());
        for (i, (team, _, law)) in rows.iter().enumerate() {
            let placement = FleetPlacement::Input {
                seat: i as f64,
                selected: start.is_some().into(),
                occupant: occupant.map_or(-1., |i| i as f64),
                fly: fly.into(),
            }
            .project();
            let spawn = if placement.source < 0. {
                start.ok_or("Missing selected spawn")?
            } else {
                &rows[placement.source as usize].1
            };
            let controller = self.controllers.iter().find(|c| c.value == *law);
            let member = FleetSeat::Input {
                seat: i as f64,
                team: (*team).into(),
                blueBefore: blue_before,
                handFlown: placement.manual,
                controllerKnown: controller.is_some().into(),
                spawnKnown: plan.spawn.iter().any(|point| point == spawn).into(),
                occupied: (!used.insert(spawn)).into(),
                hasOverride: 0.,
                wellFormed: 1.,
            }
            .project();
            let pilot = match (member.manual > 0., controller) {
                (true, _) => None,
                (false, None) => return Err(format!("Unknown controller {law}")),
                (false, controller) => controller,
            };
            if member.valid <= 0. || member.duplicate > 0. {
                return Err(format!("Invalid team or spawn for aircraft {}", i + 1));
            }
            blue_before = member.nextBlue;
            let name = format!(
                "{} {}",
                deck::CALLSIGNS[member.side as usize],
                member.number
            );
            seats.push(Seat {
                name,
                team: *team,
                spawn: spawn.into(),
                pilot: pilot.map(|def| self.pilot(world, def)).transpose()?,
            });
        }
        Ok(seats)
    }

    fn pilot(&self, world: &str, def: &Controller) -> Result<super::Circuit, String> {
        let mut pilot = super::Circuit::new(world, &self.runway)?;
        pilot.configure(&def.value, def.weights.as_flattened())?;
        Ok(pilot)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn occupied_preset_swaps_spawns_and_retains_the_authored_teams() {
        let mut traffic: Traffic = serde_json::from_str(
            r#"{
            "spawn":"two", "runway":"10", "controllers":[{"value":"pi"}],
            "match":{"spawn":["one","two","three"],
                     "seats":[[2,"one","pi"],[1,"two","pi"],[2,"three","pi"]]}
        }"#,
        )
        .unwrap();
        let world = "RumPakStd.Worlds.PurdueAirport.World";
        let rows = traffic.roster(world, true, None).unwrap();
        let names: Vec<_> = rows
            .iter()
            .map(|r| (r.name.as_str(), r.spawn.as_str(), r.pilot.is_none()))
            .collect();
        assert_eq!(
            names,
            [
                ("Viper 1", "two", true),
                ("Falcon 1", "one", false),
                ("Viper 2", "three", false)
            ]
        );
        let watch = traffic.roster(world, false, None).unwrap();
        assert_eq!(watch[0].spawn, "one");
        assert!(watch.iter().all(|r| r.pilot.is_some()));
        traffic.formation.as_mut().unwrap().seats[2].1 = "one".into();
        assert!(traffic.roster(world, false, None).is_err());
    }

    #[test]
    fn support_override_must_be_shared_or_cover_each_supporting_seat() {
        let indices = |overrides| {
            std::array::from_fn::<_, 4, _>(|i| {
                let row = FleetSlot {
                    seat: i as f64,
                    count: 4.,
                    overrides,
                }
                .project();
                (row.valid > 0.).then_some(row.profile as i32)
            })
        };
        assert_eq!(indices(0.), [Some(-1); 4]);
        assert_eq!(indices(1.), [Some(-1), Some(0), Some(0), Some(0)]);
        assert_eq!(indices(2.), [None; 4]);
        assert_eq!(indices(3.), [Some(-1), Some(0), Some(1), Some(2)]);
    }
}
