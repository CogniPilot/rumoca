//! The fast path sends a compact flight record each tick. A rendered snapshot
//! (including every transient effect) is only materialized for presentation.
use super::{Aircraft, Arena, Point};
use serde::Serialize;

const KINEMATICS: usize = 7;
const SWITCHES: usize = 6;
const STORES: usize = 6 * 8;
const ROW: usize = KINEMATICS + SWITCHES + STORES;

fn aircraft(row: &[f64; ROW]) -> Result<Aircraft, String> {
    let (&[east, north, up, heading, pitch, bank, height], rest) =
        row.split_first_chunk::<KINEMATICS>().expect("flight row");
    let (&flags, mounts) = rest.split_first_chunk::<SWITCHES>().expect("flight flags");
    if flags.iter().any(|&x| x != 0. && x != 1.) {
        return Err("Invalid aircraft switch".into());
    }
    let [crashed, manual, missile, cannon, flare, chaff] = flags.map(|x| x != 0.);
    Ok(Aircraft {
        position: [east, north, up],
        heading,
        pitch,
        bank,
        height,
        crashed,
        manual,
        missile,
        cannon,
        flare,
        chaff,
        carried: std::array::from_fn(|i| std::array::from_fn(|j| mounts[8 * i + j])),
    })
}

#[derive(Serialize)]
pub(super) struct Status {
    elapsed: f64,
    winner: Option<u8>,
    pilots: Vec<Feedback>,
}

#[derive(Serialize)]
struct Feedback {
    health: u8,
    components: [u8; 7],
    reference: Point,
    rack: u8,
    missiles: u8,
    flash: f64,
    defense: Inventory,
}

#[derive(Serialize)]
struct Inventory {
    chaff: u8,
    flares: u8,
}

impl Arena {
    pub(super) fn commit(&mut self, dt: f64, values: &[f64]) -> Result<Status, String> {
        if values.len() != ROW * self.pilots.len() {
            return Err("Expected one flight record per pilot".into());
        }
        let (rows, _) = values.as_chunks::<ROW>();
        let flight = rows.iter().map(aircraft).collect::<Result<Vec<_>, _>>()?;
        self.advance(dt, &flight)?;
        Ok(Status {
            elapsed: self.elapsed,
            winner: self.winner,
            pilots: self
                .pilots
                .iter()
                .map(|p| Feedback {
                    health: p.health,
                    components: p.components,
                    reference: p.reference,
                    rack: p.rack,
                    missiles: p.missiles,
                    flash: p.flash,
                    defense: Inventory {
                        chaff: p.defense.chaff,
                        flares: p.defense.flares,
                    },
                })
                .collect(),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn packed_frames_keep_pose_stores_and_controls_in_order() {
        let mut row = [0.; ROW];
        row[..KINEMATICS].copy_from_slice(&[4., 5., 6., 1., 2., 3., 700.]);
        row[KINEMATICS..KINEMATICS + SWITCHES].copy_from_slice(&[0., 1., 0., 1., 1., 0.]);
        row[ROW - 8..].copy_from_slice(&[7., 4., 5., 6., 0., 0., 0., 1.]);
        let a = aircraft(&row).unwrap();
        assert_eq!(a.position, [4., 5., 6.]);
        assert_eq!([a.heading, a.pitch, a.bank, a.height], [1., 2., 3., 700.]);
        assert_eq!(a.carried[5], [7., 4., 5., 6., 0., 0., 0., 1.]);
        assert!(a.manual && a.cannon && a.flare);
        assert!(!a.crashed && !a.missile && !a.chaff);
        let mut game = Arena::new(&[1], false).unwrap();
        let report = game.commit(0.04, &row).unwrap();
        assert_eq!(report.elapsed, 0.04);
        assert_eq!(report.pilots[0].reference, game.pilots()[0].reference);
        assert_eq!(report.pilots[0].rack, 0);
        assert_eq!(report.winner, game.winner());
        assert!(game.commit(0.04, &row[..ROW - 1]).is_err());
        row[KINEMATICS] = 2.;
        assert!(game.commit(0.04, &row).is_err());
        row[KINEMATICS] = 1.;
        row[ROW - 1] = f64::NAN;
        assert!(game.commit(0.04, &row).is_err());
        assert_eq!(game.elapsed, 0.04);
    }
}
