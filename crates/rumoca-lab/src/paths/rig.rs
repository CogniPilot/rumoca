//! Expand compact rig observations once per displayed frame for both hosts.
use super::Set;

#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod mast {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/paths/generated/mast_skin.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod sheet {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/paths/generated/sheet_curve.rs"));
}

impl Set {
    pub(super) fn valid_projection(&self) -> bool {
        match self.layout {
            "mast" => {
                self.strips == 1
                    && !self.surface.is_empty()
                    && self.layer.is_empty()
                    && self.knots == mast::Y_LEN / 3
            }
            "sheet" => self.knots == sheet::Y_LEN / 3 && self.layer.is_empty(),
            _ => true,
        }
    }

    pub(super) fn source_knots(&self) -> usize {
        match self.layout {
            "mast" => mast::P_LEN / 3,
            "sheet" => (sheet::P_LEN - 4) / 3,
            _ => self.knots,
        }
    }

    pub(super) fn source_width(&self) -> usize {
        self.width() - 3 * self.strips * (self.knots - self.source_knots())
    }

    pub(super) fn project(
        &self,
        row: &[f64],
        attitude: &[f64],
        points: &mut Vec<f32>,
    ) -> Result<(), &'static str> {
        match self.layout {
            "mast" => {
                let mut skin = vec![0.; mast::Y_LEN];
                mast::refresh_algebraics(0., &mut skin, row)
                    .map_err(|_| "Invalid mast extrusion")?;
                points.extend(skin.into_iter().map(|x| x as f32));
            }
            "sheet" => {
                let mut args = [0.; sheet::P_LEN];
                let mut line = [0.; sheet::Y_LEN];
                let n = sheet::P_LEN - 4;
                args[n..].copy_from_slice(attitude);
                for span in row.chunks_exact(n) {
                    args[..n].copy_from_slice(span);
                    sheet::refresh_algebraics(0., &mut line, &args)
                        .map_err(|_| "Invalid sheet catenary")?;
                    points.extend(line.map(|x| x as f32));
                }
            }
            _ => points.extend(row.iter().map(|&x| x as f32)),
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::{mast, sheet};

    #[test]
    fn hobie_projects_sparse_sheets_and_mast_vertices_after_sampling() {
        let panel = crate::Panel::for_entity("Hobie16").unwrap();
        let query = panel.outputs(true, 11).query(None).unwrap();
        for (field, count) in [("system.spine[", 13 * 3), ("system.sheets[", 10 * 9 * 3)] {
            assert_eq!(
                query
                    .names
                    .iter()
                    .filter(|name| name.starts_with(field))
                    .count(),
                count
            );
        }
        let mut values = vec![0.; query.names.len()];
        values[3] = 1.;
        let points = query.split_paths(&mut values).unwrap();
        assert_eq!(
            query.paths().iter().map(|set| set.width()).sum::<usize>(),
            points.len()
        );
        assert!(points.iter().all(|x| x.is_finite()));
        assert!(
            query
                .paths()
                .iter()
                .any(|set| set.surface == "Hobie mast" && set.knots == 560)
        );
        let ribbons = query
            .paths()
            .iter()
            .find(|set| set.path == "system.streamers")
            .unwrap();
        assert!(ribbons.ribbon && ribbons.strips == 2 && ribbons.alternate != ribbons.color);
    }

    #[test]
    fn every_luff_seam_stays_inside_the_rotated_and_bent_mast() {
        for turn in [-0.9_f64, 0., 0.7] {
            let mut spine = [0.; mast::P_LEN];
            let forward = [turn.cos(), turn.sin(), 0.];
            for i in 0..12 {
                let t = i as f64 / 11.;
                let u = [0.44 - 0.85 * t, turn * t * (1. - t), 0.44 + 8. * t];
                spine[3 * i..3 * i + 3].copy_from_slice(&u);
            }
            spine[36..].copy_from_slice(&forward);
            let mut skin = vec![0.; mast::Y_LEN];
            mast::refresh_algebraics(0., &mut skin, &spine).unwrap();
            for (i, ring) in [2, 5, 8, 11, 14, 17, 20, 23, 27, 31]
                .into_iter()
                .enumerate()
            {
                // The two aft vertices of each 15-vertex ring straddle the bolt rope.
                let index = 3 * ((32 - ring) * 15 + 10);
                let inset: [f64; 3] = std::array::from_fn(|k| {
                    let track = 0.5 * (skin[index + k] + skin[index + k + 3]);
                    let sewn = spine[(i + 1) * 3 + k] - 0.042 * forward[k];
                    sewn - track
                });
                let depth = inset[0] * forward[0] + inset[1] * forward[1];
                assert!((0.0..0.003).contains(&depth));
                assert!((inset[1] * forward[0] - inset[0] * forward[1]).abs() < 1e-6);
                assert!(inset[2].abs() < 1e-6);
            }
        }
    }

    fn displayed_fall(nodes: [[f64; 3]; 9], roll: f64) -> [f64; sheet::Y_LEN] {
        let mut inputs = [0.; sheet::P_LEN];
        inputs[..27].copy_from_slice(nodes.as_flattened());
        inputs[27..].copy_from_slice(&[(roll / 2.).cos(), (roll / 2.).sin(), 0., 0.]);
        let mut line = [0.; sheet::Y_LEN];
        sheet::refresh_algebraics(0., &mut line, &inputs).unwrap();
        assert_eq!(line[..3], nodes[0]);
        assert_eq!(line[96..], nodes[8]);
        line
    }

    #[test]
    fn hanging_falls_follow_gravity_on_either_tack_and_straighten_under_tension() {
        for roll in [-0.65, 0., 0.48] {
            for slack in [0., 0.2] {
                let nodes = std::array::from_fn(|i| {
                    let x = i as f64 / 8.;
                    [2. + x, 0., 2. - slack * 4. * x * (1. - x)]
                });
                let line = displayed_fall(nodes, roll);
                let drop = 2. - line[50];
                assert!((line[48] - 2.5).abs() < 1e-8);
                assert!((line[49] + drop * roll.tan()).abs() < 1e-8);
                assert!((drop / roll.cos() - slack).abs() < 0.005);
            }
        }
    }

    #[test]
    fn spare_line_at_the_aft_beam_does_not_create_a_sharp_step() {
        // Sparse fall during a tack, with excess paid line resting on the deck.
        let line = displayed_fall(
            [
                [-1.399, 0.110, 0.632],
                [-1.398, 0.110, 0.554],
                [-1.401, 0.118, 0.526],
                [-1.453, 0.193, 0.653],
                [-1.478, 0.223, 0.224],
                [-1.487, 0.230, 0.338],
                [-1.493, 0.233, 0.551],
                [-1.497, 0.233, 0.764],
                [-1.501, 0.232, 0.977],
            ],
            0.,
        );
        for pair in line.windows(6).step_by(3) {
            assert!((pair[5] - pair[2]).abs() < 0.025);
            assert!(pair[0] < -1.475 || pair[2] >= 0.476);
        }
    }
}
