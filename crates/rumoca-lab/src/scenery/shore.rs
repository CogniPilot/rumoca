//! Shared lookup for mapped water under the body and three wheel contacts.
use crate::{OutputQuery, projection::scene_projection};
use std::{collections::BTreeMap, sync::Arc};

scene_projection!(bounds, "shore_bounds");
scene_projection!(cell, "shore_cell");
scene_projection!(contact, "shore_contact");

type Grid = BTreeMap<(i64, i64), Vec<[f64; 6]>>;
const MASK: [&str; 4] = [
    "overWater[1]",
    "overWater[2]",
    "overWater[3]",
    "overWater[4]",
];

/// Each formation member searches the same immutable district.
#[derive(Clone, Default)]
pub struct Shore(Arc<BTreeMap<u32, Grid>>);

impl Shore {
    /// Triangles are six consecutive ENU coordinates in metres (east, north per vertex).
    pub fn build(values: &[f64]) -> Result<Self, String> {
        let (triangles, extra) = values.as_chunks::<6>();
        if !extra.is_empty() || values.iter().any(|n| !n.is_finite()) {
            return Err("Invalid water triangle".into());
        }
        let mut levels = BTreeMap::<u32, Grid>::new();
        for triangle in triangles {
            // A collapsed triangle would pass the inclusive edge tests along
            // its entire supporting line, outside the mapped water.
            let &[ax, ay, bx, by, cx, cy] = triangle;
            let area = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax);
            if !area.is_finite() || area == 0. {
                return Err("Degenerate water triangle".into());
            }
            let [x0, x1, y0, y1] =
                bounds::sample(triangle, ["firstI", "lastI", "firstJ", "lastJ"])?.map(|n| n as i64);
            // Coarsen the Modelica cell coordinates until the triangle spans
            // at most two cells per axis, even across a large bay or the origin.
            let span = x0.abs_diff(x1).max(y0.abs_diff(y1));
            let shift = (u64::BITS - span.leading_zeros()).min(63);
            let grid = levels.entry(shift).or_default();
            for i in (x0 >> shift)..=(x1 >> shift) {
                for j in (y0 >> shift)..=(y1 >> shift) {
                    grid.entry((i, j)).or_default().push(*triangle);
                }
            }
        }
        Ok(Self(Arc::new(levels)))
    }

    fn wet(&self, east: f64, north: f64) -> Result<f64, String> {
        let [i, j] = cell::sample(&[east, north], ["i", "j"])?.map(|n| n as i64);
        for (&shift, grid) in self.0.iter() {
            let Some(rows) = grid.get(&(i >> shift, j >> shift)) else {
                continue;
            };
            for &[ax, ay, bx, by, cx, cy] in rows {
                let [wet] = contact::sample(&[ax, ay, bx, by, cx, cy, east, north], ["wet"])?;
                if wet > 0. {
                    return Ok(wet);
                }
            }
        }
        Ok(0.)
    }

    pub fn bind(
        &self,
        inputs: &[String],
        fields: &mut OutputQuery,
    ) -> Result<WaterContacts, String> {
        if self.0.is_empty() || !inputs.iter().any(|name| MASK.contains(&name.as_str())) {
            return Ok(WaterContacts::default());
        }
        if !MASK
            .iter()
            .all(|&key| inputs.iter().any(|name| name == key))
        {
            return Err("Missing mapped water inputs".into());
        }
        let offset = fields.names.len();
        for i in 1..=3 {
            for j in 1..=2 {
                fields.names.push(format!("collisionWheels[{i},{j}]"));
            }
        }
        Ok(WaterContacts {
            shore: self.clone(),
            offset: Some(offset),
            ..Default::default()
        })
    }
}

#[derive(Default)]
pub struct WaterContacts {
    shore: Shore,
    offset: Option<usize>,
    mask: [f64; 4],
    previous: Option<[f64; 4]>,
}

impl WaterContacts {
    pub fn connected(&self) -> bool {
        self.offset.is_some()
    }

    /// Sample the committed pose before extracting any other optional fields.
    pub fn observe(&mut self, row: &mut Vec<f64>) -> Result<(), String> {
        let Some(start) = self.offset else {
            return Ok(());
        };
        let wheels = row.get(start..start + 6).ok_or("Missing wheel contacts")?;
        self.mask[0] = self.shore.wet(row[0], row[1])?;
        for (slot, &[east, north]) in self.mask[1..].iter_mut().zip(wheels.as_chunks::<2>().0) {
            *slot = self.shore.wet(east, north)?;
        }
        row.drain(start..start + 6);
        Ok(())
    }

    pub fn append(&mut self, inputs: &mut Vec<(String, f64)>) {
        if self.connected() && self.previous != Some(self.mask) {
            inputs.extend(MASK.map(str::to_owned).into_iter().zip(self.mask));
            self.previous = Some(self.mask);
        }
    }

    pub fn reset(&mut self) {
        self.previous = None;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn either_winding_preserves_the_bridge_gap_and_includes_the_bank() {
        let shore = Shore::build(&[
            -24_000., -24_000., -8., -24_000., -8., 24_000., 8., -24_000., 8., 24_000., 24_000.,
            -24_000.,
        ])
        .unwrap();
        assert!(
            shore
                .0
                .values()
                .flat_map(Grid::values)
                .map(Vec::len)
                .sum::<usize>()
                <= 8
        );
        for x in [-129., -8., 8., 129.] {
            assert_eq!(shore.wet(x, 128.).unwrap(), 1.);
        }
        for x in [-7., 0., 7., 24_000.] {
            assert_eq!(shore.wet(x, 128.).unwrap(), 0.);
        }
        assert!(Shore::build(&[0.; 5]).is_err());
        assert!(Shore::build(&[f64::NAN; 6]).is_err());
        assert!(Shore::build(&[0., 0., 1., 1., 2., 2.]).is_err());
    }

    #[test]
    fn only_mapped_vehicles_with_water_inputs_request_wheel_outputs() {
        let mut fields = crate::Panel::default()
            .outputs(true, 0)
            .query(None)
            .unwrap();
        let shore = Shore::build(&[0., 0., 2., 0., 0., 2.]).unwrap();
        let keys = MASK.map(str::to_owned);
        assert!(
            !Shore::default()
                .bind(&keys, &mut fields)
                .unwrap()
                .connected()
        );
        assert!(!shore.bind(&[], &mut fields).unwrap().connected());
        assert!(shore.bind(&keys[1..], &mut fields).is_err());
        assert_eq!(fields.names.len(), 7);
    }

    #[test]
    fn body_and_wheels_share_a_sample_without_displacing_carried_entities() {
        let mut fields = crate::Panel::for_entity("F16")
            .unwrap()
            .outputs(true, 1)
            .query(None)
            .unwrap();
        let offset = fields.names.len();
        let shore = Shore::build(&[0., 0., 2., 0., 0., 2.]).unwrap();
        let keys = MASK.map(str::to_owned);
        let mut contacts = shore.bind(&keys, &mut fields).unwrap();
        fields.observe_carried(1);
        assert_eq!(fields.names[offset], "collisionWheels[1,1]");
        assert_eq!(fields.names[offset + 5], "collisionWheels[3,2]");
        let mut row = vec![0.; fields.names.len()];
        row[offset..offset + 6].copy_from_slice(&[-1., 1., 1., 1., 1., -1.]);
        row[offset + 6..].fill(42.);
        contacts.observe(&mut row).unwrap();
        assert_eq!(&row[offset..], &[42.; 8]);
        let mut inputs = vec![];
        contacts.append(&mut inputs);
        let expected: Vec<_> = keys.into_iter().zip([1., 0., 1., 0.]).collect();
        assert_eq!(inputs, expected);
        inputs.clear();
        contacts.append(&mut inputs);
        assert!(inputs.is_empty());
        contacts.reset();
        contacts.append(&mut inputs);
        assert_eq!(inputs, expected);
    }
}
