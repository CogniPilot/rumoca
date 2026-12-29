//! Bind secondary Render systems at the same instant as the controlled entity.
use crate::paths::render_owner;
use serde::Serialize;

#[derive(Clone, Copy, Debug, Serialize, PartialEq)]
pub struct Set {
    pub path: &'static str,
    pub model: &'static str,
    pub asset: &'static str,
    pub first: usize,
    pub count: usize,
    #[serde(skip)]
    pub show_with: &'static str,
}

fn identifier(s: &str) -> bool {
    !s.is_empty() && s.bytes().all(|c| c == b'_' || c.is_ascii_alphanumeric())
}

impl Set {
    pub fn validate(self) -> Result<(), &'static str> {
        if self.model.strip_prefix("Entities.").and_then(render_owner).is_none()
            || render_owner(self.path).is_none()
            || !self
                .asset
                .strip_suffix(".glb")
                .is_some_and(|stem| identifier(&stem.replace('-', "_")))
        {
            return Err("Invalid Modelica render group or asset");
        }
        if self.first == 0 || self.count == 0 || self.first.checked_add(self.count).is_none() {
            return Err("Expected a nonempty one-based range of render slots");
        }
        Ok(())
    }

    /// The package that owns the catalog model's visualization folder.
    pub fn package(self) -> Result<&'static str, &'static str> {
        self.validate()?;
        self.model
            .strip_prefix("Entities.")
            .and_then(render_owner)
            .ok_or("Expected an entity asset")
    }

    pub fn filename(self) -> String {
        format!("{}-{}", self.model, self.asset)
    }
}

#[derive(Default)]
pub(crate) struct Instances {
    pub sets: Vec<Set>,
    width: usize,
}

impl Instances {
    pub fn bind(
        &mut self,
        names: &mut Vec<String>,
        sets: &'static [Set],
        inputs: &[String],
    ) -> Result<(), &'static str> {
        for &set in sets {
            set.validate()?;
            if !set.show_with.is_empty() && !inputs.iter().any(|s| s == set.show_with) {
                continue;
            }
            if self.sets.iter().any(|s| {
                s.path == set.path
                    && s.first + s.count > set.first
                    && set.first + set.count > s.first
            }) {
                return Err("Overlapping ranges in a Render system");
            }
            self.append(names, set.path, set.first, set.count);
            self.sets.push(set);
        }
        Ok(())
    }
    fn append(&mut self, names: &mut Vec<String>, path: &str, first: usize, count: usize) {
        for i in first..first + count {
            names.push(format!("{path}.id[{i}]"));
            for j in 1..=7 {
                names.push(format!("{path}.pose[{i},{j}]"));
            }
        }
        self.width += count * 8;
    }
    pub fn split(&self, row: &mut Vec<f64>) -> Vec<f64> {
        row.split_off(row.len() - self.width)
    }
}

impl super::OutputQuery {
    /// Keep identifiers and poses of secondary entities separate from articulated links.
    pub fn split_instances(&self, row: &mut Vec<f64>) -> Vec<f64> {
        self.instances.split(row)
    }

    pub fn instances(&self) -> &[Set] {
        &self.instances.sets
    }
}

#[cfg(test)]
mod tests {
    use crate::Panel;
    #[test]
    fn package_assets_and_same_class_instances_share_catalog_ids() {
        let panel = Panel::for_entity("PilothouseSloop").unwrap();
        let fleet = panel
            .outputs(true, 3)
            .for_inputs(None, &["startSignal".into(), "fleetSize".into()])
            .unwrap();
        assert_eq!(fleet.instances().len(), 2);
        let cat = fleet.instances()[1];
        assert_eq!(cat.package(), Ok("Hobie16"));
        assert_eq!(fleet.names.last().unwrap(), "fleet.render.pose[2,7]");
        assert!(
            super::Set {
                model: "Entities..Plant",
                ..cat
            }
            .validate()
            .is_err()
        );
        assert!(
            super::Set {
                model: "Entities.Boat/../Plant",
                ..cat
            }
            .validate()
            .is_err()
        );
    }

    #[test]
    fn groups_follow_the_connected_scenario_and_never_count_as_links() {
        let panel = Panel::for_entity("Hobie16").unwrap();
        let lake = panel.outputs(true, 2).for_inputs(None, &[]).unwrap();
        assert!(lake.instances().is_empty());
        let sea = panel
            .outputs(true, 2)
            .for_inputs(None, &["startSignal".into()])
            .unwrap();
        assert_eq!(sea.instances().len(), 1);
        assert_eq!(sea.names[lake.names.len()], "race.render.id[1]");
        assert_eq!(sea.names.last().unwrap(), "race.render.pose[3,7]");
        let mut row = sea.decode(sea.names.iter().map(|_| Some(1.))).unwrap();
        let marks = sea.split_instances(&mut row);
        assert_eq!(marks.len(), 24);
        let points = sea.split_paths(&mut row).unwrap();
        assert!(!points.is_empty());
        assert_eq!(panel.sample(&row).unwrap().links.len(), 2);
    }
}
