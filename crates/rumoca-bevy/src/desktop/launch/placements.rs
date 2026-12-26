use super::{Catalog, Picker};

pub(super) struct Placement {
    pub world: usize,
    pub point: usize,
    pub entity: usize,
    pub label: String,
}

impl Catalog {
    pub(super) fn placements(
        &self,
        picker: &Picker,
        restrict_world: bool,
        restrict_point: bool,
    ) -> Vec<Placement> {
        let mut cases = Vec::new();
        for (world, w) in self.worlds.iter().enumerate() {
            if restrict_world && picker.world != world {
                continue;
            }
            for (point, p) in w.spawn_points.iter().enumerate() {
                if restrict_point && point != picker.point {
                    continue;
                }
                for (entity, model) in self.entities.iter().enumerate() {
                    if entity == 0 || (picker.entity != 0 && picker.entity != entity) {
                        continue;
                    }
                    cases.push(Placement {
                        world,
                        point,
                        entity,
                        label: format!("{}-{}-{}", w.id, p.id, model.id),
                    });
                }
            }
        }

        cases
    }
}
