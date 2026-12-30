//! Split after draping and smoothing so two cells sharing a curb get
//! identical positions and normals, including on steep bridge approaches.
use crate::streets::pavement::{Batch, Pavement};
use crate::{materials::Finish, mesh::finish_maps, rules::road_district, store::digest};
use anyhow::Result;
use glam::Vec3;
use serde_json::json;
use std::{collections::BTreeMap, fs, path::Path};

type Cells = BTreeMap<(i32, i32), Pavement>;

fn write_maps(output: &Path, finish: Finish) -> Result<[String; 3]> {
    let maps = finish_maps(finish);
    let names = maps
        .each_ref()
        .map(|bytes| format!("road-{}.png", digest(bytes)));
    for (name, bytes) in names.iter().zip(maps) {
        fs::write(output.with_file_name(name), bytes)?;
    }
    Ok(names)
}

impl Batch {
    fn distribute(&self, cells: &mut Cells, select: fn(&mut Pavement) -> &mut Batch) {
        let mut remap = BTreeMap::new();
        for face in self.indices.as_chunks::<3>().0 {
            let [a, b, c] = face.map(|id| self.vertices[id as usize].position.as_dvec3());
            let [x, z] = road_district::evaluate([a.x, a.z, b.x, b.z, c.x, c.z]);
            let cell = (x as i32, z as i32);
            let batch = select(cells.entry(cell).or_default());
            for &id in face {
                let local = remap.entry((cell, id)).or_insert_with(|| {
                    let index = batch.vertices.len() as u32;
                    batch.vertices.push(self.vertices[id as usize]);
                    index
                });
                batch.indices.push(*local);
            }
        }
    }
}

impl Pavement {
    fn cells(&self) -> Cells {
        let mut cells = Cells::new();
        self.asphalt.distribute(&mut cells, |p| &mut p.asphalt);
        self.concrete.distribute(&mut cells, |p| &mut p.concrete);
        self.plain.distribute(&mut cells, |p| &mut p.plain);
        cells
    }

    fn bounds(&self) -> (Vec3, Vec3) {
        let inf = Vec3::splat(f32::INFINITY);
        [&self.asphalt, &self.concrete, &self.plain]
            .into_iter()
            .flat_map(|b| &b.vertices)
            .fold((inf, -inf), |(lo, hi), v| {
                (lo.min(v.position), hi.max(v.position))
            })
    }

    pub(in crate::preview::streets) fn write_tiles(&self, output: &Path) -> Result<()> {
        self.write_cells(output, "roads", Vec::new())
    }

    pub(in crate::preview::streets) fn append_tiles(&self, output: &Path) -> Result<()> {
        let tiles = serde_json::from_slice(&fs::read(output.with_file_name("street-tiles.json"))?)?;
        self.write_cells(output, "roads-route", tiles)
    }

    fn write_cells(
        &self,
        output: &Path,
        prefix: &str,
        mut tiles: Vec<serde_json::Value>,
    ) -> Result<()> {
        let materials = [
            write_maps(output, Finish::Asphalt)?,
            write_maps(output, Finish::Concrete)?,
        ];
        for ((x, z), cell) in self.cells() {
            let name = format!("{prefix}-{x}-{z}.glb");
            let (lo, hi) = cell.bounds();
            let bytes = cell.encode(Some(&materials))?;
            fs::write(output.with_file_name(&name), &bytes)?;
            tiles.push(json!({
                "id": name, "near": name, "far": name, "sha256": digest(&bytes),
                "minX": lo.x, "maxX": hi.x, "minY": lo.y, "maxY": hi.y, "minZ": lo.z, "maxZ": hi.z,
            }));
        }
        fs::write(
            output.with_file_name("street-tiles.json"),
            serde_json::to_vec(&tiles)?,
        )?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn crossing_faces_keep_their_full_extent_and_shared_normals() {
        let mut mesh = Pavement::default();
        let a = [-320., 0., 0.];
        let b = [-320., 1., 0.];
        mesh.asphalt.tri([0.3; 3], [a, b, [-323., 0., 1.]]);
        mesh.asphalt.tri([0.3; 3], [b, a, [-317., 0., 0.]]);
        mesh.plain
            .tri([1.; 3], [[-321., 0., 1.], [-317., 1., 1.], [-317., 0., 1.]]);
        let cells = mesh.cells();
        assert_eq!(cells.len(), 2);
        let left = &cells[&(-1, 0)];
        let right = &cells[&(0, 0)];
        assert_eq!(left.asphalt.indices.len(), 3);
        assert_eq!(right.asphalt.indices.len(), 3);
        assert_eq!(right.plain.indices.len(), 3);
        assert_eq!(right.bounds().0.x, -321.);
        assert_eq!(left.asphalt.vertices[0], right.asphalt.vertices[1]);
        assert_eq!(left.asphalt.vertices[1], right.asphalt.vertices[0]);
        assert_eq!(left.asphalt.vertices[0], mesh.asphalt.vertices[0]);
        assert!(left.asphalt.vertices[0].normal.length() > 1.);
    }
}
