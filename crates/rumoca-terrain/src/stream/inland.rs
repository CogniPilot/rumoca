//! Drape the mapped channel on the exact triangles used by ground contacts.
//! The global ocean plane has a different datum and cannot represent these banks.
use crate::{geodata::Raster, mesh::Mesh, preview::glb, rules, streets::drape::partition};
use anyhow::{Result, ensure};
use geo::{BooleanOps, LineString, Polygon, Rect};
use glam::Vec3;
use serde::Deserialize;
use serde_json::json;

#[derive(Deserialize)]
struct Bank {
    river: bool,
    rect: [f64; 4],
    rings: Vec<Vec<[f64; 2]>>,
}

impl Bank {
    fn draw(self, grid: &Raster, mesh: &mut Mesh) -> Result<()> {
        let [left, top, right, bottom] = self.rect;
        let size = (grid.side - 1) as f64 * grid.step;
        ensure!(
            left >= grid.west
                && top >= grid.south
                && right <= grid.west + size
                && bottom <= grid.south + size
                && left < right
                && top < bottom,
            "Invalid shoreline clip"
        );
        let clip = Rect::new([left, top], [right, bottom]).to_polygon();
        let mut rings = self.rings.into_iter().map(LineString::from);
        let Some(outer) = rings.next() else {
            return Ok(());
        };
        let area = Polygon::new(outer, rings.collect());
        let [lift, _, _, r, g, b_color] =
            rules::inland_water::evaluate([f64::from(self.river)]).map(|v| v as f32);
        let height = |p: Vec3| grid.sample(p.x.into(), -f64::from(p.y));
        for shape in area.intersection(&clip) {
            let mut flat = Vec::new();
            let mut holes = Vec::new();
            for ring in std::iter::once(shape.exterior()).chain(shape.interiors()) {
                if !flat.is_empty() {
                    holes.push(flat.len() / 2);
                }
                for p in ring.points() {
                    flat.extend([p.x(), p.y()]);
                }
            }
            for &[a, b, c] in earcutr::earcut(&flat, &holes, 2)?.as_chunks::<3>().0 {
                let points = [a, b, c]
                    .map(|i| Vec3::new(flat[i * 2] as f32, -(flat[i * 2 + 1] as f32), lift));
                partition(&points, grid.step as f32, &height, &mut |[a, b, c]| {
                    let face = if (b - a).cross(c - a).z < 0. {
                        [a, c, b]
                    } else {
                        [a, b, c]
                    };
                    mesh.tri([r, g, b_color], face.map(|p| p.to_array()));
                });
            }
        }
        Ok(())
    }
}

pub(super) fn append(ground: Vec<u8>, bytes: &[u8], grid: &Raster) -> Result<Vec<u8>> {
    let banks: Vec<Bank> = serde_json::from_slice(bytes)?;
    if banks.is_empty() {
        return Ok(ground);
    }
    let mut sheets = [Mesh::default(), Mesh::default()];
    for bank in banks {
        let i = usize::from(bank.river);
        bank.draw(grid, &mut sheets[i])?;
    }
    let (mut doc, mut bin) = glb::decode(&ground)?;
    for (river, mesh) in sheets.iter().enumerate() {
        let count = doc["materials"].as_array().unwrap().len();
        mesh.append_solid(&mut doc, &mut bin, "River surface");
        if doc["materials"].get(count).is_none() {
            continue;
        }
        let [_, speed, shelter, ..] = rules::inland_water::evaluate([river as f64]);
        doc["materials"][count]["doubleSided"] = json!(true);
        doc["materials"][count]["extras"] =
            json!({"waterFlow":[speed,0.,0.,shelter],"castsShadow":false});
    }
    crate::mesh::encode(&mut doc, &bin)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn inland_sheet_preserves_islands_and_local_datum() -> Result<()> {
        let grid = Raster {
            west: 0.,
            south: 0.,
            side: 3,
            step: 32.,
            heights: vec![165.; 9],
        };
        let patch = crate::preview::landscape::patch(0., 0., 32., &grid.heights, 3000.)?;
        let data=br#"[{"river":true,"rect":[0,0,64,64],"rings":[[[-3,-3],[66,-3],[66,66],[-3,66],[-3,-3]],[[16,16],[16,48],[48,48],[48,16],[16,16]]]}]"#;
        let (doc, bin) = glb::decode(&append(patch, data, &grid)?)?;
        assert!(
            doc["materials"][1]["extras"]["waterFlow"][0]
                .as_f64()
                .unwrap()
                > 0.
        );
        let pos = doc["meshes"][0]["primitives"][1]["attributes"]["POSITION"]
            .as_u64()
            .unwrap();
        let a = &doc["accessors"][pos as usize];
        let view = &doc["bufferViews"][a["bufferView"].as_u64().unwrap() as usize];
        let start = view["byteOffset"].as_u64().unwrap() as usize;
        let vertices = bin[start..]
            .chunks_exact(view["byteStride"].as_u64().unwrap() as usize)
            .take(a["count"].as_u64().unwrap() as usize)
            .map(|p| {
                Vec3::from_array(std::array::from_fn(|i| {
                    f32::from_le_bytes(p[i * 4..][..4].try_into().unwrap())
                }))
            })
            .collect::<Vec<_>>();
        assert!(vertices.iter().all(|p| p.y > 165. && p.y < 165.095));
        let area = vertices
            .chunks_exact(3)
            .map(|t| (t[1] - t[0]).cross(t[2] - t[0]).y * 0.5)
            .sum::<f32>();
        assert!((area - 3072.).abs() < 0.1);
        Ok(())
    }
}
