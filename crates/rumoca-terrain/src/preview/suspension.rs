//! Emit a single landmark in an ENU frame centred on its midspan.
use crate::{
    bake::landmarks,
    mesh::{Mesh, encode},
    rules::{suspension_alignment, suspension_members, suspension_point, suspension_station},
};
use anyhow::{Result, bail};
use glam::Vec3;
use serde_json::json;
use std::{fs, path::Path};

type Station = [f64; 12];

fn table<const N: usize>(name: &str, count: f64) -> &'static [[f64; N]] {
    use suspension_members::model::{DEFAULT_P, p_slot};
    let start = p_slot(name).unwrap();
    DEFAULT_P[start..start + count as usize * N].as_chunks().0
}

struct Bridge {
    mesh: Mesh,
    solids: Vec<[f32; 7]>,
    axis: Vec3,
    left: Vec3,
}

impl Bridge {
    fn build(road: f64, heading: f64) -> Self {
        let axis = Vec3::new(heading.sin() as f32, heading.cos() as f32, 0.);
        let mut bridge = Self {
            mesh: Mesh::default(),
            solids: vec![],
            axis,
            left: Vec3::Z.cross(axis),
        };
        let [parts, colors] = suspension_members::evaluate([]);
        let palette = table::<3>("colors", colors);
        let half = suspension_station::evaluate([0., road])[0] as i32;
        let stations = (-half..=half)
            .map(|i| suspension_station::evaluate([i as f64, road]))
            .collect::<Vec<_>>();
        for i in 0..stations.len() {
            for &row in table("parts", parts) {
                bridge.member(&stations[i..], row, palette);
            }
        }
        bridge
    }

    fn member(&mut self, stations: &[Station], row: [f64; 13], palette: &[[f64; 3]]) {
        let color = (row[1] as usize)
            .checked_sub(1)
            .map(|n| palette[n].map(|x| x as f32));
        let a = stations[0];
        let run = match (color, row[0] as usize) {
            (None, 1) => a[10] as usize,
            (None, 2) => a[11] as usize,
            _ => 1,
        };
        if run == 0 {
            return;
        }
        let b = stations.get(run).copied().unwrap_or(a);
        let [
            _,
            s,
            h,
            c,
            tower,
            anchor,
            bent,
            lighting,
            suspended,
            hanger,
            ..,
        ] = a;
        let [
            frame,
            _,
            mirror,
            x0,
            y0,
            z0,
            x1,
            y1,
            z1,
            width,
            height,
            solid,
            facets,
        ] = row;
        let point = |x, y, z, end| {
            suspension_point::evaluate([
                frame,
                x,
                y,
                z,
                end,
                s,
                b[1] - s,
                h,
                b[2] - h,
                c,
                b[3] - c,
                tower,
                anchor,
                bent,
                lighting,
                suspended,
                hanger,
            ])
        };
        let [visible, x, y, z] = point(x0, y0, z0, 0.);
        if visible < 0.5 {
            return;
        }
        let [_, u, v, w] = point(x1, y1, z1, 1.);
        for side in 0..=mirror as u8 {
            let left = if side == 0 { self.left } else { -self.left };
            let pos = |a: f64, b: f64, c: f64| {
                self.axis * a as f32 + left * b as f32 + Vec3::Z * c as f32
            };
            let (p, q) = (pos(x, y, z), pos(u, v, w));
            if facets > 0. {
                self.tube(p, q, width as f32 * 0.5, facets as usize, color.unwrap());
            } else {
                self.block(p, q, [width as f32, height as f32], solid > 0., color);
            }
        }
    }

    fn block(
        &mut self,
        p: Vec3,
        q: Vec3,
        [width, height]: [f32; 2],
        solid: bool,
        color: Option<[f32; 3]>,
    ) {
        let d = q - p;
        let center = (p + q) * 0.5;
        let side = Vec3::Z.cross(d).normalize_or_zero();
        let [x, y, z] = if side == Vec3::ZERO {
            [self.axis * width, self.left * height, Vec3::Z * d.z.abs()]
        } else {
            [d, side * width, Vec3::Z * height]
        }
        .map(|v| v * 0.5);
        if let Some(tint) = color {
            self.mesh.block(tint, center, [x, y, z]);
        }
        if solid {
            self.solids.push([
                center.x,
                center.y,
                center.z,
                x.truncate().length(),
                y.length(),
                z.z + x.z.abs(),
                x.y.atan2(x.x),
            ]);
        }
    }

    fn tube(&mut self, p: Vec3, q: Vec3, r: f32, facets: usize, color: [f32; 3]) {
        let normal = (q - p).normalize().cross(self.left);
        let offset = |i: usize| {
            let (s, c) = (std::f32::consts::TAU * i as f32 / facets as f32).sin_cos();
            (self.left * c + normal * s) * r
        };
        for i in 0..facets {
            let (a, b) = (offset(i), offset(i + 1));
            self.mesh
                .tri(color, [p + a, p + b, q + b].map(|p| p.to_array()));
            self.mesh
                .tri(color, [p + a, q + b, q + a].map(|p| p.to_array()));
        }
    }
}

pub(super) fn export(dir: &Path) -> Result<()> {
    let [area, item, lon, lat, road, heading] = suspension_alignment::evaluate([]);
    let Some((key, 2)) = landmarks::identify(area as u64, item as u64, lon, lat) else {
        bail!("Suspension survey has no matching landmark");
    };
    let bridge = Bridge::build(road, heading);
    let mut doc = json!({"asset":{"version":"2.0","copyright":"© OpenStreetMap contributors, ODbL"},
        "scene":0,"scenes":[{"nodes":[0]}],"meshes":[{"primitives":[]}],
        "nodes":[{"name":key,"mesh":0,"extras":{"osmArea":area,"longitude":lon,"latitude":lat}}]});
    let mut bin = vec![];
    bridge
        .mesh
        .append_solid(&mut doc, &mut bin, "Golden Gate Bridge");
    fs::create_dir_all(dir)?;
    fs::write(dir.join("landmark.glb"), encode(&mut doc, &bin)?)?;
    fs::write(dir.join("solids.json"), serde_json::to_vec(&bridge.solids)?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn deck_and_towers_leave_midspan_clear() {
        let [_, _, _, _, road, heading] = suspension_alignment::evaluate([]);
        let b = Bridge::build(road, heading);
        let hits = |along: f32, left: f32, height: f32| {
            let p = b.axis * along + b.left * left;
            b.solids.iter().any(|&[x, y, z, hx, hy, hz, yaw]| {
                let (s, c) = yaw.sin_cos();
                let (dx, dy) = (p.x - x, p.y - y);
                (dx * c + dy * s).abs() <= hx + 0.001
                    && (dy * c - dx * s).abs() <= hy + 0.001
                    && (height - z).abs() <= hz
            })
        };
        for station in -600..=600 {
            assert!(hits(station as f32, 0., 72.));
            assert!(!hits(station as f32, 0., 60.));
        }
        for x in [-640., 640.] {
            assert!(hits(x, 14., 97.));
            assert!(hits(x, 0., 112.));
            assert!(!hits(x, 0., 97.));
        }
        assert!(hits(0., 10.1, 84.));
        assert!(!hits(0., 0., 84.));
    }
}
