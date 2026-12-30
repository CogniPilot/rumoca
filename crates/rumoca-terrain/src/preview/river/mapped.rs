//! Fit the same crossing sections used by surveyed sites to a mapped path.
use super::{Crossing, Result, Vec2, encode, ensure, json, rules};
use crate::geodata::Raster;
use serde::Deserialize;
use std::io::Write;

#[derive(Deserialize)]
struct Page {
    grids: Vec<Raster>,
    paths: Vec<Path>,
}

#[derive(Deserialize)]
struct Path {
    points: Vec<[f32; 2]>,
    shared: bool,
    width: f32,
}

impl Page {
    fn height(&self, p: Vec2) -> Result<f32> {
        let x = f64::from(p.x);
        let z = -f64::from(p.y);
        let grid = self.grids.iter().find(|grid| {
            let side = (grid.side - 1) as f64 * grid.step;
            (0.0..=side).contains(&(x - grid.west)) && (0.0..=side).contains(&(z - grid.south))
        });
        Ok(grid
            .ok_or_else(|| anyhow::anyhow!("Missing abutment grid"))?
            .sample(x, z))
    }

    fn fit(&self, path: &Path, deck: &mut Crossing) -> Result<()> {
        let mut points: Vec<_> = path.points.iter().copied().map(Vec2::from).collect();
        points.dedup_by(|a, b| a.distance_squared(*b) < 0.01);
        if points.len() < 2 {
            return Ok(());
        }
        let mut distance = vec![0.];
        let mut run = 0.;
        for [a, b] in points.array_windows() {
            run += a.distance(*b);
            distance.push(run);
        }
        if !(8.0..=3000.0).contains(&run) {
            return Ok(());
        }
        let at = |fraction: f32| {
            let d = fraction * run;
            let i = distance
                .partition_point(|&s| s < d)
                .clamp(1, points.len() - 1);
            points[i - 1].lerp(
                points[i],
                (d - distance[i - 1]) / (distance[i] - distance[i - 1]),
            )
        };
        let h0 = self.height(at(0.))?;
        let h1 = self.height(at(1.))?;
        let bed = self.height(at(0.5))?;
        let [half, count, rise] = rules::river_mapped::evaluate(
            [run, f32::from(path.shared), path.width, h0, h1, bed].map(f64::from),
        );
        let count = count as usize;
        let axis = (points[1] - points[0]).normalize().to_array();
        deck.mesh.texture_axis(axis);
        deck.pavers.texture_axis(axis);
        let profile: Vec<_> = (0..=count)
            .map(|i| {
                let t = i as f32 / count as f32;
                at(t).extend(h0 + (h1 - h0) * t + 4. * t * (1. - t) * rise as f32 + 0.08)
            })
            .collect();
        let normal = |i: usize| {
            let a = profile[i.saturating_sub(1)];
            let b = profile[(i + 1).min(count)];
            (b - a).truncate().normalize_or_zero().perp().extend(0.)
        };
        for (i, &[a, b]) in profile.array_windows().enumerate() {
            if (b - a).truncate().length_squared() < 0.0001 {
                return Ok(());
            }
            let foot = self.height(a.truncate())?;
            deck.section(
                i,
                count,
                [a, b],
                [normal(i), normal(i + 1)],
                half as f32,
                foot.min(a.z),
            );
        }
        Ok(())
    }

    fn draw(&self) -> Result<Vec<u8>> {
        for grid in &self.grids {
            grid.check()?;
        }
        ensure!(self.paths.len() <= 2048, "Invalid crossing count");
        let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":[0]}],
            "nodes":[{"mesh":0}],"meshes":[{"primitives":[]}]});
        let mut bin = Vec::new();
        // UVs are resolved as each triangle is emitted. A whole page can
        // share its concrete, paving and hardware across every orientation.
        let mut deck = Crossing::oriented([1., 0.]);
        for path in &self.paths {
            self.fit(path, &mut deck)?;
        }
        deck.mesh
            .append_solid(&mut doc, &mut bin, "Pedestrian deck");
        deck.pavers.append_solid(&mut doc, &mut bin, "Clay paving");
        deck.hardware
            .append_solid(&mut doc, &mut bin, "Painted railing");
        let solids = deck.solids;
        if bin.is_empty() {
            return Ok(bin);
        }
        doc["nodes"][0]["extras"] = json!({"crossingBoxes":solids});
        encode(&mut doc, &bin)
    }
}

pub(crate) fn write() -> Result<()> {
    let page: Page = serde_json::from_reader(std::io::stdin().lock())?;
    std::io::stdout().write_all(&page.draw()?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn mapped_crossing_uses_both_banks_and_deterministic_materials() -> Result<()> {
        let page = Page {
            grids: vec![Raster {
                west: 0.,
                south: 0.,
                side: 3,
                step: 100.,
                heights: [160., 154., 162.].repeat(3),
            }],
            paths: vec![Path {
                points: vec![[0., -10.], [80., -20.], [200., -20.]],
                shared: true,
                width: 6.,
            }],
        };
        let mut deck = Crossing::oriented([1., 0.]);
        page.fit(&page.paths[0], &mut deck)?;
        let height = |d: &[f64; 9], s: f64| d[2] + s * d[5] * d[7];
        assert!((height(deck.decks.first().unwrap(), -1.) - 160.088).abs() < 0.01);
        assert!((height(deck.decks.last().unwrap(), 1.) - 162.088).abs() < 0.01);
        let bytes = page.draw()?;
        assert_eq!(bytes, page.draw()?);
        let (doc, _) = crate::preview::glb::decode(&bytes)?;
        assert_eq!(doc["meshes"][0]["primitives"].as_array().unwrap().len(), 3);
        assert!(
            !doc["nodes"][0]["extras"]["crossingBoxes"]
                .as_array()
                .unwrap()
                .is_empty()
        );
        Ok(())
    }
}
