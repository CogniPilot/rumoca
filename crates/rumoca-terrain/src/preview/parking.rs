//! Reconstruct parking rows from mutually adjacent vehicle detections.
use super::{
    streets::partition,
    surface::{EXTENT, Grid},
    vehicles::Vehicle,
};
use crate::{
    mesh::Mesh,
    rules::{parking_pair, parking_row, parking_stalls},
};
use anyhow::Result;
use glam::{Vec2, Vec3};
use std::{fs, io::ErrorKind, path::Path};

fn neighbors(cars: &[Vehicle], i: usize) -> [Option<usize>; 2] {
    let a = &cars[i];
    let mut links = [None, None];
    let mut distance = [f64::INFINITY; 2];
    for (j, b) in cars.iter().enumerate() {
        if i == j {
            continue;
        }
        let p = b.position() - a.position();
        let [accepted, side, gap] = parking_pair::evaluate([
            a.bus.into(),
            b.bus.into(),
            a.curb.into(),
            b.curb.into(),
            p.x.into(),
            p.y.into(),
            a.yaw.into(),
            b.yaw.into(),
        ]);
        let slot = usize::from(side > 0.);
        if accepted > 0. && gap < distance[slot] {
            distance[slot] = gap;
            links[slot] = Some(j);
        }
    }
    links
}

fn rows(cars: &[Vehicle]) -> Vec<Row> {
    let links: Vec<_> = (0..cars.len()).map(|i| neighbors(cars, i)).collect();
    let mut seen = vec![false; cars.len()];
    let mut result = Vec::new();
    for i in 0..cars.len() {
        if seen[i] || links[i] == [None, None] {
            continue;
        }
        let mut queue = vec![i];
        let mut group = Vec::new();
        while let Some(j) = queue.pop() {
            if std::mem::replace(&mut seen[j], true) {
                continue;
            }
            group.push(&cars[j]);
            queue.extend(
                links[j]
                    .iter()
                    .flatten()
                    .copied()
                    .filter(|&k| links[k].contains(&Some(j))),
            );
        }
        if let Some(row) = Row::fit(&group) {
            result.push(row);
        }
    }
    result
}

struct Row {
    origin: Vec2,
    across: Vec2,
    dividers: Vec<f32>,
    depth: f32,
    width: f32,
    lift: f32,
    paint: [f32; 3],
}

impl Row {
    fn fit(group: &[&Vehicle]) -> Option<Self> {
        let enu = Vec2::new(1., -1.);
        let origin = group.iter().map(|v| v.position()).sum::<Vec2>() * enu / group.len() as f32;
        let heading = group.iter().map(|v| v.axis()).sum::<Vec2>() * enu;
        let mut offsets: Vec<_> = group.iter().map(|v| v.position() * enu - origin).collect();
        let moments = offsets
            .iter()
            .map(|p| Vec3::new(p.x * p.x, p.x * p.y, p.y * p.y))
            .sum::<Vec3>();
        let bus = group[0].bus;
        let longest = group.iter().map(|v| v.length).fold(0., f32::max);
        let [accepted, x, y, depth, width, lift, r, g, b] = parking_row::evaluate([
            group.len() as f64,
            moments.x.into(),
            moments.y.into(),
            moments.z.into(),
            heading.x.into(),
            heading.y.into(),
            bus.into(),
            longest.into(),
        ])
        .map(|n| n as f32);
        if accepted == 0. {
            return None;
        }
        let across = Vec2::new(x, y);
        offsets.sort_by(|p, q| p.dot(across).total_cmp(&q.dot(across)));
        let mut dividers = Vec::new();
        let mut end = 0.;
        for &[a, b] in offsets.array_windows() {
            let [u, v] = [a, b].map(|p| p.dot(across));
            let [count, pitch] = parking_stalls::evaluate([bus.into(), (v - u).into()]);
            if count == 0. {
                return None;
            }
            let pitch = pitch as f32;
            if dividers.is_empty() {
                dividers.push(u - pitch * 0.5);
            }
            dividers.extend((0..count as usize).map(|k| u + (k as f32 + 0.5) * pitch));
            end = v + pitch * 0.5;
        }
        dividers.push(end);
        Some(Self {
            origin,
            across,
            dividers,
            depth,
            width,
            lift,
            paint: [r, g, b],
        })
    }

    fn draw(&self, mesh: &mut Mesh, grid: &Grid) {
        let point = |x: f32, y: f32| {
            (self.origin + self.across * x + self.across.perp() * y).extend(self.lift)
        };
        let mut rectangle = |l, r, b, t| {
            let corners = [point(l, b), point(r, b), point(r, t), point(l, t)];
            partition(
                &corners,
                grid.size / EXTENT as f32,
                &|p| grid.at(p.x, -p.y),
                &mut |triangle| {
                    mesh.tri(self.paint, triangle.map(|p| p.to_array()));
                },
            );
        };
        let radius = self.width * 0.5;
        let end = self.depth * 0.5;
        for &x in &self.dividers {
            rectangle(x - radius, x + radius, -end, end - self.width);
        }
        if let [first, .., last] = self.dividers.as_slice() {
            rectangle(first - radius, last + radius, end - self.width, end);
        }
    }
}

pub(super) fn export(vehicles: &[Vehicle], grid: &Grid, path: &Path) -> Result<()> {
    let rows = rows(vehicles);
    if rows.is_empty() {
        if let Err(error) = fs::remove_file(path)
            && error.kind() != ErrorKind::NotFound
        {
            return Err(error.into());
        }
        return Ok(());
    }
    let mut mesh = Mesh::default();
    for row in &rows {
        row.draw(&mut mesh, grid);
    }
    let stalls: usize = rows.iter().map(|r| r.dividers.len() - 1).sum();
    eprintln!("{} estimated parking rows, {stalls} stalls", rows.len());
    fs::write(path, mesh.named_glb("Parking paint"))?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn car(x: f32, z: f32) -> Vehicle {
        Vehicle {
            x,
            z,
            yaw: 0.,
            length: 4.35,
            bus: false,
            curb: false,
            color: [0.4; 3],
            confidence: 0.9,
        }
    }

    #[test]
    fn rotated_row_fills_only_the_interior_vacancy_and_accepts_reversed_cars() {
        let angle = 0.53_f32;
        let axis = Vec2::new(angle.cos(), angle.sin());
        let mut cars = [0., 2.75, 8.25].map(|x| {
            let p = axis * x;
            Vehicle {
                yaw: angle,
                ..car(p.x, p.y)
            }
        });
        cars[1].yaw += std::f32::consts::PI;
        let rows = rows(&cars);
        assert_eq!(rows.len(), 1);
        let row = &rows[0];
        assert_eq!(row.dividers.len(), 5);
        assert!((row.across - axis * Vec2::new(1., -1.)).length() < 0.0001);
        for [a, b] in row.dividers.array_windows() {
            assert!((b - a - 2.75).abs() < 0.0001);
        }
    }

    #[test]
    fn rejects_curbs_sparse_pairs_and_end_to_end_traffic() {
        let mut cars = [car(-2.8, 0.), car(0., 0.), car(2.8, 0.)];
        assert!(rows(&cars[..2]).is_empty());
        cars[0].curb = true;
        assert!(rows(&cars).is_empty());
        cars[0] = car(0., 5.);
        assert!(rows(&cars).is_empty());
    }

    #[test]
    fn two_parking_rows_get_independent_end_lines() {
        let cars: Vec<_> = [-3., 3.]
            .into_iter()
            .flat_map(|z| [-2.7, 0., 2.7].map(|x| car(x, z)))
            .collect();
        let rows = rows(&cars);
        assert_eq!(rows.len(), 2);
        let grid = Grid {
            size: EXTENT as f32,
            z: vec![211.; (EXTENT + 1).pow(2)],
        };
        let mut mesh = Mesh::default();
        for row in rows {
            row.draw(&mut mesh, &grid);
        }
        assert!(mesh.glb().len() > Mesh::default().glb().len());
    }
}
