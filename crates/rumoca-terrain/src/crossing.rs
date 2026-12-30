//! Recover narrow elevated links in composite roof outlines. Keep the parent
//! feature and its tile assignment intact across all levels of detail.
use crate::{
    geometry::{Building, ring},
    mesh::Mesh,
};
use geo::{Area, BooleanOps, Intersects, LineString, MultiLineString, Polygon};
use glam::{DVec2, Vec2};
use serde_json::{Value, json};

pub struct Link {
    pub solids: Vec<Building>,
    pub span: Vec<[f32; 2]>,
    pub soffit: f32,
}

fn opening(p: &Polygon, a: DVec2, b: DVec2, half: f64) -> Option<(Polygon, Polygon)> {
    let axis = (b - a).try_normalize()?;
    let across = axis.perp() * half;
    // Adjacent road segments can end right below the connector.
    let l = a - axis * 9.;
    let r = b + axis * 9.;
    let corridor = Polygon::new(
        LineString::from(vec![
            (l - across).to_array(),
            (r - across).to_array(),
            (r + across).to_array(),
            (l + across).to_array(),
        ]),
        vec![],
    );
    if !corridor.intersects(p) {
        return None;
    }
    let mut spans = p.intersection(&corridor).0;
    if spans.len() != 1 {
        return None;
    }
    let span = spans.pop()?;
    let width = span.unsigned_area() / (half * 2.);
    if !(1.6..=9.).contains(&width) || !span.interiors().is_empty() {
        return None;
    }
    Some((span, corridor))
}

pub fn find(
    b: &Building,
    streets: &MultiLineString,
    local: impl Fn(f64, f64) -> [f32; 2],
) -> Option<Link> {
    if b.height < 9. || b.outline.len() < 8 {
        return None;
    }
    let p = b.polygon();
    if p.unsigned_area() < 600. {
        return None;
    }
    for line in streets.0.iter().flat_map(|line| line.lines()) {
        let [a, c] =
            [line.start, line.end].map(|v| DVec2::from_array(local(v.x, v.y).map(f64::from)));
        if let Some(link) = split(b, &p, a, c) {
            return Some(link);
        }
    }
    None
}

fn split(b: &Building, p: &Polygon, a: DVec2, c: DVec2) -> Option<Link> {
    // Use the same cutter for both overlays. Subtracting the rounded
    // intersection can leave hairline edges joining the two ground blocks.
    let (span, corridor) = opening(p, a, c, 9.6)?;
    let parts = p.difference(&corridor).0;
    if parts.len() != 2 || parts.iter().any(|g| g.unsigned_area() < 130.) {
        return None;
    }
    let solids = parts
        .iter()
        .map(|g| Building {
            outline: ring(g.exterior()),
            holes: g.interiors().iter().map(ring).collect(),
            ..b.clone()
        })
        .collect();
    Some(Link {
        solids,
        span: ring(span.exterior()),
        soffit: b.base + 6.5,
    })
}

const METAL: [f32; 3] = [0.22, 0.25, 0.27];

fn panel(mesh: &mut Mesh, [a, b, c, d]: [[f32; 3]; 4], glass: bool) {
    for tri in [[a, b, c], [a, c, d]] {
        if glass {
            mesh.glass([0.095, 0.17, 0.21], tri)
        } else {
            mesh.tri(METAL, tri)
        }
    }
}

impl Link {
    pub fn record(&self) -> Value {
        let ground: Vec<_> = self
            .solids
            .iter()
            .map(|g| json!({"outline":g.outline,"holes":g.holes}))
            .collect();
        json!({"source":"inferred","ground":ground,"outline":self.span,"bottom":self.soffit,"top":self.soffit+3.5})
    }
    pub fn draw(&self, mesh: &mut Mesh, near: bool) {
        let bottom = self.soffit;
        let top = bottom + 3.5;
        let coords: Vec<_> = self.span.iter().flatten().copied().map(f64::from).collect();
        let indices = earcutr::earcut(&coords, &[], 2).expect("simple link polygon");
        for face in indices.as_chunks::<3>().0 {
            let nodes = |h| face.map(|i| Vec2::from(self.span[i]).extend(h).to_array());
            mesh.tri(METAL, nodes(top));
            let [a, b, c] = nodes(bottom);
            mesh.tri(METAL, [a, c, b]);
        }
        for (a, b) in self.span.iter().zip(self.span.iter().cycle().skip(1)) {
            let (a, b) = (Vec2::from(*a), Vec2::from(*b));
            let count = if near {
                (a.distance(b) / 1.75).ceil().max(1.) as usize
            } else {
                1
            };
            let mut band = |u: f32, v: f32, h: f32, k: f32, glass: bool| {
                let at = |t, height| a.lerp(b, t).extend(height).to_array();
                panel(mesh, [at(u, h), at(v, h), at(v, k), at(u, k)], glass);
            };
            band(0., 1., bottom, bottom + 0.68, false);
            band(0., 1., top - 0.36, top, false);
            for j in 0..count {
                let x = j as f32 / count as f32;
                let z = (j + 1) as f32 / count as f32;
                let y = x + 0.06 * (z - x);
                band(x, y, bottom + 0.68, top - 0.36, false);
                band(y, z, bottom + 0.68, top - 0.36, true);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::geometry::Style;

    #[test]
    fn skewed_footbridge_above_a_street_join_leaves_the_road_open() {
        // Reduced from IndyGIS footprint 198403 over South Delaware Street.
        let b = Building {
            outline: vec![
                [-583.43, 618.93],
                [-587.46, 488.17],
                [-743.78, 492.86],
                [-741.7589, 558.53925],
                [-804.38727, 560.03534],
                [-804.53, 535.45],
                [-770.95, 535.24],
                [-775.15, 407.70],
                [-898.95, 416.59],
                [-896.89, 529.11],
                [-874.25, 557.49],
                [-815.22, 555.93],
                [-814.63, 565.35],
                [-768.2369, 568.9211],
                [-768.382, 564.1077],
                [-741.6128, 563.4528],
                [-740.9, 585.61],
            ],
            holes: vec![],
            street: None,
            base: 215.45,
            layer: Default::default(),
            height: 15.,
            rise: 2.,
            colors: Default::default(),
            roof: [0.2; 3],
            seed: 0,
            style: Style::Ribbon,
        };
        let join = [-753.62672, 560.65954];
        let streets = MultiLineString(vec![
            LineString::from(vec![[-751.3974, 638.57824], join]),
            LineString::from(vec![join, [-760.69906, 329.02512]]),
        ]);
        let local = |x, y| [x as f32, y as f32];
        let link = find(&b, &streets, local).unwrap();
        assert_eq!(link.solids.len(), 2);
        assert!(
            link.solids
                .iter()
                .all(|s| !s.polygon().intersects(&streets))
        );
        let area = link
            .solids
            .iter()
            .map(|s| s.polygon().unsigned_area())
            .sum::<f64>();
        assert!((b.polygon().unsigned_area() - area - 94.47).abs() < 0.1);
        assert_eq!(link.record()["ground"].as_array().unwrap().len(), 2);
        assert!(find(&Building { height: 6., ..b }, &streets, local).is_none());
    }
}
