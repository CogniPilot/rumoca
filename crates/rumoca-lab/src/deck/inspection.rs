//! Logical-pixel inputs for the physics overlay. Stream order stays stable as the camera moves.
use super::instruments::{
    InspectionArrow, InspectionBox, InspectionCycle, InspectionHit, InspectionLegend,
    InspectionMarker, InspectionSpace, InspectionSphere, InspectionTag,
};

pub use InspectionLegend::Output as Legend;
pub use InspectionMarker::Output as Style;
pub use InspectionTag::Output as Label;

/// Trace all three body-local great circles. The distance to the witness is the radius.
pub fn sphere(
    [cx, cy, cz, wx, wy, wz]: [f32; 6],
    gap: f32,
    mut draw: impl FnMut([f32; 3], [f32; 3], bool),
) {
    let vertex = |station| {
        InspectionSphere::Input {
            cx,
            cy,
            cz,
            wx,
            wy,
            wz,
            gap,
            station,
        }
        .project()
    };
    let rings =
        |v: &InspectionSphere::Output| [[v.x1, v.y1, v.z1], [v.x2, v.y2, v.z2], [v.x3, v.y3, v.z3]];
    let start = vertex(0.);
    let mut previous = rings(&start);
    for i in 1..=start.count as usize {
        let next = rings(&vertex(i as f32));
        for (a, b) in previous.into_iter().zip(next) {
            draw(a, b, start.touching > 0.);
        }
        previous = next;
    }
}

pub fn solid(row: [f64; 7], mut draw: impl FnMut([f32; 3], [f32; 3])) {
    let [east, north, up, hx, hy, hz, yaw] = row.map(|v| v as f32);
    let mut edge = 0.;
    loop {
        let p = InspectionBox::Input {
            east,
            north,
            up,
            hx,
            hy,
            hz,
            yaw,
            edge,
        }
        .project();
        draw([p.ax, p.ay, p.az], [p.bx, p.by, p.bz]);
        edge += 1.;
        if edge >= p.count {
            break;
        }
    }
}

pub fn legend(width: usize, index: usize, count: usize) -> Legend {
    InspectionLegend::Input {
        width: width as f32,
        index: index as f32,
        count: count as f32,
    }
    .project()
}

pub fn label(
    [x, y]: [f32; 2],
    [width, height]: [usize; 2],
    text_width: f32,
    occupied: &[Label],
) -> Option<Label> {
    let mut index = 0.;
    loop {
        let tag = InspectionTag::Input {
            x,
            y,
            width: width as f32,
            height: height as f32,
            textWidth: text_width,
            index,
        }
        .project();
        if tag.inside > 0.
            && occupied.iter().all(|other| {
                InspectionSpace::Input {
                    x: tag.u,
                    y: tag.v,
                    w: tag.w,
                    h: tag.h,
                    u: other.u,
                    v: other.v,
                    a: other.w,
                    b: other.h,
                }
                .project()
                .clear
                    > 0.
            })
        {
            return Some(tag);
        }
        if tag.more == 0. {
            return None;
        }
        index += 1.;
    }
}

pub type Key = (&'static str, usize);

pub fn arrow([dx, dy]: [f32; 2]) -> Option<[[f32; 2]; 2]> {
    let head = InspectionArrow::Input { dx, dy }.project();
    (head.visible > 0.).then_some([[head.leftX, head.leftY], [head.rightX, head.rightY]])
}

pub fn style(row: usize, grid: bool, selected: bool, hovered: bool) -> Style {
    InspectionMarker::Input {
        row: row as f32,
        grid: u8::from(grid).into(),
        selected: u8::from(selected).into(),
        hovered: u8::from(hovered).into(),
    }
    .project()
}

pub fn tap([dx, dy]: [f32; 2]) -> bool {
    InspectionHit::Input { dx, dy, best: -1. }.project().tap > 0.
}

#[derive(Default)]
pub struct Hits {
    nearby: Vec<(Key, f32)>,
    nearest: usize,
}

impl Hits {
    pub fn push(&mut self, key: Key, [dx, dy]: [f32; 2]) -> bool {
        let best = self.nearby.get(self.nearest).map_or(-1., |p| p.1);
        let hit = InspectionHit::Input { dx, dy, best }.project();
        if hit.closer > 0. {
            self.nearest = self.nearby.len();
        }
        if hit.hit > 0. {
            self.nearby.push((key, hit.distance));
        }
        hit.hit > 0.
    }

    pub fn hover(&self) -> Option<Key> {
        self.nearby.get(self.nearest).map(|p| p.0)
    }

    pub fn pick(&self, previous: Option<Key>) -> Option<Key> {
        let best = self.nearby.get(self.nearest)?.1;
        let prior = self.nearby.iter().position(|p| Some(p.0) == previous);
        let mut pending = -1.;
        let mut picked = None;
        for (index, &(key, distance)) in self.nearby.iter().enumerate() {
            let candidate = InspectionCycle::Input {
                best,
                distance,
                index: index as f32,
                nearest: self.nearest as f32,
                previous: prior.map_or(-1., |i| i as f32),
                priorDistance: prior.map_or(-1., |i| self.nearby[i].1),
                pending,
            }
            .project();
            if candidate.take > 0. {
                picked = Some(key);
                pending = candidate.rank;
            }
        }
        picked
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn contact_wireframes_follow_the_measured_witness_and_box_yaw() {
        let mut edges = 0;
        sphere([0., 0., 0., 0., 0., -0.01], -0.1, |a, _, touching| {
            assert!(touching);
            assert!((a.into_iter().map(|v| v * v).sum::<f32>() - 0.0001).abs() < 1e-9);
            edges += 1;
        });
        assert_eq!(edges, 72);
        let mut count = 0;
        solid(
            [3., 4., 8., 2., 1., 5., std::f64::consts::FRAC_PI_2],
            |a, b| {
                for [x, y, z] in [a, b] {
                    assert!(((x - 3.).abs() - 1.).abs() < 1e-6);
                    assert!(((y - 4.).abs() - 2.).abs() < 1e-6);
                    assert_eq!((z - 8.).abs(), 5.);
                }
                count += 1;
            },
        );
        assert_eq!(count, 12);
    }

    #[test]
    fn tag_corners_and_wake_scale_fit_the_viewport() {
        let mut occupied = Vec::new();
        for (u, v) in [(129., 54.), (47., 54.), (129., 85.), (47., 85.)] {
            let area = label([120., 80.], [240, 160], 50., &occupied).unwrap();
            assert_eq!((area.u, area.v), (u, v));
            occupied.push(area);
        }
        assert!(label([120., 80.], [240, 160], 50., &occupied).is_none());
        assert!(label([3., 3.], [240, 160], 500., &[]).is_none());
        let key = legend(240, 1, 3);
        assert_eq!((key.x, key.w, key.swatch), (8., 224., 120.));
        assert_eq!(legend(16, 0, 2).visible, 0.);
    }

    #[test]
    fn overlay_projection_and_pointer_limits() {
        assert_eq!(arrow([0., 0.]), None);
        assert_eq!(arrow([2., 0.]), None);
        let [left, right] = arrow([100., 0.]).unwrap();
        assert_eq!(left, [-11., -5.28]);
        assert_eq!(right, [-11., 5.28]);
        assert!(tap([3., 4.]));
        assert!(!tap([0., 6.]));
        assert_eq!(style(1, false, false, false).radius, 2.35);
        assert_eq!(style(1, false, false, false).stripe, 1.);
        assert_eq!(style(1, true, false, true).stripe, 0.);
        assert_eq!(style(0, false, true, false).radius, 5.);
        assert_eq!(style(0, false, true, false).edge, 1.);
    }

    #[test]
    fn nearest_then_each_other_joint_then_clear() {
        let mut hits = Hits::default();
        let key = |i| ("Joint", i);
        for (i, dx) in [3., 0., 0., 4.].into_iter().enumerate() {
            assert!(hits.push(key(i), [dx, 0.]));
        }
        assert!(!hits.push(key(4), [14., 0.]));
        assert_eq!(hits.hover(), Some(key(1)));
        assert_eq!(hits.pick(None), Some(key(1)));
        assert_eq!(hits.pick(Some(key(1))), Some(key(0)));
        assert_eq!(hits.pick(Some(key(0))), Some(key(2)));
        assert_eq!(hits.pick(Some(key(2))), None);
        assert_eq!(hits.pick(Some(key(3))), Some(key(1)));
    }
}
