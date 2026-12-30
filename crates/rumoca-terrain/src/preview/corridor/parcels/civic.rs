//! Match a courthouse use to its entire mapped civic plan before page clipping.
use super::{Chart, Way, hints, ring};
use crate::rules::{court_contacts, court_mapped};
use geo::{Area, Contains, MinimumRotatedRect, Point, Polygon, Validation};

pub(super) struct Court {
    pub(super) id: u64,
    pub(super) profile: [f32; 2],
    footprint: Polygon,
    part_area: f64,
}

impl Court {
    pub(super) fn fit(chart: Chart, way: &Way) -> Option<Self> {
        let court = ["building", "amenity"]
            .iter()
            .any(|&tag| way.tags.get(tag).is_some_and(|value| value == "courthouse"));
        if !court || !(4..=8193).contains(&way.geometry.len()) {
            return None;
        }
        let exterior = ring(chart, way);
        if exterior.0.first() != exterior.0.last() {
            return None;
        }
        let footprint = Polygon::new(exterior, vec![]);
        if !footprint.is_valid() {
            return None;
        }
        let bounds = footprint.minimum_rotated_rect()?;
        let mut lengths = bounds.exterior().lines().map(|l| l.dx().hypot(l.dy()));
        let [measured, levels, roof] = hints(way);
        let [enabled, height, rise, part_area] = court_mapped::evaluate([
            lengths.next()?,
            lengths.next()?,
            footprint.unsigned_area(),
            measured,
            levels,
            roof,
        ]);
        (enabled > 0.).then_some(Self {
            id: way.id,
            profile: [height as f32, rise as f32],
            footprint,
            part_area,
        })
    }

    // Vector tiles can encode each cupola and the main drum as an extra
    // extrusion. The civic mesh already includes those structures.
    pub(super) fn includes(&self, area: f64, centre: Point) -> bool {
        area <= self.part_area && self.footprint.contains(&centre)
    }
}

pub(super) fn obstacles(rows: &mut Vec<[f32; 7]>, rect: [f32; 7], base: f32, profile: [f32; 2]) {
    let [x, y, _, w, d, _, yaw] = rect.map(f64::from);
    let [height, rise] = profile.map(f64::from);
    let bounds = |i| court_contacts::evaluate([2. * w, 2. * d, height, rise, i]);
    for i in 1..=bounds(0.)[0] as usize {
        let [_, dx, dy, low, high] = bounds(i as f64);
        rows.push(
            [
                x,
                y,
                f64::from(base) + (low + high) / 2.,
                dx,
                dy,
                (high - low) / 2.,
                yaw,
            ]
            .map(|v| v as f32),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::super::{Context, Pavement};
    use super::*;
    use geo::MultiLineString;
    use serde_json::json;

    #[test]
    fn recessed_court_replaces_clock_extrusions_but_retains_neighbours() {
        let way = |id: u64, tags: serde_json::Value, points: &[[i32; 2]]| {
            let geometry: Vec<_> = points
                .iter()
                .map(|[x, y]| {
                    json!({
                        "lat":f64::from(*y)*9e-6,"lon":f64::from(*x)*9e-6
                    })
                })
                .collect();
            json!({"type":"way","id":id,"tags":tags,"geometry":geometry})
        };
        let roof = [
            [-26, -13],
            [-13, -13],
            [-13, -26],
            [13, -26],
            [13, -13],
            [26, -13],
            [26, 13],
            [13, 13],
            [13, 26],
            [-13, 26],
            [-13, 13],
            [-26, 13],
            [-26, -13],
        ];
        let hall = way(
            4,
            json!({"building":"yes","amenity":"courthouse","height":"22"}),
            &roof,
        );
        let drum = way(
            7,
            json!({"building":"yes","height":"28"}),
            &[[-6, -6], [6, -6], [6, 6], [-6, 6], [-6, -6]],
        );
        let shop = way(
            8,
            json!({"building":"yes"}),
            &[[18, 18], [24, 18], [24, 24], [18, 24], [18, 18]],
        );
        let context = Context {
            chart: Chart::new(0., 0.),
            heights: None,
            pavement: Pavement::default(),
            streets: MultiLineString(vec![]),
        };
        let map = serde_json::from_value(json!({"elements":[drum,hall,shop]})).unwrap();
        let inputs = context.generate(map).unwrap();
        assert_eq!(inputs.len(), 2);
        let profile = inputs.iter().find_map(|p| p.court).unwrap();
        assert!((profile[0] - profile[1] - 22.).abs() < 0.001);
        let mut boxes = vec![];
        obstacles(&mut boxes, [0., 0., 0., 26., 26., 0., 0.], 155., profile);
        assert!(boxes[0][3] > boxes[1][3]);
        let end = boxes.last().unwrap();
        assert!((end[2] + end[5] - 155. - profile[0]).abs() < 0.001);
    }

    #[test]
    fn plain_or_flat_roofed_administration_buildings_do_not_acquire_domes() {
        for input in [
            [52., 52., 2704., 22., 0., -1.],
            [52., 52., 2050., 22., 0., 0.],
            [88., 36., 2400., 22., 0., -1.],
        ] {
            assert_eq!(court_mapped::evaluate(input)[0], 0.);
        }
    }
}
