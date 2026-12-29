//! Display geometry from the committed scene poses. No sensor input.
use super::{Aircraft, Point};
use serde::Serialize;

#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod offset {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/traffic/generated/scene_offset.rs"));
}

#[derive(Clone, Copy, Debug, Serialize)]
pub struct Contact {
    pub distance: f64,
    pub east: f64,
    pub north: f64,
    #[serde(skip)]
    pub up: f64,
    #[serde(skip)]
    pub horizontal: f64,
    #[serde(skip)]
    pub facing: f64,
    #[serde(skip)]
    pub body: Point,
}

impl Aircraft {
    pub fn contact(self, point: Point) -> Result<Contact, String> {
        let [x, y, z] = self.position;
        let [east, north, up] = point;
        let input = [
            x,
            y,
            z,
            self.heading,
            self.pitch,
            self.bank,
            east,
            north,
            up,
        ];
        let mut data = [0.; offset::Y_LEN];
        offset::refresh_algebraics(0., &mut data, &input).map_err(|_| "Invalid scene offset")?;
        let get = |name| data[offset::y_slot(name).expect("SceneOffset output")];
        Ok(Contact {
            distance: get("distance"),
            east: get("east"),
            north: get("north"),
            up: get("up"),
            horizontal: get("horizontal"),
            facing: get("facing"),
            body: ["forward", "left", "vertical"].map(get),
        })
    }
}

#[test]
fn contact_uses_the_viewer_origin_and_orientation() {
    let eye = Aircraft {
        position: [850., -542., 1050.],
        heading: 0.82,
        pitch: -0.22,
        bank: 1.32,
        ..Default::default()
    };
    let relative = [35., -12., 4.];
    let contact = eye.contact(eye.attachment(relative)).unwrap();
    for (actual, want) in contact.body.into_iter().zip(relative) {
        assert!((actual - want).abs() < 1e-9);
    }
    assert!((contact.distance - 1385_f64.sqrt()).abs() < 1e-9);
    assert_eq!(eye.contact(eye.position).unwrap().distance, 0.);
}
