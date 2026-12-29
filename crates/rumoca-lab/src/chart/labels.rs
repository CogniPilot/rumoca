//! Roster traversal for the Modelica chart projections, shared by native and Wasm.
use crate::deck::{
    TRACK_LABEL, TRACK_SYMBOL,
    instruments::{MapBox, MapScore, MapTrack},
};

type Pixel = [f32; 2];

/// Projected centres in seat order. Keep empty entries so a lost track never
/// assigns its callsign or group to another aircraft.
pub fn track_labels(points: &[Option<Pixel>], size: Pixel) -> Vec<Option<Pixel>> {
    let mut placed = Vec::with_capacity(points.len());
    for point in points {
        let next = point.and_then(|p| track_site(p, size, points, &placed));
        placed.push(next);
    }
    placed
}

fn track_site(
    [x, y]: Pixel,
    [width, height]: Pixel,
    points: &[Option<Pixel>],
    placed: &[Option<Pixel>],
) -> Option<Pixel> {
    let mut label = None;
    let mut best = f32::MAX;
    for index in 0.. {
        let site = MapTrack::Input {
            x,
            y,
            width,
            height,
            best,
            symbolSize: TRACK_SYMBOL,
            labelWidth: TRACK_LABEL[0],
            labelHeight: TRACK_LABEL[1],
            count: points.len() as f32,
            index: index as f32,
        }
        .project();
        if site.visible <= 0. || site.valid <= 0. {
            break;
        }
        let overlaps = |others: &[Option<Pixel>], dx, dy| {
            others.iter().flatten().any(|&[a, b]| {
                MapBox::Input {
                    u: site.u,
                    v: site.v,
                    a,
                    b,
                    dx,
                    dy,
                    inclusive: 0.,
                }
                .project()
                .overlap
                    > 0.
            })
        };
        let score = MapScore::Input {
            width,
            height,
            best,
            lead: site.lead,
            marker: u8::from(overlaps(points, site.markerX, site.markerY)).into(),
            label: u8::from(overlaps(placed, site.labelX, site.labelY)).into(),
        }
        .project();
        if score.selectSite > 0. {
            best = score.cost;
            label = Some([site.u, site.v]);
        }
    }
    label
}

#[cfg(all(feature = "scene", target_arch = "wasm32"))]
mod browser {
    use super::{Pixel, track_labels};
    use crate::chart::{Axis, place_labels, place_landmark};
    use wasm_bindgen::prelude::*;

    #[derive(serde::Deserialize)]
    struct Chart {
        size: Pixel,
        axes: Vec<Axis>,
        points: Vec<Pixel>,
        own: Pixel,
        names: Vec<(Pixel, String)>,
        tracks: Vec<Option<Pixel>>,
    }

    #[wasm_bindgen(js_name = chartLabels)]
    pub fn chart_labels(input: JsValue) -> Result<JsValue, JsError> {
        let c: Chart = serde_wasm_bindgen::from_value(input)?;
        let tags = place_labels(&c.points, c.size, &c.axes);
        let landmarks: Vec<_> = c
            .names
            .iter()
            .map(|(point, label)| place_landmark(*point, label, c.size, &c.axes, &tags, c.own))
            .collect();
        let captions = track_labels(&c.tracks, c.size);
        Ok(serde_wasm_bindgen::to_value(&(tags, landmarks, captions))?)
    }
}
