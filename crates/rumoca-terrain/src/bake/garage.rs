//! Measure a clear deck and choose a terrain entrance for a mapped parking structure.
use super::tiers;
use crate::{
    Survey,
    geometry::garage::Frame,
    ground,
    rules::{garage_fit, garage_mapped},
};
use geo::{Contains, Coord, Intersects, MapCoords, MinimumRotatedRect, Polygon, Rect, Simplify};
use glam::DVec2;
use serde::Serialize;

#[derive(Serialize)]
pub(super) struct Garage {
    origin: [f64; 3],
    along: [f64; 2],
    length: f64,
    span: f64,
    height: f64,
}

// Candidate walls lie just inside a mapped wall or the back of a recess.
// Test the entire rectangle, since corner tests alone miss central notches.
fn intervals(mut cuts: Vec<f64>) -> Vec<(f64, f64)> {
    cuts.sort_unstable_by(f64::total_cmp);
    cuts.dedup_by(|a, b| (*a - *b).abs() < 0.001);
    let mut spans = Vec::new();
    for (i, &a) in cuts.iter().enumerate() {
        for &b in &cuts[i + 1..] {
            if b - a > 0.6 {
                spans.push((a + 0.30, b - 0.30));
            }
        }
    }
    spans.sort_by(|(a, b), (c, d)| (d - c).total_cmp(&(b - a)));
    spans
}

struct Deck {
    origin: DVec2,
    along: DVec2,
    length: f64,
    span: f64,
}

fn inscribed(poly: &Polygon) -> Option<Deck> {
    let along = poly
        .minimum_rotated_rect()?
        .exterior()
        .lines()
        .map(|l| DVec2::new(l.dx(), l.dy()))
        .max_by(|a, b| a.length_squared().total_cmp(&b.length_squared()))?
        .try_normalize()?;
    let aligned = poly.map_coords(|Coord { x, y }| {
        let p = DVec2::new(x, y);
        Coord {
            x: along.dot(p),
            y: along.perp_dot(p),
        }
    });
    let wall = &aligned.exterior().0;
    let lengths = intervals(wall.iter().map(|p| p.x).collect());
    let widths = intervals(wall.iter().map(|p| p.y).collect());
    let mut best = 0.;
    let mut deck = None;
    for (x, x1) in lengths {
        for &(y, y1) in &widths {
            let area = (x1 - x) * (y1 - y);
            if area <= best {
                break;
            }
            if !aligned.contains(&Rect::new([x, y], [x1, y1]).to_polygon()) {
                continue;
            }
            deck = Some(Deck {
                origin: along * x + along.perp() * y,
                along,
                length: x1 - x,
                span: y1 - y,
            });
            best = area;
            break;
        }
    }
    deck
}

impl Deck {
    fn point(&self, x: f64, y: f64) -> DVec2 {
        self.origin + self.along * x + self.along.perp() * y
    }

    fn reversed(&self) -> Self {
        Self {
            origin: self.point(self.length, self.span),
            along: -self.along,
            ..*self
        }
    }

    fn entrance(&self, survey: &Survey, index: usize) -> Option<f64> {
        let [w, s, e, n] = survey.site.bounds;
        let center = DVec2::new(w + e, s + n) * 0.5;
        let map = |x, y| center + self.point(x, y) / survey.site.scale();
        let mid = self.span * 0.5;
        let approach = Rect::new([-12., mid - 10.], [0., mid])
            .to_polygon()
            .map_coords(|Coord { x, y }| map(x, y).to_array().into());
        if survey
            .footprints
            .shapes
            .iter()
            .enumerate()
            .any(|(i, b)| i != index && approach.intersects(b))
        {
            return None;
        }
        let p = map(0., mid - 6.);
        let [u, v] = survey.site.uv(p.x, p.y);
        Some(f64::from(ground::elevation(&survey.grid, u, v).ok()?) + 0.3)
    }
}

/// Fit an aisle entirely inside a mapped roof. Choose the entrance with the
/// smaller climb from street grade and keep a single floor across the site.
pub(crate) fn mapped(
    poly: &Polygon,
    height: f64,
    levels: f64,
    elevation: impl Fn(f64, f64) -> f64,
) -> Option<Frame> {
    // Bound the rectangle search for densely digitized or non-rectilinear walls.
    let outline = poly.simplify(0.35);
    if outline.exterior().0.len() > 64 {
        return None;
    }
    let deck = inscribed(&outline)?;
    let mut low = f64::INFINITY;
    let mut high = f64::NEG_INFINITY;
    let sample = |p: DVec2| elevation(p.x, p.y);
    for x in 0..=4 {
        for y in 0..=4 {
            let h = sample(deck.point(x as f64 * deck.length / 4., y as f64 * deck.span / 4.));
            low = low.min(h);
            high = high.max(h);
        }
    }
    [deck.reversed(), deck]
        .into_iter()
        .filter_map(|d| {
            let street = sample(d.point(-9., d.span / 2. - 6.));
            let [height, floor, road] =
                garage_mapped::evaluate([d.length, d.span, height, levels, low, high, street]);
            let frame = Frame {
                origin: d.origin.extend(floor).to_array(),
                along: d.along.to_array(),
                length: d.length,
                span: d.span,
                height,
                road,
            };
            frame.plan().ok().map(|_| frame)
        })
        .min_by(|a, b| a.road.abs().total_cmp(&b.road.abs()))
}

pub(super) fn measure(survey: &Survey, index: usize, poly: &Polygon) -> Option<Garage> {
    let initial = inscribed(poly)?;
    let (floor, deck) = [initial.reversed(), initial]
        .into_iter()
        .filter_map(|d| Some((d.entrance(survey, index)?, d)))
        .min_by(|a, b| a.0.total_cmp(&b.0))?;
    let area = Rect::new([0., 0.], [deck.length, deck.span])
        .to_polygon()
        .map_coords(|Coord { x, y }| deck.point(x, y).to_array().into());
    // A single stair or elevator headhouse is not the driveable roof.
    let (_, mut samples) = tiers::samples(&survey.site, &survey.grid, &area, floor, 0.0..f64::MAX);
    if samples.is_empty() {
        return None;
    }
    let median = samples.len() / 2;
    let (_, middle, _) = samples.select_nth_unstable_by(median, |a, b| a.1.total_cmp(&b.1));
    let height = middle.1;
    let [enabled] = garage_fit::evaluate([deck.length, deck.span, height]);
    (enabled > 0.).then_some(Garage {
        origin: deck.origin.extend(floor).to_array(),
        along: deck.along.to_array(),
        length: deck.length,
        span: deck.span,
        height,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Grid, Photo, Site, sites};

    #[test]
    fn wrapped_deck_enters_from_open_end_and_ignores_tall_rooftop_equipment() {
        let building = Polygon::new(
            vec![
                [-40., -16.],
                [40., -16.],
                [40., 16.],
                [5., 16.],
                [5., 12.],
                [-5., 12.],
                [-5., 16.],
                [-40., 16.],
                [-40., -16.],
            ]
            .into(),
            vec![],
        );
        let wall = Rect::new([40., -18.], [49., 18.]).to_polygon();
        let mut survey = Survey {
            site: Site {
                bounds: [-64., -64., 64., 64.],
                ..sites::TAPAWINGO
            },
            grid: Grid {
                width: 128,
                height: 128,
                ground: vec![162.; 128 * 128],
                surface: vec![12.; 128 * 128],
            },
            photo: Photo::default(),
            footprints: sites::Footprints {
                shapes: vec![building.clone(), wall],
                ids: vec![],
                uses: vec![],
            },
            data: vec![],
        };
        survey.grid.surface[64 * 128 + 64] = 35.;
        let g = measure(&survey, 0, &building).unwrap();
        assert!(g.along[0] > 0.99 && g.origin[0] < -39.);
        assert!((g.span - 27.4).abs() < 1e-3 && (g.length - 79.4).abs() < 1e-3);
        assert!((g.height + g.origin[2] - 174.).abs() < 1e-3);
        survey.grid.surface.fill(4.);
        assert!(measure(&survey, 0, &building).is_none());
    }
}
