//! A north-up instrument in east/north metres. Markers and the image use one projection.
mod generated;

pub use generated::{LAYERS, STYLE};

pub struct Style {
    pub width: f32,
    pub height: f32,
    pub inset: f32,
    pub marker_size: f32,
    pub position_size: f32,
    pub zoom_steps: i8,
    pub north: &'static str,
    pub water: u32,
    pub position: u32,
    pub fit: &'static str,
    pub follow: &'static str,
    pub zoom_in: &'static str,
    pub zoom_out: &'static str,
    pub distance: &'static str,
    pub extent: &'static str,
}

pub struct Layer {
    pub world: &'static str,
    pub file: &'static str,
    pub span: f32,
    pub bathymetry: bool,
    pub west: f32,
    pub east: f32,
    pub north: f32,
    pub south: f32,
}

pub fn layer(world: &str) -> Option<&'static Layer> {
    LAYERS.iter().find(|layer| layer.world == world)
}

#[derive(Clone, Copy, Debug, Default)]
pub struct View {
    steps: i8,
    pub follow: bool,
}

impl View {
    pub fn zoom(&mut self, delta: i8) {
        self.steps = self
            .steps
            .saturating_add(delta)
            .clamp(-STYLE.zoom_steps, STYLE.zoom_steps);
    }

    pub fn track() -> Self {
        Self {
            steps: 0,
            follow: true,
        }
    }

    pub fn fitted(self) -> bool {
        !self.follow && self.steps == 0
    }

    fn scale(self) -> f32 {
        2_f32.powi(i32::from(self.steps))
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Projection {
    center: [f32; 2],
    size: [f32; 2],
    pub metres_per_pixel: f32,
}

impl Projection {
    pub fn new(
        points: impl Iterator<Item = [f32; 2]>,
        here: [f32; 2],
        size: [f32; 2],
        view: View,
        layer: Option<&Layer>,
    ) -> Self {
        let mut lo = here;
        let mut hi = here;
        let survey = layer
            .into_iter()
            .flat_map(|bounds| [[bounds.west, bounds.south], [bounds.east, bounds.north]]);
        for p in points.chain(survey) {
            for i in 0..2 {
                lo[i] = lo[i].min(p[i]);
                hi[i] = hi[i].max(p[i]);
            }
        }
        let mut center = here;
        let mut scale = layer.map_or(0.1, |l| l.span / size[0].max(1.));
        for i in 0..2 {
            if !view.follow {
                center[i] = (hi[i] + lo[i]) * 0.5;
                scale = scale.max((hi[i] - lo[i]) / (size[i] - 2. * STYLE.inset).max(1.));
            }
        }
        Self {
            center,
            size,
            metres_per_pixel: scale / view.scale(),
        }
    }

    pub fn project(self, [e, n]: [f32; 2]) -> [f32; 2] {
        [
            (e - self.center[0]) / self.metres_per_pixel + 0.5 * self.size[0],
            (self.center[1] - n) / self.metres_per_pixel + 0.5 * self.size[1],
        ]
    }

    pub fn extent(self) -> f32 {
        self.size[0] * self.metres_per_pixel
    }
}

/// Keep the survey point fixed. Move only the numbered tag and its leader.
pub fn labels(points: &[[f32; 2]], size: [f32; 2]) -> Vec<[f32; 2]> {
    let mut placed: Vec<[f32; 2]> = Vec::with_capacity(points.len());
    let gap = STYLE.marker_size + 2.;
    let directions = [
        [0., -1.],
        [1., 0.],
        [-1., 0.],
        [0., 1.],
        [1., -1.],
        [-1., -1.],
        [1., 1.],
        [-1., 1.],
    ];
    for &[x, y] in points {
        let mut candidates = [gap, 2. * gap, 3. * gap]
            .into_iter()
            .flat_map(|radius| directions.map(|[dx, dy]| [x + radius * dx, y + radius * dy]));
        let free = |&[u, v]: &[f32; 2]| {
            let inside = u >= gap * 0.5
                && v >= gap * 0.5
                && u <= size[0] - gap * 0.5
                && v <= size[1] - gap * 0.5;
            inside
                && placed
                    .iter()
                    .all(|&[a, b]| (u - a).hypot(v - b) >= gap - 0.1)
                && points
                    .iter()
                    .all(|&[a, b]| (u - a).hypot(v - b) >= gap * 0.65)
        };
        placed.push(candidates.find(free).unwrap_or([x, y]));
    }
    placed
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn all_layers_have_a_unique_world_and_positive_area() {
        for (i, l) in LAYERS.iter().enumerate() {
            assert!(l.east > l.west && l.north > l.south);
            assert!(LAYERS[..i].iter().all(|p| p.world != l.world));
        }
    }

    fn assert_visible([x, y]: [f32; 2], size: [f32; 2]) {
        let margin = STYLE.inset - 0.01;
        assert!((margin..=size[0] - margin).contains(&x));
        assert!((margin..=size[1] - margin).contains(&y));
    }

    #[test]
    fn fit_and_follow_keep_north_up_in_portrait_and_landscape() {
        let sites = [[-182., 105.], [36., 34.], [3., -15.], [-42., -6.5]];
        for size in [[288., 169.], [169., 288.]] {
            let map = Projection::new(sites.into_iter(), sites[1], size, View::default(), None);
            for site in sites {
                assert_visible(map.project(site), size);
            }
            let mut view = View::track();
            view.zoom(2);
            let close = Projection::new(sites.into_iter(), sites[1], size, view, None);
            assert_eq!(close.project(sites[1]), size.map(|len| len * 0.5));
            assert!(close.extent() < map.extent());
            assert!(close.project(sites[0])[1] < close.project(sites[1])[1]);
        }
    }

    #[test]
    fn fit_covers_each_complete_survey_and_zoom_preserves_its_scale() {
        for layer in LAYERS {
            for size in [[304., 200.], [180., 285.]] {
                let here = [layer.west + 1., layer.south + 1.];
                let project =
                    |view| Projection::new(std::iter::empty(), here, size, view, Some(layer));
                let mut view = View::default();
                let map = project(view);
                for point in [[layer.west, layer.south], [layer.east, layer.north]] {
                    assert_visible(map.project(point), size);
                }
                view.zoom(-1);
                assert_eq!(project(view).extent(), 2. * map.extent());
                let close = project(View::track());
                assert!((close.extent() - layer.span).abs() < 0.01);
                assert_eq!(close.project(here), size.map(|v| v * 0.5));
            }
        }
    }

    #[test]
    fn offset_tags_separate_the_island_pad_and_beach() {
        let layer = layer("RumPakStd.Worlds.Ocean.World").unwrap();
        let sites = [
            [3., -15.],
            [-42., -6.5],
            [36., 34.],
            [-182., 105.],
            [31.875, 30.25],
            [16., 18.],
        ];
        let size = [STYLE.width, STYLE.height];
        let map = Projection::new(
            sites.into_iter(),
            sites[0],
            size,
            View::default(),
            Some(layer),
        );
        let anchors = sites.map(|point| map.project(point));
        let tags = labels(&anchors, size);
        for (i, &[x, y]) in tags.iter().enumerate() {
            assert!(
                tags[..i]
                    .iter()
                    .all(|&[u, v]| (u - x).hypot(v - y) >= STYLE.marker_size)
            );
        }
        let mut view = View::track();
        view.zoom(1);
        let follow = Projection::new(sites.into_iter(), sites[0], size, view, Some(layer));
        assert_eq!(follow.extent(), layer.span * 0.5);
    }
}
