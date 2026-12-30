//! A north-up instrument in east/north metres. Markers and the image use one projection.
mod labels;
mod layers;
mod points;
pub use labels::track_labels;
pub use layers::{ChartImage, LAYERS, Landmark, Layer, RADIO_GENRES, Runway, STYLE, Style, layer};
pub use points::Symbol;
pub(crate) use points::{Plot, Point};

use crate::deck::instruments::{
    MapBounds, MapBox, MapCircle, MapClearance, MapFootprint, MapFrame, MapGesture, MapLine,
    MapMotion, MapName, MapScope, MapScreen, MapSize, MapTag, MapWorld, MapZoom,
};

pub use MapLine::Output as Leader;
pub use MapSize::Output as Dimensions;

pub fn leader([x, y]: [f32; 2], [u, v]: [f32; 2]) -> Leader {
    MapLine::Input { x, y, u, v }.project()
}

pub fn dragged([dx, dy]: [f32; 2]) -> bool {
    MapGesture::Input { dx, dy, wheel: 0. }.project().dragged > 0.
}

#[derive(Clone, Copy, Debug, Default)]
pub struct View {
    steps: i8,
    pub follow: bool,
    anchor: Option<([f32; 2], f32)>,
}

impl View {
    fn scope(self, show_spawns: bool, count: usize, tracks: usize) -> MapScope::Output {
        MapScope::Input {
            showSpawns: u8::from(show_spawns).into(),
            spawnCount: count as f32,
            trackCount: tracks as f32,
            follow: u8::from(self.follow).into(),
            base: self.anchor.map_or(0., |(_, base)| base),
        }
        .project()
    }

    pub fn tag_count(self, show_spawns: bool, count: usize) -> usize {
        self.scope(show_spawns, count, 0).tagCount as usize
    }

    pub fn zoom(&mut self, delta: i8) {
        self.steps = MapZoom::Input {
            prior: self.steps.into(),
            delta: delta.into(),
            limit: STYLE.zoom_steps.into(),
        }
        .project()
        .steps as i8;
    }

    pub fn wheel(&mut self, map: Projection, pointer: [f32; 2], wheel: f32) {
        let delta = MapGesture::Input {
            dx: 0.,
            dy: 0.,
            wheel,
        }
        .project()
        .step;
        if delta != 0. {
            self.motion(map, pointer, pointer, delta);
        }
    }

    pub fn track() -> Self {
        Self {
            steps: 0,
            follow: true,
            anchor: None,
        }
    }

    pub fn fitted(self) -> bool {
        self.scope(true, 0, 0).fitTracks > 0. && self.steps == 0
    }

    pub fn pan(&mut self, map: Projection, delta: [f32; 2]) {
        self.motion(map, [0.; 2], delta, 0.);
    }

    fn motion(
        &mut self,
        map: Projection,
        [from_x, from_y]: [f32; 2],
        [to_x, to_y]: [f32; 2],
        delta: f32,
    ) {
        let [width, height] = map.size;
        let next = MapMotion::Input {
            fromX: from_x,
            fromY: from_y,
            toX: to_x,
            toY: to_y,
            width,
            height,
            prior: self.steps.into(),
            delta,
            limit: STYLE.zoom_steps.into(),
            scale: map.metres_per_pixel,
            centerEast: map.center[0],
            centerNorth: map.center[1],
        }
        .project();
        self.steps = next.steps as i8;
        self.follow = false;
        self.anchor = Some(([next.east, next.north], next.base));
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Projection {
    center: [f32; 2],
    size: [f32; 2],
    pub metres_per_pixel: f32,
    runways: &'static [Runway],
    here: [f32; 2],
}

impl Projection {
    /// Axis-aligned bounds of a square moving map with a rotating chart.
    pub fn moving_map(center: [f32; 2], radius: f32, heading: f32) -> Self {
        let bounds = MapFootprint::Input {
            east: 0.,
            north: 0.,
            halfWidth: radius,
            halfHeight: radius,
            angle: heading,
        }
        .project();
        Self {
            center,
            size: [bounds.right - bounds.west, bounds.top - bounds.south],
            metres_per_pixel: 1.,
            runways: &[],
            here: center,
        }
    }

    pub fn new(
        points: impl Iterator<Item = [f32; 2]>,
        here: [f32; 2],
        size: [f32; 2],
        view: View,
        layer: Option<&Layer>,
    ) -> Self {
        Self::with_tracks(points, here, size, view, layer, &[], true)
    }

    /// Keep inactive seats in roster order but exclude them from the fitted bounds.
    pub fn with_tracks(
        points: impl Iterator<Item = [f32; 2]>,
        here: [f32; 2],
        size: [f32; 2],
        view: View,
        layer: Option<&Layer>,
        tracks: &[Option<[f32; 2]>],
        show_spawns: bool,
    ) -> Self {
        let [width, height] = size;
        let (focus, base) = view.anchor.unwrap_or((here, 0.));
        let active = tracks.iter().flatten().copied();
        let scope = view.scope(show_spawns, 0, active.clone().count());
        let survey = layer
            .into_iter()
            .flat_map(|l| [[l.west, l.south], [l.east, l.north]]);
        let mut extent = active.take_while(|_| scope.fitTracks > 0.).chain(
            points
                .chain([here])
                .chain(survey)
                .take_while(|_| scope.fitSurvey > 0.),
        );
        let [mut west, mut south] = extent.next().unwrap_or(here);
        let [mut east, mut north] = [west, south];
        for [e, n] in extent {
            let bounds = MapBounds::Input {
                west,
                south,
                east,
                north,
                e,
                n,
            }
            .project();
            [west, south, east, north] = [bounds.left, bounds.bottom, bounds.right, bounds.top];
        }
        let frame = MapFrame::Input {
            west,
            south,
            east,
            north,
            width,
            height,
            base,
            inset: STYLE.inset,
            span: layer.map_or(0., |l| l.span),
            follow: u8::from(view.follow).into(),
            steps: view.steps.into(),
            focusEast: focus[0],
            focusNorth: focus[1],
        }
        .project();
        Self {
            center: [frame.centerEast, frame.centerNorth],
            size,
            metres_per_pixel: frame.scale,
            runways: layer.map_or(&[], |l| l.runways),
            here,
        }
    }

    pub fn unproject(self, [x, y]: [f32; 2]) -> [f32; 2] {
        let [width, height] = self.size;
        let p = MapWorld::Input {
            x,
            y,
            width,
            height,
            centerEast: self.center[0],
            centerNorth: self.center[1],
            scale: self.metres_per_pixel,
        }
        .project();
        [p.east, p.north]
    }

    pub fn project(self, [east, north]: [f32; 2]) -> [f32; 2] {
        let [width, height] = self.size;
        let p = MapScreen::Input {
            east,
            north,
            width,
            height,
            centerEast: self.center[0],
            centerNorth: self.center[1],
            scale: self.metres_per_pixel,
        }
        .project();
        [p.x, p.y]
    }

    pub fn dimensions(self) -> Dimensions {
        MapSize::Input {
            width: self.size[0],
            height: self.size[1],
            scale: self.metres_per_pixel,
        }
        .project()
    }

    /// Return the visible survey images in decreasing resolution order.
    pub fn visible_images(self, layer: &Layer) -> impl Iterator<Item = ChartImage> + '_ {
        let [w, h] = self.size;
        layer
            .images()
            .scan(false, move |covered, image| {
                if *covered {
                    return None;
                }
                let [x, y] = self.project([image.west, image.north]);
                let [right, bottom] = self.project([image.east, image.south]);
                *covered = x <= 0. && y <= 0. && right >= w && bottom >= h;
                Some((x < w && y < h && right > 0. && bottom > 0.).then_some(image))
            })
            .flatten()
    }

    fn axes(self) -> Vec<Axis> {
        self.runways
            .iter()
            .map(|strip| {
                let runway = strip.axis(self.dimensions().pixels);
                let [east, north, ..] = strip.pavement;
                Axis {
                    pavement: [
                        self.project([east as f32, north as f32]),
                        self.project([runway.endEast, runway.endNorth]),
                    ],
                    dx: runway.dx,
                    dy: runway.dy,
                    width: runway.width,
                }
            })
            .collect()
    }

    pub fn labels(self, points: &[[f32; 2]]) -> Vec<[f32; 2]> {
        place_labels(points, self.size, &self.axes())
    }

    pub fn landmark(self, mark: &Landmark, tags: &[[f32; 2]]) -> Option<[f32; 2]> {
        place_landmark(
            self.project([mark.east, mark.north]),
            mark.label,
            self.size,
            &self.axes(),
            tags,
            self.project(self.here),
        )
    }

    pub fn extent(self) -> f32 {
        self.dimensions().extent
    }
}

fn place_landmark(
    [x, y]: [f32; 2],
    label: &str,
    [width, height]: [f32; 2],
    axes: &[Axis],
    tags: &[[f32; 2]],
    own: [f32; 2],
) -> Option<[f32; 2]> {
    let letters = label.chars().count() as f32;
    for index in 0.. {
        let site = MapName::Input {
            x,
            y,
            width,
            height,
            marker: STYLE.marker_size,
            letters,
            index: index as f32,
        }
        .project();
        let u = site.u;
        let v = site.v;
        if site.inside > 0.
            && clear(axes, u, v, site.half)
            && !tags.iter().chain([&own]).any(|&[a, b]| {
                MapBox::Input {
                    u,
                    v,
                    a,
                    b,
                    dx: site.dx,
                    dy: site.dy,
                    inclusive: 1.,
                }
                .project()
                .overlap
                    > 0.
            })
        {
            return Some([u, v]);
        }
        if site.more <= 0. {
            break;
        }
    }
    None
}

#[derive(serde::Deserialize)]
struct Axis {
    pavement: [[f32; 2]; 2],
    dx: f32,
    dy: f32,
    width: f32,
}

fn clear(axes: &[Axis], x: f32, y: f32, radius: f32) -> bool {
    axes.iter().all(|axis| {
        MapClearance::Input {
            x,
            y,
            radius,
            ax: axis.pavement[0][0],
            ay: axis.pavement[0][1],
            bx: axis.pavement[1][0],
            by: axis.pavement[1][1],
            dx: axis.dx,
            dy: axis.dy,
            width: axis.width,
        }
        .project()
        .clear
            > 0.
    })
}

/// Keep the survey point fixed. Move only the numbered tag and its leader.
pub fn labels(points: &[[f32; 2]], size: [f32; 2]) -> Vec<[f32; 2]> {
    place_labels(points, size, &[])
}

fn place_labels(points: &[[f32; 2]], [width, height]: [f32; 2], axes: &[Axis]) -> Vec<[f32; 2]> {
    let mut placed = Vec::with_capacity(points.len());
    for &[x, y] in points {
        for index in 0.. {
            let site = MapTag::Input {
                x,
                y,
                width,
                height,
                marker: STYLE.marker_size,
                index: index as f32,
            }
            .project();
            let u = site.u;
            let v = site.v;
            let free = |others: &[[f32; 2]], radius| {
                others
                    .iter()
                    .all(|&[a, b]| MapCircle::Input { u, v, a, b, radius }.project().clear > 0.)
            };
            if site.inside > 0.
                && clear(axes, u, v, site.radius)
                && free(&placed, site.nearTag)
                && free(points, site.nearPoint)
            {
                placed.push([u, v]);
                break;
            }
            if site.more <= 0. {
                placed.push([x, y]);
                break;
            }
        }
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

    #[test]
    fn wide_charts_load_only_the_survey_images_inside_the_frame() {
        let l = layer("RumPakStd.Worlds.PurdueAirport.World").unwrap();
        let sources = |east: f32, half_size: f32| {
            let map = Projection {
                center: [east, 0.],
                size: [512.; 2],
                metres_per_pixel: half_size / 256.,
                runways: &[],
                here: [east, 0.],
            };
            map.visible_images(l).map(|p| p.file).collect::<Vec<_>>()
        };
        assert_eq!(sources(0., 5556.), ["chart.jpg"]);
        assert_eq!(sources(0., 18520.), ["chart.jpg", "lafayette.jpg"]);
        assert_eq!(sources(31000., 5556.), ["lafayette.jpg"]);
        assert_eq!(sources(90000., 5556.), ["midwest.png"]);
        assert_eq!(
            sources(0., 148160.),
            ["chart.jpg", "lafayette.jpg", "midwest.png"]
        );
        assert!(sources(405000., 5556.).is_empty());
        for world in LAYERS {
            let mut inner = world.images().next().unwrap();
            for &outer in world.backdrops {
                assert!(outer.west <= inner.west && outer.east >= inner.east);
                assert!(outer.south <= inner.south && outer.north >= inner.north);
                inner = outer;
            }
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
    fn drag_locks_the_chart_to_world_coordinates_until_fit_or_follow() {
        let project =
            |view, here| Projection::new(std::iter::empty(), here, [300., 200.], view, None);
        let mut view = View::track();
        view.zoom(1);
        let point = [21., 48.];
        let map = project(view, point);
        view.pan(map, [30., -20.]);
        assert!(!view.follow && !view.fitted());
        let moved = project(view, [40., 22.]);
        assert_eq!(moved.project(point), [180., 80.]);
        assert_eq!(moved.unproject([180., 80.]), point);
        view.zoom(-1);
        assert_eq!(project(view, [0., 0.]).project(point), [165., 90.]);
        assert_eq!(project(View::track(), point).project(point), [150., 100.]);
        assert!(View::default().fitted());
    }

    #[test]
    fn wheel_zoom_keeps_the_pointer_stationary_and_respects_the_drag_threshold() {
        assert!(!dragged([3., 4.]));
        assert!(dragged([3., 4.1]));
        let mut view = View::track();
        let chart =
            |view| Projection::new(std::iter::empty(), [21., 48.], [300., 200.], view, None);
        let before = chart(view);
        let pin = [180., 80.];
        let point = before.unproject(pin);
        view.wheel(before, pin, 120.);
        assert!(!view.follow);
        assert_eq!(chart(view).project(point), pin);
        assert_eq!(chart(view).metres_per_pixel * 2., before.metres_per_pixel);
        view.wheel(chart(view), pin, -1.);
        assert_eq!(chart(view).project(point), pin);
        view.zoom(i8::MAX);
        assert_eq!(view.steps, STYLE.zoom_steps);
    }

    #[test]
    fn track_fit_ignores_inactive_seats_and_restores_the_survey() {
        let survey = layer("RumPakStd.Worlds.PurdueAirport.World").unwrap();
        let site = [36_000., 8000.];
        let size = [304., 200.];
        let view = |tracks: &[Option<[f32; 2]>], show| {
            Projection::with_tracks(
                [site].into_iter(),
                site,
                size,
                View::default(),
                Some(survey),
                tracks,
                show,
            )
        };
        let active = [Some([-2580., -85.]), None, Some([2830., 120.])];
        let fit = view(&active, false);
        assert_eq!(fit.center, [125., 17.5]);
        assert_eq!(
            fit.dimensions().rounded,
            (304. * 5410. / (304. - 2. * STYLE.inset)).round()
        );
        assert!(view(&active, true).extent() >= survey.east - survey.west);
        assert_eq!(view(&[None], false).center, view(&[], true).center);
        assert_eq!(view(&[None], false).extent(), view(&[], true).extent());
    }

    #[test]
    fn clipped_callsigns_finish_both_sides_and_preserve_seat_order() {
        let points = [
            [97., 78.],
            [118., 41.],
            [67., 56.],
            [101., 92.],
            [33., 33.],
            [8., 31.],
            [161., 65.],
            [112., 50.],
        ]
        .map(Some);
        let names = track_labels(&points, [180., 110.]);
        assert_eq!(names[2], Some([30., 100.5]));
        assert_eq!(names[4], Some([33., 9.5]));
        let sparse = track_labels(&[None, Some([-1., 50.]), points[0]], [304., 200.]);
        assert!(matches!(sparse.as_slice(), [None, None, Some(_)]));
    }

    #[test]
    fn hidden_spawn_tags_leave_landmark_positions_available() {
        let view = View {
            anchor: Some(([0.; 2], 1.)),
            ..View::default()
        };
        let here = [80., 60.];
        let map = Projection::new(std::iter::empty(), here, [300., 200.], view, None);
        let anchors = [map.project([0., -40.])];
        let mark = Landmark {
            east: 0.,
            north: 0.,
            label: "AB",
        };
        let label = |visible| {
            let tags = map.labels(&anchors[..view.tag_count(visible, anchors.len())]);
            map.landmark(&mark, &tags)
        };
        assert_eq!(label(true), Some([150., 80.]));
        assert_eq!(label(false), Some([150., 120.]));
    }

    #[test]
    fn spawn_and_landmark_labels_clear_the_runway_and_vehicle() {
        let map = Projection {
            center: [0.; 2],
            size: [300., 200.],
            metres_per_pixel: 1.,
            here: [0., -20.],
            runways: &[Runway {
                ends: ["09", "27"],
                edges: "",
                approach: ["", ""],
                pavement: [-50., 20., 0., 100., 8.],
                inset: [0.; 2],
            }],
        };
        let tags = map.labels(&[[150., 100.]]);
        assert_eq!(tags, [[170., 100.]]);
        let mark = Landmark {
            east: 0.,
            north: 0.,
            label: "AB",
        };
        // Directly below is ownship, directly above is the runway.
        assert_eq!(map.landmark(&mark, &tags), Some([150., 60.]));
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
