//! Compare each placed frame to its own background so an occluded model fails.
use super::{Catalog, Picker, Screen, placements::Placement, view::Subject};
use bevy::{
    prelude::*,
    render::view::screenshot::{Screenshot, ScreenshotCaptured},
};
use std::{
    collections::VecDeque,
    path::PathBuf,
    time::{Duration, Instant},
};

#[derive(Resource)]
pub(super) struct Check {
    out: PathBuf,
    cases: VecDeque<Placement>,
    failed: usize,
    passed: usize,
    stable: u8,
    started: Instant,
    pending: bool,
    empty: Option<Vec<u8>>,
    done: bool,
}

impl Check {
    pub fn new(
        out: PathBuf,
        catalog: &mut Catalog,
        restrict_world: bool,
        restrict_point: bool,
        picker: &mut Picker,
    ) -> rumoca_lab_bevy::Result<Self> {
        if picker.fleet.is_some() {
            return Err("Placement checks are local only".into());
        }
        std::fs::create_dir_all(&out)?;
        let cases = catalog.placements(picker, restrict_world, restrict_point);
        for item in &mut catalog.entities {
            item.rig = None;
        }
        if cases.is_empty() {
            return Err("No placement checks selected".into());
        }
        let mut check = Self {
            out,
            cases: cases.into(),
            failed: 0,
            passed: 0,
            stable: 0,
            started: Instant::now(),
            pending: false,
            empty: None,
            done: false,
        };
        check.select(picker);
        Ok(check)
    }

    fn select(&mut self, picker: &mut Picker) {
        let case = &self.cases[0];
        picker.world = case.world;
        picker.point = case.point;
        picker.entity = case.entity;
        picker.screen = Screen::Running;
        self.started = Instant::now();
        self.stable = 0;
        self.pending = false;
        self.empty = None;
        self.done = false;
    }

    fn fail(&mut self, error: impl std::fmt::Display) {
        error!(case=%self.cases[0].label, "{error}");
        self.failed += 1;
        self.done = true;
    }
}

pub(super) fn advance(
    mut check: ResMut<Check>,
    mut picker: ResMut<Picker>,
    mut exit: MessageWriter<AppExit>,
) {
    if !check.done {
        return;
    }
    check.cases.pop_front();
    if check.cases.is_empty() {
        info!(
            passed = check.passed,
            failed = check.failed,
            "Catalog placement checks"
        );
        exit.write(if check.failed == 0 {
            AppExit::Success
        } else {
            AppExit::error()
        });
    } else {
        check.select(&mut picker);
    }
}

pub(super) fn capture(
    mut commands: Commands,
    mut check: ResMut<Check>,
    catalog: Res<Catalog>,
    picker: Res<Picker>,
    server: Res<AssetServer>,
    roots: Query<(&WorldAssetRoot, Has<Children>)>,
    transitions: Query<(), With<super::view::tiles::Transition>>,
    tiles: Query<(
        Entity,
        &super::view::SceneryTile,
        Has<super::view::tiles::Pending>,
    )>,
    camera: Single<(&Projection, &Transform), With<super::SimulationCamera>>,
    mut subjects: Query<(&mut Visibility, &Transform), With<Subject>>,
) {
    if check.done {
        return;
    }
    if check.started.elapsed() > Duration::from_secs(120) {
        check.fail("Scene assets or screenshot did not finish");
        return;
    }
    let Ok((mut visible, pose)) = subjects.single_mut() else {
        return;
    };
    *visible = if check.empty.is_some() {
        Visibility::Inherited
    } else {
        Visibility::Hidden
    };
    if check.pending {
        return;
    }
    let model = &catalog.entities[picker.entity];
    let world = &catalog.worlds[picker.world];
    if model.files.is_empty() {
        check.fail("No model files");
        return;
    }
    let plan = super::view::tiles::plan(
        world,
        &default(),
        [pose.translation; 2],
        camera.1,
        camera.0,
        tiles.iter(),
    );
    if !plan.settled()
        || !transitions.is_empty()
        || roots
            .iter()
            .any(|(r, spawned)| !spawned || !server.is_loaded_with_dependencies(r.0.id()))
    {
        check.stable = 0;
        return;
    }
    check.stable += 1;
    if check.stable < 6 {
        return;
    }
    check.stable = 0;
    check.pending = true;
    commands
        .spawn(Screenshot::primary_window())
        .observe(captured);
}

fn captured(event: On<ScreenshotCaptured>, mut check: ResMut<Check>) {
    check.pending = false;
    let Ok(image) = event.image.clone().try_into_dynamic() else {
        check.fail("Cannot read frame");
        return;
    };
    let rgb = image.into_rgb8();
    let Some(background) = check.empty.take() else {
        check.empty = Some(rgb.into_raw());
        return;
    };
    let label = check.cases[0].label.clone();
    if let Err(error) = rgb.save(check.out.join(format!("{label}.png"))) {
        check.fail(error);
        return;
    }
    let pixels = rgb
        .as_raw()
        .chunks_exact(3)
        .zip(background.chunks_exact(3))
        .filter(|(a, b)| {
            a.iter()
                .zip(*b)
                .map(|(x, y)| u16::from(x.abs_diff(*y)))
                .sum::<u16>()
                > 12
        })
        .count();
    info!(case = label, pixels, "Placed entity");
    if pixels <= 20 {
        check.fail("No visible entity");
    } else {
        check.passed += 1;
        check.done = true;
    }
}
