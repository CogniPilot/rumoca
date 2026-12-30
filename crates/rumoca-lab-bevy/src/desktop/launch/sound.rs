//! The session owns its stream and sends the last committed observations to the listener.
use super::{Catalog, Picker, Screen, SimulationCamera, live::Runtime, view::Subject};
use bevy::prelude::*;
use rumoca_lab::actions::Id;
use rumoca_lab::audio::{Output, Track, playback::Status};

mod effects;
mod music;
pub(super) use music::Station;
mod radio;
mod tower;
pub use effects::Effect;
use effects::Effects;
pub use radio::Bank;
pub(super) use tower::Tower;

#[derive(Default)]
pub(super) struct Sources {
    effects: Effects,
    radio: radio::Radio,
    landscape: Option<Vec<Track>>,
}

impl Sources {
    fn start(
        &mut self,
        picker: &mut Picker,
        catalog: &Catalog,
        runtime: &mut Runtime,
        tower: &Tower,
        mix: &rumoca_lab::actions::EffectsLevel,
    ) {
        let world = &catalog.worlds[picker.world];
        let music = picker
            .overlay
            .station
            .as_ref()
            .is_some_and(|s| s.player.playing())
            && mix.listening;
        let entity = &catalog.entities[picker.entity];
        if !music && !mix.playing {
            return;
        }
        let packs = catalog.host.root.join("modelica/packs");
        self.landscape = world
            .ambience
            .as_ref()
            .and_then(|a| a.bind(&packs, &world.audio_directory));
        // Radio and landscape can start before the first telemetry frame.
        // Bind the entity's effects now so their channels are ready too.
        let panel = runtime
            .controls()
            .or_else(|| {
                entity
                    .panel
                    .as_ref()
                    .filter(|_| music || self.landscape.is_some())
            })
            .filter(|p| !p.audio.is_empty());
        if !music && panel.is_none() && self.landscape.is_none() {
            return;
        }
        let seats: Vec<_> = picker
            .formation
            .and_then(|_| picker.lineup(catalog).ok())
            .unwrap_or_default()
            .into_iter()
            .map(|s| s.seat.team)
            .collect();
        self.effects.bind(entity, seats.len());
        self.radio
            .bind(&entity.match_radio, &entity.audio_directory, &seats);
        runtime.audio = Output::session_with_receiver(
            panel,
            |clip| Some(clip.resolve(&packs, &entity.audio_directory)),
            self.landscape
                .iter()
                .flatten()
                .chain(self.effects.tracks())
                .chain(self.radio.tracks()),
            tower.tracks(),
            picker.overlay.station.is_some(),
        );
        if runtime.audio.is_none() && music {
            picker.overlay.music_error();
        }
    }
}

pub(super) fn listen(
    mut picker: ResMut<Picker>,
    catalog: Res<Catalog>,
    mut runtime: ResMut<Runtime>,
    look: Res<super::view::Look>,
    time: Res<Time<Real>>,
    mut sources: Local<Sources>,
    mut tower: ResMut<Tower>,
    instruments: Res<super::cockpit::Instruments>,
    window: Query<&Window, With<bevy::window::PrimaryWindow>>,
    viewer: Query<&Transform, With<SimulationCamera>>,
    subjects: Query<&Transform, With<Subject>>,
    earth: Res<rumoca_lab_bevy::earth::EarthView>,
    sun: Query<&Transform, With<DirectionalLight>>,
) {
    let runtime = &mut *runtime;
    if picker.screen != Screen::Running {
        runtime.audio = None;
        sources.landscape = None;
        *tower = Tower::default();
        return;
    }
    if !picker.overlay.station_checked {
        picker.load_station(&catalog);
    }
    let focused = window.single().is_ok_and(|w| w.focused);
    let volume = picker
        .overlay
        .preferences
        .value(Id::Volume)
        .parse()
        .unwrap_or_default();
    let mix = rumoca_lab::actions::effects_level(
        !picker.paused,
        focused,
        picker.active(Id::Sound),
        volume,
    );
    let audible = mix.listening;
    let level = f32::from(mix.playing);
    tower.update(&catalog, &picker, runtime, &instruments, level);
    let world = &catalog.worlds[picker.world];
    if runtime.audio.is_none() {
        sources.start(&mut picker, &catalog, runtime, &tower, &mix);
    }
    let Some(output) = runtime.audio.as_mut() else {
        return;
    };
    output.set_effects_level(mix.gain);
    output.set_voice(picker.active(Id::Voice));
    let eye = viewer.single().ok();
    if let (Some(field), Some(tracks)) = (&world.ambience, sources.landscape.as_ref()) {
        let direction = earth.frame[1];
        let sun_up = if direction.w > 0. {
            direction.z
        } else {
            sun.single().map_or(1., |light| light.back().y)
        };
        field.present(
            tracks,
            eye.map(|eye| eye.translation.to_array()),
            sun_up,
            runtime.environment.wind(),
            level,
        );
    }
    if let (Some(eye), Ok(body)) = (eye, subjects.single()) {
        if let Some(team) = &runtime.team {
            let listener = picker.listener(eye, level, time.elapsed_secs_f64(), look.onboard());
            sources.effects.update(team, &listener);
            let side = team.radio_side(listener.manual);
            sources
                .radio
                .update(team, side, instruments.receiving(side), &listener);
        }
        let offset = body.translation - eye.translation;
        let (distance, pan) =
            rumoca_lab::audio::listener_projection(offset.to_array(), eye.right().to_array());
        output.present(&runtime.instruments, distance, pan, level);
    } else {
        output.present(&runtime.instruments, 0., 0., 0.);
    }
    let duck = output.priority_playing();
    match picker
        .overlay
        .music_update(&mut output.music, audible, duck)
    {
        Status::Active | Status::Paused => {}
        Status::Ended => picker.overlay.music_control(Id::NextTrack),
        Status::Failed => {
            picker.overlay.music_error();
            if output.music.unavailable() {
                runtime.audio = None;
            }
        }
    }
}
