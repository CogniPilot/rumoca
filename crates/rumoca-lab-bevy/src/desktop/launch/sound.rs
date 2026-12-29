//! The session owns its stream and sends the last committed observations to the listener.
use super::{Catalog, Picker, Screen, SimulationCamera, live::Runtime, view::Subject};
use bevy::prelude::*;
use rumoca_lab::actions::Id;
use rumoca_lab::audio::{ClipPath, Output, playback::Status};

mod effects;
mod music;
pub(super) use music::Station;
mod radio;
mod tower;
pub use effects::Effect;
use effects::Effects;
pub use radio::Bank;
pub(super) use tower::Tower;

pub(super) fn listen(
    mut picker: ResMut<Picker>,
    catalog: Res<Catalog>,
    mut runtime: ResMut<Runtime>,
    look: Res<super::view::Look>,
    time: Res<Time<Real>>,
    mut effects: Local<Effects>,
    mut radio: Local<radio::Radio>,
    mut tower: ResMut<Tower>,
    instruments: Res<super::cockpit::Instruments>,
    window: Query<&Window, With<bevy::window::PrimaryWindow>>,
    viewer: Query<&Transform, With<SimulationCamera>>,
    subjects: Query<&Transform, With<Subject>>,
) {
    let runtime = &mut *runtime;
    if picker.screen != Screen::Running {
        runtime.audio = None;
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
    let level = mix.gain;
    tower.update(&catalog, &picker, runtime, &instruments, level);
    if runtime.audio.is_none() {
        let music = picker
            .overlay
            .station
            .as_ref()
            .is_some_and(|s| s.player.playing())
            && audible;
        let entity = &catalog.entities[picker.entity];
        // Radio can start before the first telemetry frame is available.
        // Bind the entity's effects now so their channels are ready too.
        let panel = runtime
            .controls()
            .or_else(|| entity.panel.as_ref().filter(|_| music))
            .filter(|p| !p.audio.is_empty());
        if !music && (panel.is_none() || !mix.playing) {
            return;
        }
        let seats: Vec<_> = picker
            .formation
            .and_then(|_| picker.lineup(&catalog).ok())
            .unwrap_or_default()
            .into_iter()
            .map(|s| s.seat.team)
            .collect();
        effects.bind(entity, seats.len());
        radio.bind(&entity.match_radio, &entity.audio_directory, &seats);
        runtime.audio = Output::session(
            panel,
            |clip| match clip {
                ClipPath::Entity(file) => Some(entity.audio_directory.join(file)),
                ClipPath::Shared { package, file } => Some(
                    catalog
                        .host
                        .root
                        .join("modelica/packs")
                        .join(package)
                        .join("Resources/Audio/Effects")
                        .join(file),
                ),
            },
            effects.tracks().chain(radio.tracks()).chain(tower.tracks()),
            picker.overlay.station.is_some(),
        );
        if runtime.audio.is_none() && music {
            picker.overlay.music_error();
        }
    }
    let Some(output) = runtime.audio.as_mut() else {
        return;
    };
    output.set_voice(picker.active(Id::Voice));
    if let (Ok(eye), Ok(body)) = (viewer.single(), subjects.single()) {
        if let Some(team) = &runtime.team {
            let listener = picker.listener(eye, level, time.elapsed_secs_f64(), look.onboard());
            effects.update(team, &listener);
            let side = team.radio_side(listener.manual);
            radio.update(team, side, instruments.receiving(side), &listener);
        }
        let offset = body.translation - eye.translation;
        let (distance, pan) =
            rumoca_lab::audio::listener_projection(offset.to_array(), eye.right().to_array());
        output.present(&runtime.instruments, distance, pan, level);
    } else {
        output.present(&runtime.instruments, 0., 0., 0.);
    }
    let duck = output.speaking()
        || radio
            .tracks()
            .chain(tower.tracks())
            .any(|track| track.audible());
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
