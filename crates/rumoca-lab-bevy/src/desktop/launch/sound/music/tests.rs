use super::*;
use crate::launch::{
    Action,
    catalog::Item,
    options::{Options, WORKSPACE},
};
use clap::Parser;

fn catalog() -> Catalog {
    let mut world = Item::default();
    world.model = "RumPakStd.Worlds.Ocean.World".to_owned();
    let mut entity = Item::default();
    entity.model = "RumPakStd.Entities.Hobie16.Hobie16".to_owned();
    Catalog {
        host: Options::try_parse_from(["rumoca-lab-bevy"]).unwrap().host,
        worlds: vec![world],
        entities: vec![entity],
    }
}

fn station(picker: &Picker) -> &Station {
    picker.overlay.station.as_ref().expect("local station")
}

#[test]
fn radio_drawer_and_cockpit_share_transport_and_preferences() {
    let catalog = catalog();
    let mut picker = Picker::default();
    picker.load_station(&catalog);
    assert!(picker.supports(&catalog, Id::Radio, None));
    assert_eq!(station(&picker).genre(), "Tropical");
    assert!(!picker.active(Id::RadioPlay));
    let chosen = station(&picker).player.current().file.clone();
    picker.overlay.transport(0);
    assert!(picker.active(Id::Radio));
    picker.apply(Action::Hud(Id::RadioPlay), &catalog);
    assert!(picker.active(Id::RadioPlay));
    picker.overlay.transport(3);
    assert_ne!(station(&picker).player.current().file, chosen);
    picker.apply(Action::Hud(Id::PreviousTrack), &catalog);
    assert_eq!(station(&picker).player.current().file, chosen);
    picker.overlay.transport(5);
    assert!(!picker.active(Id::RadioPlay));
    picker.overlay.transport(5);
    assert!(picker.active(Id::RadioPlay));
    picker.apply(Action::Hud(Id::RadioGenre), &catalog);
    let genre = station(&picker).genre().to_owned();
    assert_ne!(genre, "Tropical");
    picker.apply(Action::Hud(Id::RadioTrack), &catalog);
    let title = station(&picker).player.current().title.clone();
    picker.apply(Action::Hud(Id::Shuffle), &catalog);
    picker.apply(Action::Hud(Id::MusicVolume), &catalog);
    assert!(picker.active(Id::Shuffle));
    assert_eq!(picker.overlay.preferences.value(Id::MusicVolume), "50");
    picker.apply(Action::Back, &catalog);
    assert!(picker.overlay.station.is_none());
    let prefs = toml::to_string(&picker.overlay.preferences).unwrap();
    picker.overlay.preferences = toml::from_str(&prefs).unwrap();
    picker.load_station(&catalog);
    assert_eq!(station(&picker).genre(), genre);
    assert_eq!(station(&picker).player.current().title, title);
    assert!(picker.active(Id::Shuffle));
    assert!(!picker.active(Id::RadioPlay));
    picker.overlay.transport(2);
    let before = station(&picker).player.revision();
    picker.overlay.transport(4);
    assert_ne!(station(&picker).player.revision(), before);
    assert!(!picker.active(Id::RadioPlay));
    let stopped = station(&picker).pose(None, true, 4);
    assert!(stopped[5] > 0. && stopped[7] == 0.);
    assert_eq!(&stopped[..2], &[0., 0.]);
    picker.apply(Action::Hud(Id::Defaults), &catalog);
    assert_eq!(station(&picker).genre(), "Tropical");
    assert!(!picker.active(Id::Shuffle));
    assert_eq!(picker.overlay.preferences.value(Id::MusicVolume), "25");
}

#[test]
fn mounted_library_works_without_source_root_and_fallback_skips_missing_packs() {
    let root = Path::new(WORKSPACE);
    let packs = root.join("modelica/packs");
    let empty = tempfile::tempdir().unwrap();
    let preferences = Preferences::default();
    let find = |root, library| {
        Station::find(
            root,
            library,
            "Other.Worlds.City.World",
            "Other.Entities.Car.Car",
            &preferences,
        )
    };
    assert!(find(empty.path(), None).is_none());
    for station in [find(root, None), find(empty.path(), Some(&packs))] {
        let station = station.unwrap();
        assert_eq!(station.genre(), "All genres");
        assert!(
            station
                .directory
                .join(&station.player.current().file)
                .is_file()
        );
    }
}

fn scene(focused: bool) -> bevy::prelude::App {
    use crate::launch::{Screen, cockpit::Instruments, live::Runtime, sound::listen};
    use bevy::{prelude::*, window::PrimaryWindow};
    let mut app = App::new();
    app.insert_resource(Picker {
        screen: Screen::Running,
        ..Picker::default()
    })
    .insert_resource(catalog())
    .init_resource::<Runtime>()
    .init_resource::<Time<Real>>()
    .init_resource::<rumoca_lab_bevy::earth::EarthView>()
    .init_resource::<Instruments>()
    .init_resource::<crate::launch::view::Look>()
    .init_resource::<crate::launch::sound::Tower>()
    .add_systems(Update, listen);
    app.world_mut().spawn((
        Window {
            focused,
            ..Window::default()
        },
        PrimaryWindow,
    ));
    app.update();
    app
}

#[test]
fn a_scene_without_an_effects_panel_can_tune_a_station_while_unfocused() {
    use crate::launch::live::Runtime;
    let mut app = scene(false);
    assert_eq!(
        station(app.world().resource::<Picker>()).genre(),
        "Tropical"
    );
    app.world_mut()
        .resource_mut::<Picker>()
        .overlay
        .transport(2);
    app.update();
    let picker = app.world().resource::<Picker>();
    assert!(picker.active(Id::RadioPlay));
    let runtime = app.world().resource::<Runtime>();
    assert!(runtime.controls().is_none());
    assert!(runtime.audio.is_none());
}
