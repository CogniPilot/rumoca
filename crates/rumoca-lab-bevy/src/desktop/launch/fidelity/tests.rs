use super::super::options::WORKSPACE;
use super::*;

fn ocean() -> (std::path::PathBuf, Item) {
    let folder = Path::new(WORKSPACE).join("modelica/packs/RumPakStd/Worlds/Ocean");
    let file = std::fs::read(folder.join("model.json")).unwrap();
    (folder, serde_json::from_slice(&file).unwrap())
}

#[test]
fn launch_models_share_the_boat_and_are_scoped_to_their_spawn() {
    let (folder, mut world) = ocean();
    world
        .qualify_fidelities("RumPakStd.Worlds.Ocean", &folder)
        .unwrap();
    let point = world
        .spawn_points
        .iter()
        .find(|p| p.id == "launch")
        .unwrap();
    let mut item = Item::default();
    item.id = "Rdd2".into();
    assert_eq!(world.alternatives(&item, point).count(), 0);
    item.id = "Hobie16".into();
    for other in world.spawn_points.iter().filter(|p| p.id != "launch") {
        assert_eq!(world.alternatives(&item, other).count(), 0);
    }
    let choices = world.alternatives(&item, point).collect::<Vec<_>>();
    assert_eq!(choices.len(), 1);
    assert_eq!(choices[0].label().id, "surrogate");
    let choice = choices[0].binding(&Binding::Missing(vec![]));
    let Binding::Preset {
        model,
        world: None,
        physics,
    } = choice
    else {
        panic!("expected a placed surrogate regatta");
    };
    assert_eq!(model, "RumPakStd.Worlds.Ocean.HobieSurrogate");
    assert_eq!(physics.rk4_step, Some(1.0 / 60.0));
}

#[test]
fn entity_choices_follow_the_base_model_and_world_overrides_win_at_their_spawns() {
    let pack = Path::new(WORKSPACE).join("modelica/packs/RumPakStd");
    let load = |dir: &str, package: &str| {
        let path = pack.join(dir);
        let bytes = std::fs::read(path.join("model.json")).unwrap();
        let mut item: Item = serde_json::from_slice(&bytes).unwrap();
        item.qualify_fidelities(package, &path).unwrap();
        item
    };
    let mut player = load("Entities/F16", "RumPakStd.Entities.F16");
    player.id = "F16".into();
    let world = load("Worlds/PurdueAirport", "RumPakStd.Worlds.PurdueAirport");
    let point = world
        .spawn_points
        .iter()
        .find(|p| p.id == "west-lead")
        .unwrap();
    let base = Binding::Preset {
        model: "RumPakStd.Worlds.PurdueAirport.Flight".into(),
        world: None,
        physics: Physics {
            rk4_step: player.session_rk4_step,
            ..Default::default()
        },
    };
    let variants = world.alternatives(&player, point).collect::<Vec<_>>();
    assert_eq!(variants.len(), 3);
    for (id, step) in [("medium", 0.025), ("low", 0.04), ("surrogate", 0.04)] {
        let binding = variants.iter().find(|f| f.id == id).unwrap().binding(&base);
        let scene = point.scene(&binding).unwrap();
        assert_eq!(binding.rk4_step(), Some(step));
        assert!(scene.contains("cloudStart=1"));
        assert_eq!(scene.contains("SurrogateFlight("), id == "surrogate");
    }
    let generic = Binding::Preset {
        model: "RumPakStd.Entities.F16.Flight".into(),
        world: Some("Another.World".into()),
        physics: Default::default(),
    };
    let choice = Item::default();
    let surrogate = choice
        .alternatives(&player, point)
        .find(|f| f.id == "surrogate")
        .unwrap();
    let scene = point.scene(&surrogate.binding(&generic)).unwrap();
    assert!(scene.contains("Environment = Another.World"));
    assert!(scene.contains("useSurrogate=true"));
    assert!(!scene.contains("cloudStart"));
}

#[test]
fn session_parameters_may_adjust_the_primary_system_but_never_the_spawn() {
    let mut entity: Item = serde_json::from_str(
        r#"{"sessionRk4Step":0.02,
      "sessionFidelities":[{"id":"medium","label":"Medium","parameters":{"period":0.01}}]}"#,
    )
    .unwrap();
    entity.id = "Robot".into();
    entity.adapters = vec!["Robot.System".into(), "Robot.Static".into()];
    entity.qualify_fidelities("Robot", Path::new(".")).unwrap();
    let mut world = Item::default();
    let point = Point::default();
    let base = Binding::Standalone {
        world: "Example.World".into(),
        system: entity.adapters[0].clone(),
        physics: Physics {
            rk4_step: entity.session_rk4_step,
            ..Default::default()
        },
    };
    world.bindings.insert(entity.id.clone(), base.clone());
    let binding = world
        .alternatives(&entity, &point)
        .next()
        .unwrap()
        .binding(&base);
    let scene = point.scene(&binding).unwrap();
    assert!(scene.contains("system(spawn("));
    assert!(scene.contains("),period=0.01))"));
    assert!(scene.contains("FixedStep=0.02"));
    if let Some(Binding::Standalone { system, .. }) = world.bindings.get_mut(&entity.id) {
        *system = entity.adapters[1].clone();
    }
    assert_eq!(world.alternatives(&entity, &point).count(), 0);
    for key in [
        "spawn",
        "heading",
        "xyz); end X",
        "a.b",
        "positionENU",
        "Environment",
    ] {
        entity.session_fidelities[0].parameters = [(key.into(), Parameter::Number(1.))].into();
        assert!(entity.qualify_fidelities("Robot", Path::new(".")).is_err());
    }
    entity.session_fidelities[0].parameters.clear();
    assert!(entity.qualify_fidelities("Robot", Path::new(".")).is_err());
    entity.session_fidelities[0].rk4_step = Some(0.02);
    assert!(entity.qualify_fidelities("Robot", Path::new(".")).is_err());
}

#[test]
fn reserved_or_invalid_fidelities_cannot_replace_the_default() {
    for invalid in ["full", "", "Neural", "../other", "not valid"] {
        let (folder, mut world) = ocean();
        world.fidelities.get_mut("Hobie16").unwrap()[0].id = invalid.into();
        assert!(
            world
                .qualify_fidelities("RumPakStd.Worlds.Ocean", &folder)
                .is_err()
        );
    }
}

#[test]
fn boat_tiers_keep_the_course_and_preserve_both_step_policies() {
    let (path, mut world) = ocean();
    world
        .qualify_fidelities("RumPakStd.Worlds.Ocean", &path)
        .unwrap();
    let folder = Path::new(WORKSPACE).join("modelica/packs/RumPakStd/Entities/Hobie16");
    let mut boat: Item =
        serde_json::from_slice(&std::fs::read(folder.join("model.json")).unwrap()).unwrap();
    boat.id = "Hobie16".into();
    boat.qualify_fidelities("RumPakStd.Entities.Hobie16", &folder)
        .unwrap();
    let base = Binding::Preset {
        model: "RumPakStd.Worlds.Ocean.HobieRegatta".to_string(),
        world: None,
        physics: Physics {
            rk4_step: boat.session_rk4_step,
            ..Default::default()
        },
    };
    for point in &world.spawn_points {
        for (id, step) in [("medium", 0.005), ("low", 0.01)] {
            let model = world
                .alternatives(&boat, point)
                .find(|c| c.id == id)
                .unwrap()
                .binding(&base);
            let text = point.scene(&model).unwrap();
            assert!(text.contains("HobieRegatta("));
            assert!(text.contains("system(rigidMast=true)"));
            assert_eq!(model.rk4_step(), Some(step));
        }
    }
    let invalid = Parameter::Component([("spawn".into(), Parameter::Flag(true))].into());
    assert!(!valid_parameter("system", &invalid));
    assert!(!valid_parameter(
        "system",
        &Parameter::Component(BTreeMap::new())
    ));
}

#[test]
fn relocation_keeps_compatible_seats_and_resolves_tiers_by_id_at_the_new_spawn() {
    use super::super::{Action, options::Options, teams::Mode};
    use clap::Parser;
    let mut world: Item = serde_json::from_str(
        r#"{
            "spawnPoints":[{"id":"one"},{"id":"two"},{"id":"other"}],
            "traffic":[{"entity":"F16","model":"Entities.F16.F16",
                        "match":{"spawn":["one","two"],"seats":[[1,"one","pi"]]}}],
            "fidelities":{"F16":[
                {"id":"medium","label":"Medium","spawns":["one"]},
                {"id":"low","label":"Low","spawns":["one","two"]}
            ]}
        }"#,
    )
    .unwrap();
    world.bindings.insert(
        "F16".into(),
        Binding::Preset {
            model: "Flight".into(),
            world: None,
            physics: Physics::default(),
        },
    );
    let mut entity = Item::default();
    entity.id = "F16".into();
    entity.model = "RumPakStd.Entities.F16.F16".into();
    let catalog = Catalog {
        host: Options::try_parse_from(["rumoca-lab-bevy"]).unwrap().host,
        worlds: vec![world],
        entities: vec![entity],
    };
    let mut picker = Picker::default();
    picker.formation = Some(Mode::Fly);
    picker.unarmed = true;
    picker.npc_fidelity = vec!["full".into()];
    picker.select_fidelity("low", &catalog).unwrap();
    assert_eq!(picker.fidelity, 2);
    picker.apply(Action::Relocate(1), &catalog);
    assert_eq!(picker.fidelity, 1);
    assert_eq!(picker.selected_fidelity(&catalog).unwrap().id(), "low");
    assert_eq!(picker.formation, Some(Mode::Fly));
    assert!(picker.unarmed);
    assert_eq!(picker.npc_fidelity, ["full"]);
    picker.apply(Action::Relocate(2), &catalog);
    assert_eq!(picker.fidelity, 0);
    assert_eq!(picker.formation, None);
    assert!(!picker.unarmed);
    assert!(picker.npc_fidelity.is_empty());
}

#[test]
fn picker_orders_prepared_tiers_and_breaks_pack_label_ties_by_id() {
    use super::super::options::Options;
    use clap::Parser;

    let mut world = Item::default();
    world.spawn_points.push(Point::default());
    let entity: Item = serde_json::from_str(
        r#"{"sessionFidelities":[{"id":"beta","label":"Custom"},
        {"id":"low","label":"Low"},{"id":"surrogate","label":"Approximate"},
        {"id":"alpha","label":"Custom"},{"id":"medium","label":"Medium"}]}"#,
    )
    .unwrap();
    let catalog = Catalog {
        host: Options::try_parse_from(["rumoca-lab-bevy"]).unwrap().host,
        worlds: vec![world],
        entities: vec![entity],
    };
    let picker = Picker::default();
    let ids: Vec<_> = picker.fidelities(&catalog).map(Fidelity::id).collect();
    assert_eq!(ids, ["medium", "low", "surrogate", "alpha", "beta"]);
}

#[test]
fn direct_launch_requires_a_local_fidelity_offered_at_the_selected_spawn() {
    use super::super::options::Options;
    use clap::Parser;
    let (folder, mut world) = ocean();
    world
        .qualify_fidelities("RumPakStd.Worlds.Ocean", &folder)
        .unwrap();
    world.id = "Ocean".into();
    let args = [
        "rumoca-lab-bevy",
        "--world",
        "Ocean",
        "--spawn",
        "launch",
        "--entity",
        "Hobie16",
        "--fidelity",
    ];
    let flags = |id: &'static str| Options::try_parse_from(args.into_iter().chain([id])).unwrap();
    let mut boat = Item::default();
    boat.id = "Hobie16".into();
    let catalog = Catalog {
        host: flags("full").host,
        worlds: vec![world],
        entities: vec![boat],
    };
    let p = flags("surrogate").picker(&catalog).unwrap();
    assert_eq!(p.selected_fidelity(&catalog).unwrap().id, "surrogate");
    assert!(
        flags("full")
            .picker(&catalog)
            .unwrap()
            .selected_fidelity(&catalog)
            .is_none()
    );
    assert!(flags("typo").picker(&catalog).is_err());
    assert!(
        Options::try_parse_from(args.into_iter().chain(["surrogate", "--fleet", "2"])).is_err()
    );
}
