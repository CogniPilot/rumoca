use bevy::prelude::*;
use rumoca_adapter_bevy::{SimulationEntity, apply_frame};
use rumoca_lab_bevy::{Result, fmu::Simulation};
use std::{
    io,
    path::Path,
    time::{Duration, Instant},
};

fn main() -> Result<()> {
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    let (path, command) = match args.as_slice() {
        [path] => (path, None),
        [path, input, value] => (path, Some((input, value))),
        _ => {
            return Err(
                io::Error::other("Usage: rumoca-lab-bevy-world WORLD.fmu [REAL_INPUT VALUE]").into(),
            );
        }
    };
    let start = Instant::now();
    let mut simulation = Simulation::open(Path::new(path))?;
    if let Some((input, value)) = command {
        simulation.set_real_input(input, value.parse()?)?;
    }
    let load = start.elapsed();

    let mut app = App::new();
    apply_frame(app.world_mut(), simulation.poses()?)?;
    app.update();

    let mut physics = Duration::ZERO;
    let mut readback = Duration::ZERO;
    let mut presentation = Duration::ZERO;
    for _ in 0..10 {
        let start = Instant::now();
        simulation.step(0.02)?;
        physics += start.elapsed();

        let start = Instant::now();
        let poses = simulation.poses()?;
        readback += start.elapsed();

        let start = Instant::now();
        apply_frame(app.world_mut(), poses)?;
        app.update();
        presentation += start.elapsed();
    }
    println!("FMU load and setup {load:?}");
    println!(
        "Per update (mean of 10) physics {:?}, pose readback {:?}, Bevy ECS {:?}",
        physics / 10,
        readback / 10,
        presentation / 10,
    );
    let world = app.world_mut();
    let mut poses = world.query::<(&SimulationEntity, &Transform)>();
    for (entity, transform) in poses.iter(world) {
        println!(
            "t={:.3} entity={} mesh={} Bevy position={}",
            simulation.time(),
            entity.id,
            entity.mesh,
            transform.translation
        );
    }
    Ok(())
}
