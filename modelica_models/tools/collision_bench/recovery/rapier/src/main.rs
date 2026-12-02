use rapier3d_f64::prelude::*;
use std::io::{self, BufWriter, Write};

fn main() -> io::Result<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let [dt, steps, radius, distance, mass] = args.as_slice() else {
        panic!("expected dt, steps, radius, distance, and mass")
    };
    let dt: Real = dt.parse().expect("invalid step size");
    let steps: usize = steps.parse().expect("invalid step count");
    let radius: Real = radius.parse().expect("invalid radius");
    let distance: Real = distance.parse().expect("invalid centre distance");
    let mass: Real = mass.parse().expect("invalid mass");

    let mut pipeline = PhysicsPipeline::new();
    let mut islands = IslandManager::new();
    let mut broad_phase = BroadPhaseBvh::new();
    let mut narrow_phase = NarrowPhase::new();
    let mut bodies = RigidBodySet::new();
    let mut colliders = ColliderSet::new();
    let mut impulse_joints = ImpulseJointSet::new();
    let mut multibody_joints = MultibodyJointSet::new();
    let mut soft_bodies = SoftBodySet::new();
    let mut ccd_solver = CCDSolver::new();
    let settings = IntegrationParameters {
        dt,
        ..IntegrationParameters::default()
    };
    let handles = [-distance / 2.0, distance / 2.0].map(|x| {
        let body = RigidBodyBuilder::dynamic()
            .translation(Vector::new(x, 0.0, 0.0))
            .can_sleep(false)
            .build();
        let handle = bodies.insert(body);
        let collider = ColliderBuilder::ball(radius)
            .mass(mass)
            .friction(0.0)
            .restitution(0.0);
        colliders.insert_with_parent(collider, handle, &mut bodies);
        handle
    });

    eprintln!(
        "Rapier 0.36.1, {}-bit Real, {} solver substeps, {} PGS iterations, {} stabilization iterations, allowed overlap {} m, max corrective velocity {} m/s",
        std::mem::size_of::<Real>() * 8,
        settings.num_solver_iterations,
        settings.num_internal_pgs_iterations,
        settings.num_internal_stabilization_iterations,
        settings.allowed_linear_error(),
        settings.max_corrective_velocity(),
    );
    let mut output = BufWriter::new(io::stdout().lock());
    writeln!(
        output,
        "time,xA[1],xA[2],xA[3],xB[1],xB[2],xB[3],vA[1],vA[2],vA[3],vB[1],vB[2],vB[3]"
    )?;
    for index in 0..=steps {
        if index != 0 {
            pipeline.step(
                Vector::ZERO,
                &settings,
                &mut islands,
                &mut broad_phase,
                &mut narrow_phase,
                &mut bodies,
                &mut colliders,
                &mut impulse_joints,
                &mut multibody_joints,
                &mut soft_bodies,
                &mut ccd_solver,
                &(),
                &(),
            );
        }
        let [a, b] = handles.map(|handle| &bodies[handle]);
        let state = [a.translation(), b.translation(), a.linvel(), b.linvel()];
        write!(output, "{:.17e}", index as Real * dt)?;
        for vector in state {
            write!(
                output,
                ",{:.17e},{:.17e},{:.17e}",
                vector.x, vector.y, vector.z
            )?;
        }
        writeln!(output)?;
    }
    output.flush()
}
