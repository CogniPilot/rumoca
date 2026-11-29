# Deep-overlap recovery

Two free spheres with radius 0.25 m and mass 1 kg start at −0.15 m and +0.15 m on the x-axis. Their initial surface gap is −0.20 m. Both start at rest with zero gravity and no friction. The harness records centres and linear velocities every millisecond through 2 s. It measures gap from the centre distance and the declared sphere radii.

- **Modelica WorldContacts** uses the shared Collision Hunt–Crossley force with scene stiffness 100,000 N/m, damping parameter 0.5 s/m, and penetration smoothing 0.1 mm. OpenModelica uses 64-bit reals and integrates adaptively with DASSL at tolerance `1e-9`, returning states at the common reporting times. [Collision force law](../../../Collision/package.mo), [WorldContacts assembly](../../../MultiBodyLie/Collision.mo).
- **MuJoCo 4.0.1** uses 64-bit `mjtNum`, a 1 ms Euler step, normal-only soft contact, Newton solver with a 100-iteration limit and tolerance `1e-10`, `solref=".02 1"`, and `solimp=".9 .95 .001 .5 2"`. [MuJoCo solver parameters](https://mujoco.readthedocs.io/en/4.0.1/modeling.html#solver-parameters).
- **Bullet 3.25** uses the installed 32-bit `btScalar` build, a 1 ms step, sequential impulses with 10 iterations, zero restitution, ERP and ERP2 both 0.2, and a −0.04 m split threshold. The two runs enable and disable split impulse. [Bullet solver defaults](https://github.com/bulletphysics/bullet3/blob/3.25/src/BulletDynamics/ConstraintSolver/btContactSolverInfo.h), [split impulse implementation](https://github.com/bulletphysics/bullet3/blob/3.25/src/BulletDynamics/ConstraintSolver/btSequentialImpulseConstraintSolver.cpp).
- **Rapier 0.36.1** uses 64-bit `Real` and a 1 ms step with four solver substeps, one projected Gauss–Seidel iteration and one stabilization iteration per substep. Dynamic contact softness uses 30 Hz natural frequency and a damping ratio of 10, with maximum corrective velocity of 3 m/s. The contact bias kernel uses the full penetration depth. [Rapier 0.36.1 integration parameters](https://github.com/dimforge/rapier/blob/v0.36.1/src/dynamics/integration_parameters.rs), [contact solver](https://github.com/dimforge/rapier/blob/v0.36.1/src/dynamics/solver/contact_constraint/contact_with_coulomb_friction.rs).

| Engine | First sample at gap ≥ −1 mm | Peak recorded physical speed per body | Peak step displacement per body divided by 1 ms | Integral of peak physical speed | Maximum total momentum drift |
| --- | ---: | ---: | ---: | ---: | ---: |
| Modelica WorldContacts | 77 ms | 1.333 m/s | 1.333 m/s | 2.662 m | 0 kg·m/s |
| MuJoCo | 59 ms | 1.856 m/s | 1.856 m/s | 3.702 m | 2.22 × 10⁻¹⁶ kg·m/s |
| Bullet split enabled | 13 ms | 3.355 m/s | 20.000 m/s | 6.682 m | 0 kg·m/s |
| Bullet split disabled | 5 ms | 20.000 m/s | 20.000 m/s | 39.990 m | 0 kg·m/s |
| Rapier | 1,160 ms | 0 m/s | 0.456 m/s | 0 m | 0 kg·m/s |

| Engine | Gap at 5 ms | Gap at 25 ms | Gap at 100 ms | Gap at 400 ms | Gap at 1 s | Gap at 2 s |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Modelica WorldContacts | −0.1884 m | −0.1374 m | +0.0616 m | +0.8611 m | +2.4603 m | +5.1256 m |
| MuJoCo | −0.1935 m | −0.1255 m | +0.1529 m | +1.2664 m | +3.4933 m | +7.2050 m |
| Bullet split enabled | −0.0655 m | +0.0805 m | +0.5838 m | +2.5971 m | +6.6237 m | +13.3347 m |
| Bullet split disabled | ≈0 m | +0.8000 m | +3.8000 m | +15.8000 m | +39.8005 m | +79.8015 m |
| Rapier | −0.1955 m | −0.1784 m | −0.1266 m | −0.0321 m | −0.0021 m | −0.000021 m |

With Bullet split impulse enabled, each sphere moved about 20 mm in the first millisecond while its reported linear velocity stayed zero. Rapier also moved the spheres through position correction and reported zero linear velocity throughout the trial. The displacement column captures this movement. The speed integral uses the larger recorded physical speed of the two bodies at each time and trapezoidal integration over the full 2 s. These trajectories describe recovery under the stated settings. The symmetric fixture exercises translation and total linear momentum. The world contact regression suite covers off-centre and articulated impacts. [World contact regressions](../../../Tests/WorldContactTests.mo).

## Run

Use OpenModelica with Modelica Standard Library 4.1.0. The MuJoCo and Bullet adapters require C and C++ toolchains and the corresponding native SDKs. Rapier builds from the checked-in Cargo lockfile with Rust and Cargo. Omit all optional engine flags to run Modelica alone.

```bash
python3 tools/collision_bench/recovery/run.py --output /tmp/contact-recovery \
  --msl /path/to/msl --mujoco-dir /path/to/mujoco-4.0.1 --bullet-dir /path/to/bullet-3.25 --rapier
```

The output directory contains each engine's sampled state CSV, a derived trajectory CSV with gap, velocity, displacement and momentum, and `summary.json` with fixture settings, source hashes, recovery metrics and three wall-time samples per configuration. The wall times include simulator startup, text output and process shutdown. Compilation and parsing the saved trajectories are outside those timings.
