# Collision

`Collision` supplies Modelica geometry, contact response, and pair scheduling. It can be loaded with the Modelica Standard Library and used from a dynamics model, a planner, or an FMI 3 component. `Rumoca.MultiBodyLie.Collision.WorldContacts` connects the same calculations to body and joint frames.

## Define a scene

1. Declare one `inner Rumoca.MultiBodyLie.Collision.Scene` with the static colliders, material rows, and a symmetric group mask. The default scene has a horizontal ground plane.
2. Create one `Rumoca.MultiBodyLie.Collision.WorldContacts` with a frame index for each moving body or link. Set `kind`, `owner`, local position `r`, rotation `T`, `size`, `material`, and `group` for each attached shape. A compound body can own several shapes.
3. Connect `frames[i]` to the model's frame for each owner. Use the symmetric `bodyPairs` table to filter adjacent links or other body pairs. Shapes with the same owner are always excluded.

The assembly evaluates eligible pairs once and applies equal and opposite forces at a shared point. It exposes forces, torques about the respective origins, and the count of pairs surviving bounds checks. The pure `Rumoca.Collision.worldWrenches` function accepts the same tables and world-frame kinematics for callers with their own body transport. Table sizes are structural parameters. Separate FMUs can share the function after passing poses and velocities to the simulation that owns the contact exchange. [Runnable world and articulated-link examples](../Tests/WorldContactTests.mo).

## Geometry and force conventions

- Length is in metres and velocity in metres per second. `ContactPoint.gap` is positive for separation and negative for overlap. `n` points from B to A in world axes. Each witness arm is measured from its owning frame origin in those axes. A capsule's local x axis is its centreline. A plane's local +z points out of its half-space.
- `shapePair` supports sphere–sphere, sphere–capsule, sphere–box, capsule–capsule, and capsule–box in either order. Static planes support spheres, endpoint samples for capsules, and corner samples for boxes. Enabled unsupported pairs raise an assertion.
- `capsuleBox` minimizes the signed distance of the capsule centreline to an oriented box. Outside it minimizes a piecewise quadratic squared distance. Inside it minimizes the maximum of six affine face distances. An embedded centreline returns a local recovery witness. Its depth can differ from the global minimum translation of the entire capsule.
- Segment–triangle and triangle–triangle queries return the two closest points in input order. They test face projections and edges and retain edge witnesses for degenerate triangles. `triangleConvex` clips a triangle against the supplied convex faces. `orientedBoxSupport` and `boxSetOverlapDepth` report separating-axis gaps and overlaps, which are different from Euclidean distance and from a box contact manifold. [Ericson's primitive closest-point algorithms](https://realtimecollisiondetection.net/books/rtcd/toc/index.html), [Sutherland and Hodgman, 1974](https://doi.org/10.1145/360767.360802), [Gottschalk, Lin, and Manocha, 1996](https://doi.org/10.1145/237170.237244).
- `sweptSphereSphere` returns the first hit on a closed time interval for constant radii and linear translation. Initial intersections hit at zero. It solves the relative ray–sphere intersection separately from the current-pose world assembly.
- `contactForce` uses a smoothed linear-penetration form of Hunt–Crossley with regularized Coulomb friction. `pairWrenches` uses a single application point for the force pair, which preserves total moment when sliding. Equal material rows preserve their parameters. For mixed rows the law parameters are averaged and the higher friction coefficient is used. [Hunt and Crossley, 1975](https://doi.org/10.1115/1.3423596).
- `predictedLinearContact` and `boundedRecoveryLoad` share the fixed-step damping and bounded recovery used by Ocean Web. The caller supplies all material and clamp parameters. The prediction uses normal closing distance at the current witness, and recovery uses an already-confirmed overlap. Neither operation searches a swept volume.

## Articulated contact constraints

- `MeshPlane.contacts` finds up to three contact witnesses for one convex hull against a plane. `MeshPlane.contactBatch` transforms attached meshes into world coordinates and evaluates them against a common plane using packed vertex and adjacency tables. A conservative radius rejects separated meshes before the support search.
- `PyramidalContact.assemble` builds the normal, pyramidal friction and bounded joint-friction rows from contact witnesses and articulated body kinematics. `UnilateralSolver.solve` computes their coupled generalized acceleration and individual reaction forces.
- `RegularizedContactProblem` expresses the same force balance and constraint laws as Modelica equations for any number of coordinates and rows. It provides a declarative reference for validating solver results. `UnilateralSolver.solve` remains the portable Modelica implementation for callers that need an explicit solver.
- `UnilateralSolver.solveTwoBlocks` accepts a partition of the inertia matrix supplied by the caller. It solves the blocks independently when the inertia and each constraint respect that partition. Coupling or an exhausted row buffer selects the full solve.
- A positive `scaledTolerance` selects the MuJoCo 3.11 primal Newton stopping criteria. The initial test combines the inertia-scaled gradient and a suboptimality certificate. After each accepted step, the solver checks the line-search improvement, gradient norm, and Newton decrement against the tolerance, scaled by the inverse inertia trace of the solved block.
- `PrimalLineSearch.minimize` uses the MuJoCo 3.11 bracketed Newton search for the unilateral and dry-friction objective. It uses precomputed quadratic coefficients and evaluates cost changes from the start of the search.

The [MicroDuck arena replay](../../../infra/modelica_models/tools/collision_bench/mujoco/README.md) checks these library calls against MuJoCo with Pollen's recorded geometry, and times them through FMI 3 LS Wasm.

## Benchmarks and coverage

The [native distance suite](../../../infra/modelica_models/tools/collision_bench/README.md) compares OpenModelica and Rumoca FMI 3 with Parry, Bullet, MuJoCo, and Coal on the same deterministic inputs. It records signed-gap error against an independent analytic oracle as well as timing. The [recovery replay](../../../infra/modelica_models/tools/collision_bench/recovery/README.md) compares physical separation, position correction, speed, and momentum in Modelica, MuJoCo, Bullet, and Rapier under recorded solver settings. Query latency, contact response, and whole-scene throughput measure different things.

The current world pass uses conservative enclosing bounds and a quadratic scan of fixed collider tables. It generates a single finite-pair contact and sampled plane contacts. It does not create box–box manifolds, register general convex or triangle-mesh shapes, or schedule time-of-impact events. Mesh queries and analytic sphere sweeps are callable separately. The smooth friction law permits low-speed slip and resolves initial overlaps over time. Solver stiffness, damping, timestep, and integration method affect penetration and recovery.

## Reference implementations and further benchmarks

| Area | Reference | Useful comparison |
| --- | --- | --- |
| Scene scaling | [Bullet's dynamic AABB-tree broad phase](https://github.com/bulletphysics/bullet3/blob/3.25/src/BulletCollision/BroadphaseCollision/btDbvtBroadphase.h) | Sparse and densely clustered scenes over increasing collider counts. Record candidate counts, memory, and median and tail time. |
| General convex distance and overlap | [Gilbert, Johnson, and Keerthi, 1988](https://graphics.stanford.edu/courses/cs164-09-spring/Handouts/paper_GJKoriginal.pdf), [van den Bergen, 2001](https://graphics.stanford.edu/courses/cs468-01-fall/Papers/van-den-bergen.pdf), [Montaut et al., 2022](https://www.roboticsproceedings.org/rss18/p039.pdf) | Compare GJK distance and witnesses and penetration depth on rotated convex pairs, nested shapes, and nearly degenerate simplices. Coal uses GJK and EPA with accelerated variants. [Coal implementation](https://github.com/coal-library/coal). |
| Persistent contacts and friction | [Catto, 2005](https://box2d.org/files/ErinCatto_IterativeDynamics_GDC2005.pdf), [MuJoCo contact computation](https://mujoco.readthedocs.io/en/4.0.1/computation/), [Rapier](https://github.com/dimforge/rapier) | Measure stack drift, resting penetration, sliding friction, solver iterations, momentum and energy drift, and warm-start behavior. Include compound shapes and articulated self-contact. |
| Continuous collision detection | [Wang et al., 2021](https://continuous-collision-detection.github.io/tight_inclusion/) | Use known times of impact and adversarial grazing, edge–edge, and vertex–face cases. Count missed collisions and false positives as well as runtime. |

Rapier uses Parry for geometric queries. Pinocchio supplies rigid-body kinematics and delegates collision and distance queries to Coal, formerly HPP-FCL. A narrow-phase replay compares those geometry backends directly. An end-to-end scene benchmark would include each framework's kinematics, pair management, and applicable contact solver. [Parry](https://github.com/dimforge/parry), [Pinocchio collision API](https://gepettoweb.laas.fr/doc/stack-of-tasks/pinocchio/master/doxygen-html/distance_8hpp_source.html).
