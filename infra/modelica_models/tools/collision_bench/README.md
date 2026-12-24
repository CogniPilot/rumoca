# Native collision benchmarks

The distance suite checks 521 sphere–sphere pairs and 521 sphere–axis-aligned-box pairs against an independent analytic oracle. Cases include coincident centres, containment, face, edge and corner contacts, exact tangency, tiny clearances and seeded random poses. The [separate recovery suite](recovery/README.md) starts two dynamic spheres deeply overlapped and measures the actual separation trajectory with Modelica, Bullet, MuJoCo, and Rapier.

## Measured distance results

Seven samples of 200 passes per shape pair on one logical CPU of an AMD Ryzen 9 5950X with engine order rotated. The timer is inside each native adapter, after model and fixture setup. The host was shared and the values describe the measured native call paths.

| Engine and query path | Sphere–sphere ns/query | Sphere–box ns/query | Maximum absolute gap error |
| --- | ---: | ---: | ---: |
| OpenModelica generated C with runtime records | 2507 | 3423 | 1.42 × 10⁻¹⁴ m |
| Rumoca 0.11.0 native FMI 3 ME set/get | 105 | 154 | 1.42 × 10⁻¹⁴ m |
| Parry 0.31.1, the Rapier geometry backend | 83 | 139 | 7.11 × 10⁻¹⁵ m |
| Bullet 3.25 using binary32 scalars | 194 | 46 | 5.24 × 10⁻⁶ m |
| MuJoCo 4.0.1 registered primitive routines | 25 | 34 | 1.42 × 10⁻¹⁴ m |
| Coal 3.0.3, the Pinocchio collision backend | 218 | 238 | 1.42 × 10⁻¹⁴ m |

Bullet uses `contactPairTest` for spheres and the engine's specialized `getSphereDistance` for the sphere–box pair. MuJoCo uses `mjCOLLISIONFUNC` for each pair. Parry uses its contact dispatcher, and Coal uses its signed-distance dispatcher. The Rumoca adapter includes FMI argument and result transfer, and OpenModelica includes its generated contact record. Each adapter can perform a different amount of auxiliary witness generation or dispatch. Test data are binary64. Bullet's binary32 measurement uses an absolute tolerance of 10⁻⁵ m and a relative tolerance of 5 × 10⁻⁷. Binary64 paths use 10⁻¹² for both. Sub-nanometre gaps can round to zero on the binary32 path. [Bullet sphere–box API](https://github.com/bulletphysics/bullet3/blob/3.25/src/BulletCollision/CollisionDispatch/btSphereBoxCollisionAlgorithm.h), [MuJoCo C API](https://mujoco.readthedocs.io/en/4.0.1/APIreference/APIglobals.html), [Parry](https://github.com/dimforge/parry), [Coal](https://github.com/coal-library/coal).

All 6,252 engine–case gap comparisons passed on every sample. The run does not time broad phase, mesh traversal, general convex collision, contact manifolds, or force integration. Compiler versions and flags can materially affect these small routines.

## Reproduce

Use the opt-in Linux benchmark shell. It supplies Rust, OpenModelica,
Rumoca, Modelica 4.1.0, Bullet, Coal, and the native MuJoCo 4.0.1 SDK.
The ordinary development shell shares the pinned compiler packages.
Nix realizes the benchmark SDKs when the benchmark shell is selected.
Start in the Rumoca repository root and enter the Modelica models workspace
to select its Rust xtask and pinned environment.

```sh
cd infra/modelica_models
nix develop .#benchmarks --max-jobs 1 --cores 2
cargo xtask collision distance
cargo xtask collision recovery
```

Both commands build and run their adapters sequentially. Cargo uses one
workspace lockfile and reuses the root `target` directory for the Rust
adapters. The benchmark shell defaults to two Cargo build jobs. Lower
`CARGO_BUILD_JOBS` to one in a tighter memory budget.

Select only the engines you need with repeated `--engine` flags:

```sh
cargo xtask collision distance --engine rumoca --engine rumoca-lto --engine mujoco
cargo xtask collision recovery --engine openmodelica --engine rapier
```

The commands also run outside Nix with matching native tools installed.
Set `MODELICA_MODELS_OMC`, `MODELICA_MODELS_RUMOCA`,
`MODELICA_MODELS_MSL`, `FMI3_INCLUDE`, and `MUJOCO_DIR` as needed.
`rumoca-lto` requires a C compiler and linker with `-flto` support.
Bullet and Coal use pkg-config. `BULLET_DIR` and `COAL_DIR` can select
alternate SDKs. Set `BULLET_DOUBLE_PRECISION=1` when using a double build
that needs the corresponding C++ macro.

Distance saves `results.json` with fixture hashes, tolerances, timing
samples, and maximum errors. The two frozen fixture files reproduce the
original geometric inputs byte for byte. Rust recomputes the analytic
reference gaps. Each native adapter takes one fixture on stdin and a
repetition count. It writes one gap per input line and timing on stderr.

## Profile on Linux

The [CPU profile and controlled experiments](PROFILE.md) break down the
cost of geometry, FMI, and generated record fields.

Build the adapters first, then choose one CPU allowed by your process
affinity. Run each adapter on the same fixture and CPU.

```sh
taskset -c 0 perf record -e cycles:u -F 997 -o target/rumoca-box.data -- \
  target/collision-distance/adapters/Rumoca 30000 < tools/collision_bench/fixtures/sphere_box.txt
perf report --stdio --no-children -i target/rumoca-box.data
```
