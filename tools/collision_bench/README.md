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

From the repository root, build the native executables with the [OpenModelica](modelica/), [Rumoca](rumoca/), [MuJoCo](mujoco/), and [Coal](coal/) adapter instructions. Use the project's pinned MSL release. Parry builds with a Rust toolchain supporting edition 2024. Bullet requires an installed Bullet 3.25 SDK and a C++17 compiler.

```sh
cargo build --release --locked --manifest-path tools/collision_bench/parry/Cargo.toml
BULLET_DIR=/path/to/bullet-3.25 tools/collision_bench/bullet/build.sh /tmp/bullet-query
python3 tools/collision_bench/compare.py \
  --engine OpenModelica /tmp/modelica-query --engine Rumoca /tmp/rumoca-query \
  --engine Parry tools/collision_bench/parry/target/release/parry-collision-bench \
  --engine MuJoCo /tmp/mujoco-query --engine Coal /tmp/coal-query \
  --engine Bullet /tmp/bullet-query --float32-engine Bullet \
  --samples 7 --repetitions 200 --json /tmp/collision-results.json
```

Each executable takes a repetition count and one batch on stdin. It writes one signed gap per input line and timing on stderr. The harness checks each gap before reporting timings and saves the fixture hashes, tolerances, per-sample timings, and maximum errors. Use the same CPU affinity for every native adapter when measuring a local regression. For an SDK built with double-precision Bullet, rebuild the adapter with `BULLET_DOUBLE_PRECISION=1` to match its ABI and choose an appropriate tolerance before comparing it with binary64 engines.

To profile a longer native replay, generate one fixture group and run more internal passes so initialization and text parsing account for little of the trace.

```sh
python3 -c 'from tools.collision_bench.compare import corpus; print("\n".join(row for kind, row, _ in corpus() if kind == "sphere_box"))' > /tmp/sphere-box.txt
perf record -e cpu-clock:u -F 499 -o /tmp/collision.data -- /tmp/modelica-query 2200 < /tmp/sphere-box.txt > /dev/null
perf report -i /tmp/collision.data --no-children --stdio
```
