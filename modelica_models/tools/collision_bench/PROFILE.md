# Rumoca and MuJoCo primitive collision profile

On a Ryzen 9 5950X, pinned to logical CPU 12, MuJoCo 4.0.1 took
13.3 ns per sphere–sphere query and 23.8 ns per sphere–box query. The
Rumoca FMI 3 adapter took 77.8 and 107.2 ns. The timer covers each
adapter's call path. Each shape uses the same 521 binary64 cases,
repeated 150,000 times in the sampling runs.
These profiles use the native library from the MuJoCo 4.0.1 Linux wheel.
The benchmark shell pins the standalone Linux SDK for the same release.
Record the exact SDK build when comparing nanosecond-scale results.

| Perf measurement | Sphere–sphere Rumoca | Sphere–sphere MuJoCo | Sphere–box Rumoca | Sphere–box MuJoCo |
| --- | ---: | ---: | ---: | ---: |
| Instructions per query | 816 | 136 | 1,007 | 240 |
| Branch misses per query | 0.006–0.007 | 0.005 | 0.89–0.90 | 0.021–0.022 |
| Samples in the geometry routine | 54% | 78% | 64% | 88% |
| Samples in FMI Float64 set and get | 18% | — | 14% | — |

The instruction and branch counts are from separate bookended
`perf stat` runs of 30,000 fixture passes. The sample shares come from
`perf record -e cycles:u` and refer to the leaf symbol.

The generated C lowers a contact record to a gap, normal, and two witness
arms. The gap-only caller requests all four fields from the inner call
and uses the first. The sphere routine normalizes the center offset and
builds both arms. The box routine also does frame transforms and uses a
scaled norm for extreme values. The actual box assembly has more
branches, spills, and divisions than MuJoCo's native box routine.
FMI contributes additional array transfer, lookup, and model refresh.

MuJoCo uses a dedicated narrow-phase routine per pair. Its sphere path
checks the squared distance against the squared collision margin before
computing a normal. Its box path transforms the center once into box
coordinates, clamps to the box extents, and chooses a face for interior
centers. The distance fixture uses a large enough margin to return a
contact for every input, so the sphere rejection path cannot explain
the measured lead.
[MuJoCo 4.0.1 sphere source](https://github.com/google-deepmind/mujoco/blob/4.0.1/src/engine/engine_collision_primitive.c),
[MuJoCo 4.0.1 box source](https://github.com/google-deepmind/mujoco/blob/4.0.1/src/engine/engine_collision_box.c).

## Controlled experiments

The following gap timings use medians of two bookended runs with 30,000
fixture passes. The Rumoca variants use the same generated source,
with GCC 15.2 and floating-point contraction disabled.

| Gap adapter | Sphere–sphere ns/query | Sphere–box ns/query |
| --- | ---: | ---: |
| MuJoCo native dispatch | 13.2 | 23.4 |
| Rumoca FMI 3 | 76.9 | 106.7 |
| Rumoca FMI 3 with link-time optimization | 16.9 | 31.4 |
| Rumoca native call | 37.0 | 63.5 |
| Rumoca native call with experimental output pruning and inlining | 5.4 | 33.7 |

The Rumoca gap files match byte for byte across these modes. Link-time
optimization applies when generated code and the host adapter can be linked
together. A separately loaded FMU presents a different optimization boundary.
The native pruning experiment passes null for unused record fields and
forces the typed calls to inline. It is a local generated-C experiment.

A separate native probe made both libraries report the gap, contact normal,
and midpoint for each pair. Rumoca formed the midpoint from its two
witness arms. The libraries agreed to floating-point roundoff where the
normal was unique. They chose different valid normals for one coincident
sphere pair and two box face ties. Rumoca output also matched across its
full-contact build variants.

| Full contact probe | Sphere–sphere ns/query | Sphere–box ns/query |
| --- | ---: | ---: |
| MuJoCo native dispatch | 14.6 | 25.3 |
| Rumoca native call | 47.7 | 70.4 |
| Rumoca native call with link-time optimization | 15.0 | 69.4 |

Forcing typed calls to inline in this full-contact probe put sphere–sphere
at 13.1–13.3 ns against MuJoCo at 14.9–15.4 ns in one pair of runs.
A later, slower pair put both at about 25 ns. The MuJoCo wheel uses AVX
instructions where GCC's generic target emits SSE2. Compiling the inlined
full-contact path with `-march=native` brought the slower rerun's box probe
from 54–57 ns to 39–44 ns, with MuJoCo at 35 ns. It did not consistently
improve the FMI LTO path. All native-ISA output files matched their
generic-target counterparts byte for byte. The fixed box orientation
and the gap-only output expose opportunities to
specialize nested calls from checked Modelica constants and output
dependencies. A compiler transformation needs to preserve assertions,
out-of-range handling, and requests for complete witnesses.

These experiments are for binary64 axis-aligned primitive pairs on the CPU.
Rotated boxes, mixed pair streams, broad phase, manifolds, constraint
solving, and GPU throughput require their own measurements.

## Reproduce the adapter profiles

Build both Rumoca paths and the native MuJoCo adapter with the opt-in
benchmark shell. Set CPU to a logical CPU available in your process
affinity. The command records the full timed adapter call per shape.

```sh
cargo xtask collision distance \
  --engine rumoca --engine rumoca-lto --engine mujoco \
  --repetitions 1000 --samples 7
CPU=0
taskset -c "$CPU" perf stat -e cycles:u,instructions:u,branches:u,branch-misses:u -- \
  target/collision-distance/adapters/Rumoca 30000 < tools/collision_bench/fixtures/sphere_box.txt
taskset -c "$CPU" perf record -e cycles:u -F 997 -o target/rumoca-box.data -- \
  target/collision-distance/adapters/Rumoca 150000 < tools/collision_bench/fixtures/sphere_box.txt
perf report --stdio --no-children -i target/rumoca-box.data
```
