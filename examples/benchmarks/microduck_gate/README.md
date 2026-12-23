# MicroDuck native speed gate

The CPU job reuses the pinned MicroDuck CPU fixture and compares thread CPU
time against MuJoCo 4.1.0 in one process. It checks free motion and the
walking contact replay independently. The GPU job compiles the two checked-in
Modelica scenes through the current Rumoca CUDA templates and compares them
with MuJoCo Warp 4.1.0 and Warp 1.20.1 on an RTX 3090. It uses 1,024 worlds,
24 steps at 5 ms, and five alternating engine pairs. The contact model uses
a detected sphere-plane contact through the packed CUDA clock. The free
scene uses the shared CUDA target with the [MicroDuck warp clock](../microduck_gpu/README.md).
Each GPU run compares all 24 post-step position and velocity frames before
applying the timing gate. The free scene also checks the full state and
acceleration against the bitwise archive reference.

Both jobs require a median Rumoca-to-MuJoCo ratio below 1 in each scene.
The GPU job uses the pinned compiler layout in `gpu_profile.toml`, the drive
sequence in `fixture/`, and the Modelica clone scenes in
`Rumoca.Benchmarks.MuJoCo.Examples`. The fixture checksums cover the MuJoCo
Warp reference inputs, including both Modelica files.

Run the GPU gate with an already built compiler, the MSL 4.1.0 source tree
and a Python environment containing the pinned Warp packages.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify microduck-cuda \
    target/msl-fast/rumoca path/to/ModelicaStandardLibrary-4.1.0 path/to/new-output \
    --compare-warp --python path/to/venv/bin/python
```

The native CPU job runs on ordinary CI. Set the repository variable
`MICRODUCK_GPU_RUNNER` to the label of a runner with an RTX 3090, CUDA 12.9
or compatible NVCC, Python 3.12 or newer, and Nix. The GPU job runs on main,
on manual dispatch, and on same-repository pull requests once that label is
configured. Its workflow artifacts contain the paired traces and raw timings.

Run the CPU gate with the current compiler and a MuJoCo 4.1.0 package
directory containing its headers and shared library.

```sh
nix develop .#benchmarks --command cargo xtask verify microduck-cpu \
    target/msl-fast/rumoca path/to/mujoco path/to/new-output
```

Both verification commands apply the same Rust speed gate. Use
`--baseline` on either command to also reject a slower ratio against a saved
report from the same runner. In CI, provide the report content in
`MICRODUCK_CPU_BASELINE_JSON` or `MICRODUCK_GPU_BASELINE_JSON`.

## Warp deployment and assembly parity

The [deployment capture](../agibot_speed/microduck_deployment.py) runs the
same 1,024-world, 24-step reference workload in each scene. It records
CUDA graph nodes, launch order and dimensions, input hashes, and the
stock Warp cubins. A second capture can replace the time, velocity,
position, damping derivative, and damping-diagonal updates with the
shared Modelica Euler operators emitted by Rumoca's CUDA target while
keeping their reference launch boundaries. The substitution checks time, positions,
velocities, accelerations, warm-start accelerations, and contact counts
bitwise after each step across the batch. It repeats the final-state
comparison after replaying the whole captured CUDA graph.

```sh
B=examples/benchmarks/agibot_speed
python "$B/microduck_euler_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/microduck-euler"
for scene in free contact; do
  python "$B/microduck_deployment.py" "$scene" "$BUILD/microduck-warp"
  python "$B/microduck_deployment.py" "$scene" "$BUILD/microduck-rumoca" \
    --euler-preamble "$BUILD/microduck-euler/generated/microduck_euler.cuh"
done
python "$B/compare_cuda_assembly.py" "$BUILD/microduck-warp/contact.json" \
  "$BUILD/microduck-rumoca/contact.json" --warp-entry "$WARP_ENTRY" \
  --rumoca-entry "$RUMOCA_ENTRY" --entry-and-calls
```

Get the two entry names from the reports' `kernel_launches` fields.
`--entry-and-calls` compares the entry and its resolved direct callees.
`--entry-code` requires identical entry text bytes before relocation.
These checks are separate from the step-speed gate and from parity of
the complete simulator.

On the RTX 3090 with MuJoCo Warp 4.1.0 and Warp 1.20.1, all five generated
Euler entries matched the reference entry bytes in both scenes. The
time, position, and damping entries also matched their device callees.
The damping derivative
uses generated Float32 expressions for the joint and actuator
coefficients. A dedicated probe matched 9,216 results and exercised
joints with zero, one, and multiple actuators. The velocity check
matched its code section and the relocation records for the shared
CUDA `vprintf` warning. The generated position update keeps the
quaternion product's operand order and evaluates sine, cosine, and
normalization intermediates once in their respective regions.
Each of the five substituted entries ran 24
times per scene. Ordered launch dimensions and the static CUDA graph
matched the stock replay, and all 2,113,560 checked rollout values per
scene matched bitwise.

### Deterministic contact ordering

The contact scene uses an eight-row dense constraint buffer. Warp ranks
contacts within each world's rows at this capacity. The replacement uses
the same Modelica total-order key and checked Integer operations as the
AgiBot merge path. A separate probe exercises signed zero, stable ties,
multiple rows per contact, and contacts with no rows.

```sh
python "$B/contact_order_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/order" --export-only
python "$B/microduck_deployment.py" contact "$BUILD/order-warp" --deterministic
python "$B/microduck_deployment.py" contact "$BUILD/order-rumoca" --deterministic \
  --order-reference "$BUILD/order-warp/contact.json" \
  --contact-order "$BUILD/order/generated/contact_order.cuh" \
  --constraint-primary "$BUILD/order/primary/generated/constraint_order.cuh" \
  --euler-preamble "$BUILD/microduck-euler/generated/microduck_euler.cuh"
mkdir "$BUILD/order-graphs"
cp "$BUILD/order-warp/contact.dot" "$BUILD/order-graphs/contact-warp.dot"
cp "$BUILD/order-rumoca/contact.dot" "$BUILD/order-graphs/contact-rumoca.dot"
python "$B/compare_cuda_assembly.py" "$BUILD/order-warp/contact.json" \
  "$BUILD/order-rumoca/warp-cache" --graphs "$BUILD/order-graphs" --scene contact \
  --entry-and-calls --entry-prefix _contact_place_ --entry-prefix _contact_unsorted_ \
  --entry-prefix _contact_row_rank_ --entry-prefix _constraint_primary_ --entry-prefix _rank__
```

All five substituted ordering entries and their reachable device routines
matched the stock sm86 machine code. Each entry ran 24 times. With both the
ordering and Euler replacements enabled, all 3,919,896 checked values
matched bitwise across 1,024 worlds and 24 steps, including live contact
fields and dense constraint rows. The paired CUDA graphs matched across
3,384 kernel nodes and 8,087 dependency edges.
