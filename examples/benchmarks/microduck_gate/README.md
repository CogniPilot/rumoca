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
The GPU job uses the pinned compiler layout in `gpu_profile.toml`, the exact
drive sequence and physical parameters checked into `fixture/`, and
source-level compilation from the workflow checkout. The fixture checksums
cover the MuJoCo Warp reference inputs.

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
