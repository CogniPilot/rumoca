# Floating position adjoint benchmark

Run from the repository root with a built Rumoca CLI, Modelica Standard
Library and the NVIDIA CUDA Toolkit.

```sh
examples/benchmarks/floating_geometry/run.sh \
  target/release/rumoca /path/to/ModelicaStandardLibrary-4.1.0 /tmp/floating-adjoint
```

Set `CUDA_ARCH` for your GPU. The script defaults to `sm_86` and uses
`NVCC` or `nvcc` from the path. It compiles both Modelica variants through
Rumoca's `cuda-ode` target and checks that their gradient components agree
in 16,384 worlds before measuring seven alternating trials. Each trial
times 120 launches and the script reports the median per batch.

The ambient reference differentiates the normalized quaternion update in
its storage coordinates and converts the result to the same physical
covectors used by the tangent path. The benchmark includes derivative
preparation and one adjoint product per world for the floating position
update.

Run `Rumoca.Tests.FloatingGeometryTests.PositionSensitivity` to compare the
analytic derivatives with the central group difference. Run
`Rumoca.Tests.FloatingGeometryTests.TorqueFree` to measure the maximum
relative energy and world angular momentum drift of the Euler and
variational updates over the same trajectory duration and time step.
