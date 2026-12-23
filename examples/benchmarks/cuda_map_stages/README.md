# Device-resident Map composition

Rumoca compiles `RowPipeline.mo` into two standalone CUDA Map kernels and
an ordered dispatch plan. The second kernel reads both the first result and
the original input on the GPU. The replay submits both kernels in one stream
and compares every final cell against the ordinary generated Rust evaluation
of the same Modelica function.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-map-stages \
  target/msl-fast/rumoca target/row-pipeline
```

The output directory contains the CUDA source, dispatch manifest, PTX,
and Rust reference executable. `--cuda-arch` defaults to `sm_86`. The compiler unit
test also checks the launch plan without requiring a GPU.
