# Cross-language benchmarks

| Benchmark | Entry point | What it measures |
| --- | --- | --- |
| [Neural networks](neural_networks/README.md) | `cargo xtask verify neural-benchmark` | Forward output, gradient agreement and synchronized execution time against the fastest validated reference |
| [Estimator replay](estimation/README.md) | `cargo xtask verify estimator-sources` | Pinned PX4 and ArduPilot source acquisition for the native estimator comparison |

Modelica regression models live in [modelica/Tests](../../modelica/Tests). Each cross-language benchmark lists its external prerequisites. Put generated data, caches and measurements in a separate work directory.
