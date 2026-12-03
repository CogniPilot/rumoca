# Cross-language benchmarks

## Recorded comparisons

| Workload | Rumoca research implementation | Reference | Comparison |
| --- | ---: | ---: | --- |
| TRELLIS.2 output projection, input and weight gradients | 73.80 µs | 79.25 µs, PyTorch explicit gradient | 6.9% lower latency |
| TRELLIS.2 structure transformer, 30-block forward | 230.88 ms | 230.12 ms, compiled PyTorch | 0.3% higher latency |
| TRELLIS.2 structure transformer, forward and latent gradient | 544.03 ms | 527.93 ms, compiled PyTorch | 3.1% higher latency |
| ONR Tumblehome propeller startup, 1.338 s from rest | 39.87 s, GPU lattice solver | 744 s, OpenFOAM on four CPU processes | Different methods and timer scopes. Equal-accuracy performance remains unmeasured. |

**Neural network timings.** The GPU runs used an RTX 3090 and PyTorch 2.14.1. Values are medians of four process medians per implementation after warmup. The research executor combines Rumoca-compiled Modelica operations with a custom GPU runtime. For the full transformer gradient its velocity and latent gradient differed from eager PyTorch by 0.80% and 1.89–1.92% in relative L2 norm. [Workloads and accuracy checks](neural_networks/README.md) · [Timing samples](neural_networks/trellis2-rtx3090.json)

### Propeller startup

All three recordings cover the same 0.1066 m propeller at 538 rpm and advance ratio 0.8. Each starts from rest and ends at 1.33829 simulated seconds, after 11.5 shaft revolutions including spin-up. The last two columns compare thrust and torque averaged over the final revolution against the IIHR open-water measurements (Kₜ = 0.35075, Kq = 0.09091). [IIHR reference values](https://github.com/CogniPilot/ocean_web/blob/bed0e6ffe5978ef2b1cfeb8b3d8d192d61407e00/viewer/assets/onrt/open-water.json)

| Recorded configuration | Cells | Steps | Wall time | Kₜ (error) | Kq (error) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Modelica-derived lattice solver, RTX 3090 | 589,824 | 8,052 | 39.87 s | 0.3130 (−10.8%) | 0.1221 (+34.3%) |
| OpenFOAM v2412, four CPU processes | 52,953 | 2,880 | 744 s | 0.4397 (+25.4%) | 0.1150 (+26.5%) |
| OpenFOAM v2412, one CPU process with RTX 3090 assistance | 52,953 | 2,880 | 2,531 s | 0.4397 (+25.4%) | 0.1150 (+26.5%) |

The lattice solver uses a blade-normal slip wall. Its timer starts after GPU setup and includes stepping, load readback, and field writes. Both OpenFOAM runs use the transient PIMPLE solver, a moving blade wall, and the k–ω SST turbulence model. Their times are the final solver-log `ClockTime`. The hybrid run offloads the velocity and turbulence linear systems to OpenCL and keeps the GAMG pressure solve on the CPU. Its 2,531 s was the slower of the two recorded OpenFOAM runs. These single-run timings compare the cost of the three setups. A solver speedup at a specified thrust, torque, or wake error would require a matched-accuracy study. [Timer log excerpts](onrt-openfoam-timings.txt) · [Lattice recording](https://github.com/CogniPilot/ocean_web/blob/bed0e6ffe5978ef2b1cfeb8b3d8d192d61407e00/viewer/assets/onrt/startup-rumoca/flow.json) · [CPU recording](https://github.com/CogniPilot/ocean_web/blob/3188f1426d9b6f6ae3695b1a91618db74bc0edca/viewer/assets/onrt/startup-openfoam/flow.json) · [Hybrid recording](https://github.com/CogniPilot/ocean_web/blob/bed0e6ffe5978ef2b1cfeb8b3d8d192d61407e00/viewer/assets/onrt/startup-openfoam/flow.json)

**Propeller accuracy.** A separate wake study compared the final lattice field with a steady OpenFOAM field from an earlier geometry. Two diameters downstream, the 16-cells-per-diameter lattice gave disk-mean axial velocity of 1.104 m/s and signed swirl of −0.418 m/s. OpenFOAM gave 1.105 and −0.232 m/s. Despite the close axial means, the axial velocity RMSE across the disk was 0.126 m/s. At the same lattice setting the turn-mean thrust coefficient was 0.287 against the IIHR experiment’s 0.351. [Wake measurements](../../docs/modelica/site/propeller-mesh-wake.csv) · [Load measurements](../../docs/modelica/site/propeller-mesh-flow.csv) · [Grid and timestep study](../../docs/modelica/site/propeller-mesh-study.md)

## Running benchmarks

| Benchmark | Entry point | What it measures |
| --- | --- | --- |
| [Neural networks](neural_networks/README.md) | `cargo xtask verify neural-benchmark` | Forward output, gradient agreement and synchronized execution time against the fastest validated reference |
| [Estimator replay](estimation/README.md) | `cargo xtask verify estimator-sources` | Pinned PX4 and ArduPilot source acquisition for the native estimator comparison |

Modelica regression models live in [Rumoca.Tests](../../modelica/Rumoca/Tests). Each cross-language benchmark lists its external prerequisites. Put generated data, caches and measurements in a separate work directory.
