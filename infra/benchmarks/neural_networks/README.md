# Neural network comparisons

## TRELLIS.2 on the RTX 3090

| Synchronized GPU workload | Research executor | Fastest tested PyTorch |
| --- | ---: | ---: |
| Both gradients of the output projection | 73.80 µs | 79.25 µs |
| One forward pass, 30 structure-transformer blocks | 230.88 ms | 230.12 ms |
| Fresh forward pass and gradient of all 32,768 latent coordinates | 544.03 ms | 527.93 ms |

The projection uses a 4,096 × 1,536 activation and a 1,536 × 8 weight matrix. On a held-out gradient seed the experimental tiled kernel returned both FP32 gradients within 1.6 × 10⁻⁷ relative L2 error of FP64. PyTorch 2.14.1 took 79.25 µs using explicit matrix products and 84.54 µs using compiled automatic differentiation. Each process timed 30 synchronized CUDA Graph replays after five warmups.

The full runs used batch size one, frozen weights, 4,096 latent tokens and 1,029 conditioning tokens. In the forward-plus-gradient test both implementations could group identical conditioning rows. The benchmark driver selected compiled matrix-product attention as the fastest validated PyTorch reference. Each implementation ran in four fresh processes with 12 synchronized timings apiece. The timings cover one transformer evaluation with resident weights. End-to-end image generation and parameter training require additional work.

The GPU candidate combines Rumoca’s compiled Modelica schedule with a research executor that calls native GPU kernels. Replaying the full comparison requires that executor and the released weights in addition to the public benchmark driver. The measurement file includes individual samples, input fingerprints, PyTorch screening results and numerical checks. [Recorded RTX 3090 measurements](trellis2-rtx3090.json)

## Run a comparison

Run `cargo xtask verify neural-benchmark CONFIG.json NEW_RESULTS_DIRECTORY` from the Rumoca checkout. The optional `nix develop .#benchmarks` shell uses the repository lockfile. GPU executors and the PyTorch reference are supplied separately. An ordinary compiler build does not acquire them.

For a structure-transformer comparison, use one frozen checkpoint, the same latent, timestep, conditioning tensor and output cotangent, with batch size one. Time a **fresh forward and the derivative with respect to the latent**. Each runner writes both outputs as token-major, little-endian FP32. Include the configuration with 30 blocks, 4,096 latent tokens, 1,029 conditioning tokens and eight latent channels when comparing TRELLIS.2. Record the checkpoint and fixture hashes and the exact executables, versions, GPU, precision and workspace policy with results.

The [example config](example.json) describes the runner interface. Replace the executable paths and arguments with available implementations. `fixture` resolves relative to the config. `{fixture}` and `{out}` expand in executable arguments and environment values. The runner reads synchronized millisecond samples from the specified JSON pointer and validates both output files against independently obtained oracle tensors. Supply tolerances before screening. Numerical agreement with eager PyTorch can serve as a check.

Give each PyTorch contender the same permitted input invariants and hardware. Screen eager or compiled configurations, alternative attention operators and an explicit derivative where applicable. A candidate using grouped constant rows must give the reference the same opportunity. Each child handles setup, compilation and warmup before recording timed samples. The Rust driver runs two screens in opposite order and selects the lowest median among references passing every output check in both screens. Eight fresh confirmation processes alternate in ABBA and BAAB order. `comparison.json` reports the median of process medians and the proportional decrease in latency relative to the selected reference. `screening.json` retains failed checks and rejected configurations.

The benchmark driver makes no assumption that an installed compiler implements the entire transformer workload. A runner must execute the model and emit fresh outputs and timings for each invocation. Smaller Modelica regression models belong in `modelica/Tests`; cross-language timing and external model assets stay outside the distributed Modelica library.
