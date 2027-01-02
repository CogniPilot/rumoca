# Simulation Examples

Run from the repository root with the repository Rust toolchain. For a
first batch run, use the self-contained decay model. With `rumoca` on
your path, you can omit `cargo run -p rumoca --release --` and invoke
`rumoca sim` directly.

```bash
cargo run -p rumoca --release -- sim -c examples/simulation/rumoca-scenario.sympy_decay.toml -o decay.csv
```

Look for `time,x` and a final value near `exp(-5) ≈ 0.006738` at 10 s.
To compare the same rate and its partial derivatives in JAX and CasADi,
see the [code generation walkthrough](../codegen/README.md).

For the bouncing ball, run
`rumoca sim examples/models/Ball.mo --model Ball --t-end 3`. The direct
command produces an HTML report. To run the saved ten-second scenario
and use its plot settings, run
`rumoca sim -c examples/simulation/rumoca-scenario.ball.toml`.

Scenarios:

- `rumoca-scenario.ball.toml`: bouncing ball with a browser results view.
- `rumoca-scenario.bouncing_ball.toml` plots the ball and its four initial-condition sensitivities.
- `rumoca-scenario.neural_latent_oscillator.toml`: larger latent Neural ODE with learned decoder.
- `rumoca-scenario.neural_ode_backprop.toml`: native backpropagation training demonstration.
- `rumoca-scenario.neural_ode_tensor.toml`: tensor-shaped spiral Neural ODE with matrix-vector layers.
- `rumoca-scenario.neural_predator_prey.toml`: tensor-shaped predator-prey Neural ODE.
- `rumoca-scenario.sympy_decay.toml`: small scalar decay model.
- `rumoca-scenario.switched_rlc.toml`: local switched RLC model.
- `rumoca-scenario.switched_rlc_msl.toml`: MSL-backed switched RLC model.
- `rumoca-scenario.pidmsl.toml`: MSL-backed PID model.
- `rumoca-scenario.kalman_filter.toml`: a linear Kalman filter from the Rumoca library tracking a constant-velocity target.

MSL-backed scenarios use `source_roots` that point at the pinned cache under
`target/msl/`. Run `cargo xtask repo modelica-deps ensure` first.

The Neural ODE scenario uses a modest default hidden width for report size.
Edit `nHidden` in `examples/models/NeuralODETensor.mo` to re-instantiate a
larger tensor network; `nHidden = 314` gives about 100000 trainable parameters.
The predator-prey Neural ODE has a similar large-model knob; `nHidden = 313`
gives about 100000 trainable parameters.
The latent Neural ODE is larger by default with 19339 trainable parameters;
`nHidden = 256` gives 71435 and `nHidden = 512` gives 273931 trainable
parameters.
