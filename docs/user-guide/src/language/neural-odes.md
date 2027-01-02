# Neural ODEs

A Neural ODE replaces a hand-written right-hand side with a neural network:

```text
der(x) = f_theta(x, time, inputs)
```

In the first example, a multilayer perceptron maps a two-component
state to its two time derivatives. Each solver evaluation uses the same
weights. A run shows what the specified vector field predicts. To fit
weights to data you also need a loss, training samples and an update rule.

The [Correll Lab Neural ODE review][correll-neural-odes] uses the common
spiral demonstration: train a network to describe a two-dimensional rotating
trajectory, then integrate the learned vector field. The repository example
below follows that shape. It is not a training loop; it is the deploy/simulate
side of the workflow, where a trained or initialized network is written as
tensor-shaped Modelica arrays.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.neural_ode_tensor.toml
```

Run the same scenario from the repository root:

```bash
rumoca sim -c examples/simulation/rumoca-scenario.neural_ode_tensor.toml
```

## What the Model Does

The core equations are three matrix-vector layers with smooth activations.
This excerpt keeps the activation equations inside their respective
`for i in 1:nHidden loop` sections in the complete `NeuralODETensor.mo` model:

```modelica,fragment,context-neural-tensor
z1 = W1 * x;
a1[i] = tanh(z1[i] + b1[i]);
z2 = Wmid * a1;
a2[i] = tanh(z2[i] + bmid[i]);
der(x) = W2 * a2 + b2;
```

`x[1]` and `x[2]` are the latent state coordinates. The default parameters
seed the first two hidden channels with a damped spiral vector field and add
small dense tensor layers around it, so the phase portrait behaves like the
blog-post spiral without requiring an external training step.

The useful part for larger models is the array shape:

- `W1 * x`, `Wmid * a1`, and `W2 * a2` are Modelica matrix-vector products.
- The two hidden vectors have length `nHidden`. The final multiplication
  maps that width back to two derivatives. Use `--emit flat-json` to inspect
  the equations in your build. Representation can differ across targets.

## Parameter Count

For this two-hidden-layer network with `nState = 2` and hidden width `H`:

```text
W1:   H x 2
b1:   H
Wmid: H x H
bmid: H
W2:   2 x H
b2:   2
total = H^2 + 6H + 2
```

The committed scenario uses `H = 32`, giving 1,218 coefficients
(`32² + 6 × 32 + 2`). To see the initial state and its derivatives, run
`rumoca sim examples/models/NeuralODETensor.mo --model NeuralODETensor --t-end 0.1 --dt 0.02 -o spiral.csv`.
The first two state columns start at 1 and 0. The model fixes the layer
shapes during translation. If you see `WD001`, change `nHidden` in the
source and recompile. For a larger model use

```modelica,fragment,context-neural-width
parameter Integer nHidden(min = 2) = 314;
```

That gives 100,482 coefficients. For this size, prefer the CLI
over the browser guide page, because the report and default plots can dominate
runtime and memory.

## Training and Backpropagation

In the spiral example the weights are fixed. To fit a vector field,
choose a state and compare the model's right-hand side (RHS) with the
desired derivatives at that state. The Rust crate `rumoca-opt` lets you
select which parameters to adjust and how to compute the gradient.

The following code uses `compiled` from compiling the unchanged
`NeuralODETensor.mo` model and a two-element `target_derivatives` vector.
It selects independent first- and second-layer biases from `parameter_slots()`.
The excerpt is included directly from its executable Rust test:

```rust
{{#include ../../../../crates/rumoca-opt/src/tests.rs:guide-rhs-fit}}
```

The test requests `GradientMode::Auto`. For an independent check on a
small model, perturb one selected bias in both directions and compare
the central difference of the loss with that gradient component.

In `NeuralODEBackprop.mo`, the weights and biases themselves are
continuous states. The Modelica equations specify the gradient updates.
Plot the loss over time. The batch rotates, so the samples at successive
times need not be identical.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.neural_ode_backprop.toml
```

## Benchmarking Against JAX

This optional comparison requires a source checkout, Python with
`venv`, and a compatible JAX installation. These commands download
packages without pinning their versions. Record package versions and
hardware if comparing runs. The script invokes Cargo in release mode,
so use the repository's [Rust toolchain](../getting-started/installation.md#from-source).

```bash
python3 -m venv target/jax-bench-venv
target/jax-bench-venv/bin/python -m pip install --upgrade pip
target/jax-bench-venv/bin/python -m pip install jax numpy
target/jax-bench-venv/bin/python examples/benchmarks/neural_ode_jax_parity.py --platform cpu
```

For CUDA-capable JAX installs, use `--platform gpu`. The script compares
`NeuralODEBackprop1k` against an equivalent JAX implementation with x64
enabled. It reports:

- Rumoca front-end `compile_seconds`, Solve IR/runtime `prepare_seconds`, and
  hot simulation time.
- JAX JIT compile-plus-first-execute time for the reverse-mode RHS, manual RHS,
  diagnostics, and full integration.
- A `comparison` block with Rumoca ready time versus JAX integrated compile
  time, hot-loop ratio, structural-prepare fraction, and max parity error.
- Accuracy comparisons for the six Rumoca output observables at the initial
  and final times, plus all 1082 JAX manual gradients versus
  `jax.value_and_grad`. The visible-output CSV does not expose internal
  trainable states or gradients, so the report explicitly leaves their
  cross-backend parity unavailable.

Check the numerical differences before comparing timings. Rumoca's
`ready_seconds` and JAX's `integrate_compile_seconds` cover different
work. Report the measurement boundaries and keep first-call latency
separate from repeated execution.

## Using Trained Weights

A typical workflow is:

1. Train the Neural ODE in Python/JAX/PyTorch using your preferred optimizer.
2. Export the learned arrays with the same shapes as `W1`, `b1`, `Wmid`,
   `bmid`, `W2`, and `b2`.
3. Replace the parameter declarations in the Modelica model, or generate a
   small Modelica package containing those parameter arrays.
4. Simulate, inspect, or generate code from the scenario.

Keep activation functions smooth when possible. `tanh` is a good default for
simulation because it is continuous and differentiable. If your training code
uses piecewise activations, check event behavior and solver step size before
scaling up.

## Predator-Prey Neural ODE

A predator-prey model gives the two states a direct interpretation.
Plot one population against the other to see whether their peaks occur
at the same time. The
[original Neural ODE paper][neural-ode-paper] frames these models as
continuous-depth dynamics, while [recent SciML examples][lotka-volterra-sciml]
use Lotka-Volterra systems as benchmarks for both full Neural ODEs and hybrid
Universal Differential Equations.

This second repository example takes the hybrid view. The state stores
normalized prey and predator populations. The neural network reads normalized
prey, normalized predator, and a seasonal forcing term, then outputs per-capita
growth rates:

```modelica,fragment,context-neural-population
features[1] = population[1] / preyEquilibrium - 1.0;
features[2] = population[2] / predatorEquilibrium - 1.0;
features[3] = sin(seasonRate * time);
z1 = W1 * features;
z2 = Wmid * a1;
growth = W2 * a2 + b2;
der(population[1]) = population[1] * growth[1];
der(population[2]) = population[2] * growth[2];
```

Run it in the guide:

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.neural_predator_prey.toml
```

Or from the repository root:

```bash
rumoca sim -c examples/simulation/rumoca-scenario.neural_predator_prey.toml
```

For a short native run, use
`rumoca sim examples/models/NeuralPredatorPrey.mo --model NeuralPredatorPrey --t-end 0.1 --dt 0.02 -o populations.csv`.
The first row starts with normalized populations 1.35 and 0.72.
At the default width of 24, the model has 746 coefficients. Here is
the count for any hidden width `H`.

```text
W1:   H x 3
b1:   H
Wmid: H x H
bmid: H
W2:   2 x H
b2:   2
total = H^2 + 7H + 2
```

With `H = 313` the count rises to `100162`. The simulation still
integrates two population states with the supplied coefficients.

## Larger Latent Neural ODE

The [Latent ODE][latent-ode-paper] idea is to evolve a hidden continuous state
with an ODE and decode that latent trajectory into observed signals. That shape
needs more parameters than the two-state examples above: the vector field lives
in latent space, and the decoder is another learned map.

`NeuralLatentOscillator` uses eight latent states, three decoded output
channels, time features, a large recurrent tensor block, and a decoder with preset weights.

```modelica,fragment,context-neural-observed
z1 = W1 * features;
z2 = Wmid * a1;
latentResidual = Wdyn * a2 + bdyn;
observed = Wobs * a2 + bobs;
```

The baseline dynamics are four lightly damped oscillator pairs. The neural
network adds a parameterized residual to the latent derivative and decodes the hidden
trajectory into three observable signals:

```modelica,fragment,context-neural-dynamics
der(latent[2 * k - 1]) =
  -damping * latent[2 * k - 1] - freq[k] * latent[2 * k]
  + residualGain * latentResidual[2 * k - 1];
der(latent[2 * k]) =
  freq[k] * latent[2 * k - 1] - damping * latent[2 * k]
  + residualGain * latentResidual[2 * k];
```

Run it in the guide:

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.neural_latent_oscillator.toml
```

Or from the repository root:

```bash
rumoca sim -c examples/simulation/rumoca-scenario.neural_latent_oscillator.toml
```

With `nLatent = 8`, `nFeature = 10`, and `nObserved = 3`, hidden width `H`
gives:

```text
W1:   H x 10
b1:   H
Wmid: H x H
bmid: H
Wdyn: 8 x H
bdyn: 8
Wobs: 3 x H
bobs: 3
total = H^2 + 23H + 11
```

The default width of 128 gives 19,339 coefficients. Set `nHidden = 256`
for `71435` coefficients or `nHidden = 512` for `273931`. Keep the same
output grid and model horizon when comparing these configurations.

[correll-neural-odes]: https://medium.com/correll-lab/neural-odes-a-review-35457d66ea2b
[neural-ode-paper]: https://papers.neurips.cc/paper/7892-neural-ordinary-differential-equations
[lotka-volterra-sciml]: https://arxiv.org/html/2411.06858v1
[latent-ode-paper]: https://arxiv.org/abs/1907.03907
