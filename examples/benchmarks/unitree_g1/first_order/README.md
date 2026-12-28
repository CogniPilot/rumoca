# G1 joystick training with simulator gradients

This experiment runs the [NablaPO joystick recipe](https://github.com/sailab-ai/NablaPO/blob/7519cca7154688844a46f1864e962f509298730f/configs/demos/joystick_early.toml)
from [Lu et al.](https://arxiv.org/abs/2611.39503) with its NablaEngine
forest backend. It is separate from the [shared PPO learner](../README.md).
The original and shared modes both run the external JAX trainer. Modelica
supplies history addresses in shared mode and an optional tracking score
for the gradient experiment.

## Reproduction

Use a dedicated checkout at `7519cca7154688844a46f1864e962f509298730f`
of [NablaPO](https://github.com/sailab-ai/NablaPO). Set `NABLAPO` to
its absolute path, `NABLAPO_PY` to the absolute interpreter path from
its `scripts/setup_env.sh` environment and `MENAGERIE_DIR` to the
MuJoCo Menagerie checkout verified by its `scripts/setup_menagerie.sh`.
The reference uses Python 3.12, the pinned CUDA 12 environment and
NablaEngine 1.0.5. The physics backend uses the G1 Menagerie constants
and ten solver iterations. Record GPU, driver and allocator for each run.

From the Rumoca repository, enter `nix develop .#ci-template-cuda`.
Set `RUMOCA` to the absolute path of the compiler built from this checkout.
Choose a fresh output directory for each run.

```bash
export MENAGERIE_DIR CUDA_VISIBLE_DEVICES=0 MUJOCO_GL=disable
export XLA_PYTHON_CLIENT_ALLOCATOR=cuda_async XLA_PYTHON_CLIENT_MEM_FRACTION=0.875
out=$(mktemp -d)
for mode in original shared; do
    cargo xtask verify nabla "$NABLAPO" "$out/$mode" --python "$NABLAPO_PY" \
        joystick --worlds 2048 --collectors 2048 --seed 0 --updates 32 \
        --replay "$mode" --compiler "$RUMOCA"
done
cargo xtask verify nabla "$NABLAPO" "$out/check" --python "$NABLAPO_PY" \
    joystick --worlds 2048 --collectors 1024 --seed 0 --updates 12 \
    --replay check --compiler "$RUMOCA"
```

The published learner and collector widths are both 4,096. Their original
FIFO alone takes about 20.4 GiB. Size the **pair** to fit the same card.
A larger successful run after the other layout exhausted memory establishes
capacity only. Alternate run order and repeat with several seeds before
reporting a speed ratio. Use `--report-only` before `joystick` with the
same arguments to audit an existing result.

## Native derivative check

The following independent check uses the same G1 tree model as the forward
deployment. Set `MSL` to the absolute path of the Modelica Standard Library
source root. Run in the CUDA shell above with a compiler from this checkout.

```bash
cargo xtask verify cuda-g1-pullback "$out/gate" --compiler "$RUMOCA" \
    --msl "$MSL" --nvcc "$(command -v nvcc)"
```

This asks the compiler for selected reverse functions of the original pure
Modelica calls. Each device call receives the forward inputs and a seed with
the shape of the output. It returns the primal output and one sensitivity
per real input, with each input's shape. The check compares those values
against independent centered differences of the device primal at 13
smooth points per operator. It requires bitwise replay of the primal and
two identical device runs. The scaled tolerance is 0.001 relative to one
plus the magnitude of the difference estimate. A missing requested reverse
function fails the build. There are 6,240 scalar checks across 32 operators.

[CapsuleLoads](../../../../modelica/Rumoca/MultiBodyLie/CapsuleLoads.mo)
projects accepted contact derivatives into forces and moments. A separate
test compares those loads against the compiler's reverse AD on 12 floor,
sphere and capsule configurations, two normal modes and each of the 13
unit output seeds. The 312 comparisons use a scaled tolerance of 0.00002.
These derivatives hold the discrete feature fixed. At a tie they describe
the chosen branch only.

### Compare forward and reverse implementations of the same VJP

```bash
cargo xtask verify cuda-g1-pullback "$out/modes" --compiler "$RUMOCA" \
    --msl "$MSL" --nvcc "$(command -v nvcc)" --worlds 2048 --tune-ad
```

The command builds both implementations, verifies them, measures the
32 operators and compiles the scheduler's choices from `selected.toml`.
It repeats the numerical checks on a fresh seed and times all three
modules on the same held-out inputs. Each timing covers a complete
seeded product. The graph includes 64 ordered launches. The test discards
warm-ups and balances launch order across 18 measured rounds. Raw event
times are in `fit-runs.tsv` and `validation-runs.tsv`. Variants 0, 1 and
2 are forward, reverse and selected, respectively.

To avoid changing arithmetic on a noisy tie, the deployment costs use the
upper quartile for forward and the lower quartile for reverse. The summary
files report medians. In `validation.tsv`, `slowdown` is the median of the
chosen direction in its forced build divided by the faster forced median.
`elapsed_ns` measures the separately compiled selection. Inspect both
numbers to distinguish selection errors from changes in generated code.
The inputs exercise smooth domains and the timings isolate individual
operators. A fused control interval has a different call table, memory
footprint and execution profile. Measure it separately.

### Constrained step and control interval

For the next check the compiler builds [G1Sensitivity](../G1Sensitivity.mo)
from the forward tree, [HingeSensitivity](../../../../modelica/Rumoca/MultiBodyLie/HingeSensitivity.mo)
and the same pure operators. The backward pass solves two transposed systems
using the accepted Newton active set and the implicit drive. It differentiates
the motion and the contact witnesses, including the constraint residuals.
Each discrete contact decision stays fixed. The acceleration warm start
initializes the next solve and carries no gradient.

```bash
step=(verify cuda-g1-pullback "$out/step" --step --compiler "$RUMOCA"
      --msl "$MSL" --nvcc "$(command -v nvcc)")
cargo xtask "${step[@]}"
```

This tests all 36 position, 35 velocity and 29 control entries at four
poses including free motion, a joint limit, floor contact and the contact
impedance transition. The maximum difference divided by one plus the larger
magnitude must stay below or equal to 0.002. Perturbations that change
contact or constraint counts fail. A separate saturated drive check exercises
the walking recipe's velocity derivative.

For an independent reference use the [G1 NablaEngine setup](../../robot-comparisons.md#reproduce-the-reference-runs)
and its source revision. The external engine is needed only to produce
the captures. Use the same GPU and driver for capture and replay.

```bash
for n in 1 4096
do
    cargo xtask verify nabla "$ENGINE" "$out/states-$n" --python "$ENGINE_PY" \
        g1 --worlds "$n" --read-stages
    cargo xtask "${step[@]}" --replay --reference "$out/states-$n" --worlds "$n"
done
```

This uses the [reference adjoint](https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/adjoint.py)
with normal mode 0 and velocity clamping enabled. Hold the command for
four physics ticks, seed the last position and velocity, and sum all
four contributions to the command gradient in reverse time. Compare
every world including refactored, unconverged and singular solves.
One CUDA graph keeps the four forward steps, accepted factors, backward
sweep and command accumulation on the device. A second path runs one
tick at a time and reconstructs the factors. The host sends the partial
gradient back as a seed at each tick so both paths use the same fused
multiply-add for command accumulation. Intermediate forward outputs and
the final gradient must match bit for bit between the two Rumoca paths.
The external comparison also requires identical FP32 bits for finite
states, warm starts and all three gradients, along with exact iteration,
contact and row counts.

### Walking dynamics

The joystick task in the pinned NablaPO checkout uses NablaEngine 1.0.5's
forest backend. Run the same states and terminal seeds through its actual
training physics with the environment from the reference run above.

```bash
for n in 1 4096
do
    cargo xtask verify nabla "$NABLAPO" "$out/forest-$n" --python "$NABLAPO_PY" \
        joystick-gradient --inputs "$out/states-$n" --worlds "$n"
    cargo xtask "${step[@]}" --replay --reference "$out/states-$n" --worlds "$n" \
        --walking-reference "$out/forest-$n"
done
```

This recipe freezes the normal derivative below 1 mm separation (mode 3)
and retains velocity feedback at saturation (`clamp_kv=0`). The forward
path uses the forest's affine drive evaluation order and adds
`1e-6` to the squared segment length for sphere–capsule projection. The
default reference path keeps the original projection and drive.
The external capture checks that taping leaves the final states unchanged.
Replay applies the same bitwise checks for all four ticks. The walking
check also seeds all 532 final motion outputs, including normalized pose,
body positions, orientations, spatial velocities and subtree centers of
mass. It compares those outputs, their contribution to the state seed and
the full position, velocity and command gradients against the pullback of
the external training step.

On an RTX 3090 (sm_86), the one-world and two 4,096-world suites passed
all 189 channel comparisons with zero bit differences. The suites reuse
the free-motion case and have distinct contact inputs. Rounding, operation
order and solver settings matter for this check. Revalidate after changing
the toolchain, device or reference version. These are synthetic dynamics
tests. They exclude observation history, policy, rewards, resets, optimizer
updates and measurements of training throughput.

### Walking reward and observations

[The Modelica task](../G1Joystick.mo) consumes the final motion from a
forest step, a previous and a proposed action, sampled episode parameters,
a gait clock and a stride velocity. The pinned `joystick_early` demo
enables 23 reward terms including the arm curriculum. Use the same
checked captures as the dynamics comparison.

```bash
task=(verify cuda-g1-pullback "$out/task" --objective --compiler "$RUMOCA"
      --msl "$MSL" --nvcc "$(command -v nvcc)")
cargo xtask "${task[@]}" --compile-only
for n in 1 4096
do
    cargo xtask "${task[@]}" --replay --reference "$out/states-$n" --worlds "$n" \
        --walking-reference "$out/forest-$n"
done
```

The 225 outputs include the weighted terms, termination penalty, total
reward, termination flag, 170 critic features and 29 motor targets. Check
two reverse products with respect to all 627 input values. One seeds only
the total reward. The other seeds every output independently. The gait
clock and frozen arm targets stay fixed in the backward pass, as they do
in the reference. Sampling covers standing and moving commands, delayed
actuation, saturation, variable gains and different arm weights.

The comparison runs the pinned trainer's JAX setup, including its highest
matrix precision. Evaluate each scalar objective separately. On the RTX
3090, staging two pullbacks from the same tape together changed some
batched wrist quaternion gradients. Separate calls agreed with centered
differences and single-world differentiation. Before recording any
reference, check the inner products of a forward derivative and each
reverse product per world. Divide the absolute difference by one plus
the sums of the absolute products on both sides and reject values above
`1e-5`.

For each group of outputs require a maximum `abs(actual - ref)/(1 + abs(ref))`
below `1e-4` and either a relative L2 error below `1e-4` or a maximum scaled
error below `1e-6`. Reject nonfinite values. The one-world suite and both
4,096-world suites passed 252 group comparisons with maximum scaled
error below `1.97e-7` on task seed 20261228. The synthetic stride velocities and action pairs
isolate the local task derivative. This test does not measure the speed or
learning quality of the full policy update.

### One full action and its gradient

Build both the physics and task modules above. Attach the physics module
to the task check to run the interval in one CUDA graph.

```bash
for n in 1 4096
do
    cargo xtask "${task[@]}" --replay --reference "$out/states-$n" --worlds "$n" \
        --walking-reference "$out/forest-$n" --interval-cubin "$out/step/adjoint.cubin"
done
```

Each world starts with the same pose, velocity, acceleration warm start,
two sampled actions and a pelvis history sample in both engines. Modelica
applies actuation delay and gain randomization, clips the target, advances
four constrained ticks and computes the sensor frame before the push.
The next physical state includes the push. The objective supplies all
23 weighted rewards, a termination penalty, total reward, termination
flag and the critic observation. Its pullback seeds the kinematics and
four saved physical steps, then propagates through the held motor target.
The reverse sweep returns derivatives for the starting pose and velocity,
both actions and the historical pelvis position. Intermediate arrays stay
on device until verification.

The external reference samples commands, history age, noise and push
events. These are fixed inputs to the native graph. The first-order
logistic expansion at the current sole and ankle heights uses
`y * (1 - y)` for a sigmoid with value `y`. This tests first derivatives
only. No policy update, controller network, history rollover or episode
reset is timed here.

Replay twice with the same buffers. Require identical output bits,
then compare the commands, acceleration warm starts, sensor frames
and next states bitwise against the external reference. Also run the
physics pullback with the reference motion cotangent. Its floating-base
position and all velocity gradients must match bit for bit. The
end-to-end task gradients include the effect of FP32 reward arithmetic
and use the group tolerances above.

For this correctness check `joystick-gradient` requests deterministic XLA
reductions by default. Record the reduction mode and `--task-seed` (default
20261228) with the capture. `--default-reductions` retains the usual parallel
reductions for comparison. Separate captures with identical inputs and
seeds can then differ in the last bits, especially for gradients summed
over several collision pairs on one body.

The CUDA task build matches the arithmetic of the captured XLA kernels
for FP32 division and square root (`--prec-div=false --prec-sqrt=false`).
Automatic fusion of multiply and add remains disabled. The Modelica
geometry functions request it explicitly for the contractions in the
rotation of fixed offsets. These flags are local to the objective comparison.

On an RTX 3090 the complete check passed 27 batches across task seeds
20261228, 398765 and 48107511. Each seed uses the original one-world set
and two sets of 4,096 worlds with distinct contact cases and a common
free-motion case. With deterministic reference reductions the largest
scaled errors were `8.79e-5` or less for the initial position gradient and
`3.39e-6` or less for the proposed action gradient. Those bounds are
empirical. The pose broadcast in the arm clearance term groups the
reverse sums by limb. Order matters because a small difference in the
sensor seed can grow across four contact solves.

### Differentiate a window of actions

Run the original NablaPO `make_window` objective with a fixed sequence of
actions. The policy returns zero and the objective receives every action
through its perturbation input. Turn off extra action noise for this
test and use the height above the standing root as a linear value probe.
The reference generates initial and reset states, disturbances and actions.
Only the first timer expiries and a subset of episode counters are shortened
to exercise command changes, pushes and resets in a short window.

```bash
for n in 1 32 4096
do
    cargo xtask verify nabla "$NABLAPO" "$out/window-$n" --python "$NABLAPO_PY" \
        joystick-window --worlds "$n" --horizon 64 --seed 20261228
    cargo xtask "${task[@]}" --replay --interval-cubin "$out/step/adjoint.cubin" \
        --window-reference "$out/window-$n" --worlds "$n"
done
```

The native graph advances the gait clock, selects a historical pelvis
position, steps the plant, records the next sensor frame and evaluates
the pre-reset reward. `Rumoca.ReinforcementLearning.DiscountedWindow`
carries the running return and discount between decisions. A timeout
bootstraps from the last pre-reset observation. A physical termination
earns its final reward. Neither event carries a future state gradient
into the previous episode. The reverse sweep reconstructs the four-tick
tape at each interval. It routes delayed gradients to the original pelvis
sample and carries state and previous-action gradients into the preceding
decision. All transitions and their reverse sweeps run on the GPU.
Verification reads the results and sums per-lane loss contributions on
the host.

For this seed, the RTX 3090 passed the 64-step test at all three widths.
At 4,096 worlds the relative L2 error across 7,602,176 action derivatives
was `1.46e-6` or less. The final poses, velocities, warm starts, two
histories and all reset decisions matched bitwise. The largest scaled
error in goal features was `1.10e-5` or less. The external solver reported
3,986 nonconverged records out of 2,097,152 recorded ticks including
rematerialization. All were retained. No rows were singular or nonfinite.
The test covers state propagation and action derivatives. It excludes
network fitting, policy feedback, sampling the replay buffer and training
throughput.

### Differentiate a policy window

Use the same task and step modules for a closed-loop check against the
`demos/joystick_early` actor and critic. Set `CUBLAS` to the path to the
trusted cuBLAS library used by the reference. Record its version and
the CUDA compiler versions with the results.

```bash
for stage in regression projection
do
    cargo xtask verify cuda-action-targets "$out/$stage" --stage "$stage" \
        --compiler "$RUMOCA" --nvcc "$(command -v nvcc)" --arch sm_86
done
for n in 1 32 2048 4096
do
    cargo xtask verify nabla "$NABLAPO" "$out/policy-$n" --python "$NABLAPO_PY" \
        joystick-window --policy --worlds "$n" --horizon 64 --seed 20261228
    cargo xtask "${task[@]}" --replay --interval-cubin "$out/step/adjoint.cubin" \
        --window-reference "$out/policy-$n" --worlds "$n" \
        --policy-modules "$out/regression/fit.cubin" "$out/projection/targets.cubin" "$CUBLAS"
done
```

The reference supplies two independent initial states per lane, the
initialized parameters and the random draws, including the command and
gait multipliers selected in the reference. The native graph decides
when to consume them. This isolates control and physics from differences
in random number generation. The test advances the first timer expiries
and sets some lanes close to timeout to exercise resets.

The CUDA graph computes actions from the goals and ten sensor frames.
The reverse sweep propagates the value gradient, clips the policy
cotangent by the per-step median rule and accumulates all affected
frames up to the last reset. The comparison reads the raw action
gradients before clipping. Matrix products use the reference library's
default reduction policy during rollout. The separate policy fitting
benchmark still requires FP32 partial sums. Add `--layers` to the
reference command to compare the first ten BF16 layer inputs bitwise
on a dense BF16 deployment. The trace is accepted only if instrumenting
the network preserved the first action. Use `--dump-hlo` to inspect
the optimized loss and pullback.

For single-world matrix-vector products the graph uses ordered sums for
short vectors and the code concatenation, and a fixed warp reduction
for wide columns. The CUDA adapter checks the data flow of the Modelica
exponential minus one before using the binary32 intrinsic. Use the same
NVCC 12.9.86 build from `.#ci-template-cuda` as for the MJLab learner.

RTX 3090, NablaEngine 1.0.5, JAX 0.12.0.1, 64 control intervals, 4
physics ticks per interval. All solver iteration limits are retained.
The counts include recomputation on the reverse sweep.

| Worlds | Seed | Action gradient relative L2 error | Maximum absolute error | Nonconverged solver records |
| ---: | ---: | ---: | ---: | ---: |
| 1 | 20261228 | 1.55e-6 | 3.84e-6 | 0 of 512 |
| 1 | 42 | 1.77e-6 | 1.26e-6 | 0 of 512 |
| 32 | 20261228 | 3.66e-5 | 1.17e-6 | 12 of 16,384 |
| 2,048 | 20261228 | 4.20e-5 | 4.73e-7 | 1,222 of 1,048,576 |
| 2,048 | 42 | 4.13e-5 | 4.77e-7 | 1,352 of 1,048,576 |
| 4,096 | 20261228 | 3.76e-5 | 2.37e-7 | 2,454 of 2,097,152 |

Errors are rounded up. Policy outputs, exploration actions, final physical
states, both histories and reset decisions matched bitwise in these runs.
The loss, rewards, value predictions and action derivatives are compared
numerically. The window uses frozen parameters and excludes replay
sampling and optimizer updates. It cannot establish training throughput.

At small batch sizes XLA sometimes splits the contraction dimension.
Different rounding at the activation boundary can change contacts after
several steps. The replay reads the recorded two- and four-way splits
from [the RTX 3090 profile](../deployments/rtx3090-policy.toml).
It pads the inner tiles to eight elements, issues one strided batched
product with FP32 partials, then sums in partition order. Separate GEMM
calls gave different answers on this device. Unlisted shapes use an
ordinary product. Use `--policy-deployment PATH` to test another profile.
The profile records choices seen with `joystick-window --dump-hlo`.
It does not predict the choices of other XLA builds or devices.

With the same seed 20261228, shorter four-interval runs at 4, 16, 64,
128, 256, 512 and 1,024 worlds also matched actions and final physical
states bitwise. The largest relative L2 error of the action gradients
across those short runs was 7.56e-6.

### Compare one complete policy and value update on fixed inputs

Build the four modules as above. Use a fresh output directory for the
reference. Both commands check the same horizon, seed, device, physics
configuration and file hashes before reporting a measurement.

```bash
for n in 1 2048
do
    cargo xtask verify nabla "$NABLAPO" "$out/update-$n" --python "$NABLAPO_PY" \
        joystick-window --policy --update --worlds "$n" --horizon 64 \
        --seed 20261228 --timing-repeats 7
    cargo xtask "${task[@]}" --replay --interval-cubin "$out/step/adjoint.cubin" \
        --window-reference "$out/update-$n" --worlds "$n" \
        --policy-modules "$out/regression/fit.cubin" "$out/projection/targets.cubin" "$CUBLAS" \
        --update --timing-repeats 7
done
```

Each timed sample starts from the same policy, initial states and empty
Adam moments. It includes a feedback window, the action gradient through
all physics steps, target projection, eight actor minibatches of 16,384
samples, five critic epochs of four minibatches, policy averaging and
observation statistics. At one world the actor still processes 131,072
examples with replacement. The number of transitions is only 64.

The native graph takes exogenous samples, reflection maps, learning rates
and minibatch indices from the reference. It computes the actions, targets,
gradients and parameters on device. It checks the live mask exactly. It
evaluates the critic on the entire frozen window before and after fitting.
It compares both mean squared errors and both explained variances
individually, as well as returns, normalizer state, losses, optimizer
moments and **changes** in weights, including the moving average. The
relative L2 tolerances are 0.0001 for targets and normalizer, 0.001 for
losses and critic diagnostics and 0.01 for parameter changes and moments. The scalar critic readout consumes the last hidden
activation in FP32. Rounding it to BF16 before the dot changed the
single-world critic loss beyond tolerance.

The reference writes `timing.tsv` and the CUDA runner prints
`repeat=… elapsed_ns=…`. Use the median synchronized wall time after
warmup. Divide worlds times horizon by elapsed seconds for control
transitions per second. Neither measurement includes code generation,
fixture I/O, graph capture or validation. The reference still computes
its random samples and permutations. Rumoca replays those inputs.
Neither run collects
a replay buffer or continues to a second learned policy. Measure those
costs and validate learning curves before reporting training speed.

## What changes

Each collector retains 1,000 states. Each state observes a sliding window
of ten proprioceptive frames and a second window of 96 pelvis samples.
`Rumoca.ReinforcementLearning.ReplayHistory.address` defines the ring
indices, order and reset boundary. Rust evaluates the compiled function to
produce the gather tables. The extra nine and 95 slots keep the oldest
readable windows intact. The comparison adapter supplies those indices to
the original sampler and preserves its random draws. Shared replay requires
about 4.7 GiB at full width. No history field is quantized.

The diagnostic retains both layouts in the same process, compares the
float bits of both histories on every sampled start and waits for all
checks before accepting the run. It needs more memory and is excluded
from timing. The check covers the sampled inputs. Independent runs of the
GPU trainer can diverge numerically even from the same seed.

## What counts

Each learner update rolls out 64 control decisions per world, propagates
the simulator gradients, fits the action targets with eight Adam steps
and trains the critic. Count only learner decisions in the numerator.
The denominator is elapsed training time between the second completed
update and the last completed update. It includes collection and learning.
The upstream clock excludes compilation and evaluation. Report cold start
and evaluation separately. Keep the forward iteration-limit count visible.

A short run checks throughput. For learning, follow the
[published acceptance test](https://github.com/sailab-ai/NablaPO/blob/7519cca7154688844a46f1864e962f509298730f/docs/results/demos/joystick.md).
The same EMA checkpoint must have mean planar error at most 0.10 m/s
over the 15 commands, zero falls without randomization and at most 12
falls in 240 randomized episodes. Each evaluation runs for ten seconds,
scoring the last eight. Compare time to the first passing evaluation
and report unsuccessful runs. Preserve the evaluation cadence and also
inspect yaw error and gait, including double support at speed.

## Policy experiments

The unmodified actor has two networks, each with hidden widths 2,048,
1,024, 512 and 256. Use `--actor-hidden 512,256,128` to test both at a
smaller width. `--target-batch` changes the number of rows sampled in each
regression step, and `--target-steps` changes the number of such steps.
The defaults remain 16,384 rows and eight steps. These flags are explicit
algorithm changes. They can be used with either replay layout. Repeat the
same flags in report mode. The verifier checks both the resolved recipe
and the exported policy architecture.

A sample command for a shorter experiment with the same 64-step returns,
solver, rewards, randomization and held-out command grids follows.

```bash
cargo xtask verify nabla "$NABLAPO" "$out/compact" --python "$NABLAPO_PY" \
    joystick --worlds 1024 --collectors 1024 --seed 0 --updates 1500 \
    --replay shared --compiler "$RUMOCA" --actor-hidden 512,256,128 \
    --target-batch 8192
```

Compare learning curves on the training clock. Timing the smaller policy
alone cannot establish a compiler speedup. To isolate the effect of replay,
run each architecture once per layout with the same dimensions and seed.

## Gradient experiment

Add `--tracking-guidance` to either replay layout and repeat it when
verifying the report. Keep all other options fixed in the paired run.
The Modelica function `VelocityTracking.broadTracking` computes a Cauchy
score. [TrackingGuidance.mo](TrackingGuidance.mo) uses a speed scale of
1 m/s and a weight of 0.5. The benchmark compiles the function through
the JAX ODE target and checks the emitted module against the registered
experiment. The comparison adapter restores the trainer's FP32 precision
before tracing the score.

For the coarse planar tracking term, the adapter adds the score minus
a copy with a stopped gradient. The added value is zero for finite inputs.
The derivative contributes velocity guidance even where the exponential
tracking term is flat. This is a biased training gradient. It changes the
optimization algorithm, so compare time to the original walking thresholds
and report it separately from fixed-work throughput. The command
distribution, scalar rewards and evaluation procedure stay unchanged.

## Native target verification

Capture the first complete training window with the original replay. This
records the policy output, loss gradients, physical scales, regression mask
and expected target from the upstream learner. The diagnostic also compiles
the Modelica projection for a Rust comparison. The callback is excluded from
timed tests.

```bash
cargo xtask verify nabla "$NABLAPO" "$out/trace" --python "$NABLAPO_PY" \
    joystick --worlds 2048 --collectors 2048 --updates 4 --capture-targets \
    --compiler "$RUMOCA"
cargo xtask verify cuda-action-targets "$out/device" --capture "$out/trace/targets" \
    --compiler "$RUMOCA" --nvcc "$(command -v nvcc)" --arch sm_86
```

The Rust and CUDA deployments use the same Modelica operators for gradient
lengths, clipping, physical RMS, gain and per-coordinate updates. A host
order statistic and a device radix selection find the two middle positive
lengths. The normalized directions receive a single batch-wide gain.
The replay checks every weight and requires absolute target error at most
`2e-6 * (1 + abs(reference))`. Device timing covers the resident projection
graph only. It omits the simulator, its adjoint and neural network training.

### Record the actor optimizer

Add `--capture-fit` alongside `--capture-targets` on a fresh run to
record the first policy update. This flag requires the original replay
and disables the throughput report. The observer leaves the upstream loss,
automatic differentiation, clipping and optimizer equations in place.
It captures both input feature arrays as BF16, the two masks, the signed
reflection maps, sampled rows, learning rates and the FP32 parameters. It
also records the first unclipped gradient and the final Adam moments.
The actor and moments use encoder layers followed by decoder layers, with
each row-major weight matrix followed by its biases.

The recorded row numbers index a single horizon in time-major order.
A replay starts from the captured policy and zero moments. The first
learning rate is zero during warmup. Checking the first gradient and
both moments is necessary to detect errors on that step.

### Replay a native policy fit

Set `CUBLAS` to an absolute path to the trusted cuBLAS shared library.
Make its dependencies available on the loader path. Use the trace above
with `--capture-fit` enabled.

```bash
cargo xtask verify cuda-action-targets "$out/actor" \
    --capture "$out/trace/targets" --stage regression --cublas "$CUBLAS" \
    --compiler "$RUMOCA" --nvcc "$(command -v nvcc)" --arch sm_86
```

The Rust runner captures one CUDA graph for all the Adam steps. Dense
products use BF16 inputs, FP32 accumulation and BF16 results. The
Modelica operators in `Rumoca.ReinforcementLearning` compute activations,
loss, derivatives, clipping and parameter updates in FP32. Every replay
starts from identical device buffers. The test checks the first gradient,
mean loss, parameter displacement and both uncorrected Adam moments
across all coordinates. The relative L2 limits are 0.1% for loss and 1%
for each vector. A zero reference requires a zero result. These are
numerical regression checks. Different matrix reduction orders can
produce different low bits.

The clock covers the gather, both reflected branches, the backward
sweep and the optimizer. Report the median of 25 synchronized wall
times alongside CUDA event times, after three warmups. Restore parameters
and moments outside each interval. The targets, sampled row IDs and
rates are inputs. This measurement excludes simulation, the simulator
adjoint, target generation, sampling, critic training, construction of
the graph and transfers.

The default pullback computes just the latent columns at the decoder
input. The remaining columns end at fixed observations. Use
`--full-adjoint` to time their derivatives as well. Use `--recompute`
to retain BF16 products and re-evaluate activation slopes on the
backward sweep instead of storing one FP32 slope per neuron. Both
choices use the same captured rows and numerical checks.

### Measure the upstream fit on the same rows

```bash
cargo xtask verify nabla "$NABLAPO" "$out/jax" --python "$NABLAPO_PY" \
    actor-regression --capture "$out/trace"
```

This control isolates the original JAX regression scan and supplies the
recorded targets and draws. It checks all parameters and optimizer state
bitwise against the full upstream update. A change of one FP32 ULP in
the final mean loss is allowed and both means are printed. A change to
the pinned scan or draw sequence invalidates the isolation procedure.
The output `wall.tsv` contains 25 synchronized samples after three
warmups. Compare these to the native wall times using the same capture
and the same device. Neither measurement is a training throughput.

### Check contraction precision

The actor uses BF16 operands and output storage with FP32 accumulation.
An FP32 compute type alone can still allow reduced-precision intermediate
reductions. The actor requests full-precision partial sums. To check the
actual products in one graph, set `CUBLAS_LT` to the corresponding trusted
cuBLASLt library from the same CUDA installation as `CUBLAS`.

```bash
cargo xtask verify cuda-action-targets "$out/products" --stage regression \
    --capture "$out/trace/targets" --cublas "$CUBLAS" --cublas-lt "$CUBLAS_LT" \
    --compiler "$RUMOCA" --nvcc "$(command -v nvcc)" --arch sm_86 --probe-products
```

The check reproduces the matrix shapes, transposes and pointer alignments
on separate allocations. Each contraction uses signed unit inputs chosen
so the exact result has magnitude one or two after cancellation. The
baseline must pass for every output. Only alternatives passing the same
check enter the interleaved timing rounds in `products.tsv`. Add
`--parallel-products` to also probe split contractions using FP32 workspace
partials. This option controls the probe only. It leaves the training graph
and its reduction policy unchanged.

This is a targeted regression check for lost precision. Validate the
real update separately against the recorded gradient and optimizer state.
Product timings omit all other kernels and cannot measure training speed.

### Substitute the Rust policy fit in a live reference update

Use this control to measure how a faster policy fit affects the full
learner. Build both native binaries from the same revision. As with any
executable code, supply only trusted artifacts. The adapter borrows
the reference runtime's CUDA context. It passes device pointers and
shapes to the Rust runner and uses a device event to order workspace
reuse when the upstream runtime changes streams.

```bash
cargo build --locked --profile msl-fast -p rumoca-exec-cuda --example actor_update
cp "${CARGO_TARGET_DIR:-target}/msl-fast/examples/libactor_update.so" "$out/actor/"
native=(--native-fit "$out/actor" --cublas "$CUBLAS")
cargo xtask verify nabla "$NABLAPO" "$out/check-fit" --python "$NABLAPO_PY" \
    actor-regression --capture "$out/trace" "${native[@]}"
common=(joystick --worlds 1024 --collectors 1024 --updates 32 --seed 0)
cargo xtask verify nabla "$NABLAPO" "$out/control" --python "$NABLAPO_PY" "${common[@]}"
cargo xtask verify nabla "$NABLAPO" "$out/substitution" --python "$NABLAPO_PY" \
    "${common[@]}" "${native[@]}"
```

The first check runs three updates, starting each from the *same*
upstream optimizer state for both implementations. It checks nonzero
moments and learning-rate progression. This isolates one-update
numerical errors. The live trial then feeds each implementation's own
outputs into the next step, including its own moments. The control and
substitution both run the original NablaPO simulator, adjoint, target
builder, random draws and critic. Timings include the handoff and all
device copies. The substitution is a mixed-engine experiment. It
cannot establish native Rumoca training throughput.

The run records hashes of the two deployment binaries and cuBLAS plus
the number of completed fits. Use the same flags and files for
`--report-only`. A missing fit, changed binary or unexpected substitution
invalidates the comparison. Use the short trials for timing only and
assess the walking threshold separately.
