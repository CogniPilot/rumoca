# Reproduce two robot PPO updates on MuJoCo Warp 4.1

Start with one short update. Inspect what the policy actually received,
then replay it through Rumoca on the same GPU. Keep timing and tensor
recording in separate processes. Each example uses 24 decisions per
environment, four 5 ms physics ticks per decision, and five PPO epochs
with four minibatches per epoch.

| | MicroDuck | AgiBot A3 Ultra |
|---|---|---|
| Task | Pollen velocity2, rough terrain and backlash | SONIC 089 flat velocity tracking, 0.25 m/s forward |
| Initial learner | [Pollen checkpoint 3750](https://huggingface.co/pollen-robotics/microduck-training/tree/f6514b130383bca68e1ff456e398e0915849364f/bundles/velocity2/441tzs6d_3750) | Fresh networks with MJLab's seed |
| Observations, actor / critic | 61 / 76 | 32 / 32 |
| Actions | 14 | 29 |
| Learner | Pollen's RSL-RL 5.0.1 | RSL-RL 5.5.2 with MJLab's G1 flat PPO preset |
| Native verification | Forward passes with captured weights and statistics | Forward, backward, Adam, and a separate live physics check |

Both have normalized inputs, 512/256/128 hidden layers with ELU,
a Gaussian actor and a scalar value head. Both use a clipped value loss,
clip 0.2, entropy coefficient 0.01, discount 0.99, GAE lambda 0.95,
gradient norm limit 1 and adaptive learning rate with target KL 0.01.
The [release settings](https://huggingface.co/pollen-robotics/microduck-training/blob/f6514b130383bca68e1ff456e398e0915849364f/bundles/velocity2/441tzs6d_3750/wandb_config.yaml)
and [MJLab preset](https://github.com/mujocolab/mjlab/blob/ee7df0329cac999e9dec69415ee2346151fc9be9/src/mjlab/tasks/velocity/config/g1/rl_cfg.py)
are independent sources. The AgiBot task uses the
[Modelica reward, observations and actuator equations](agibot_speed/Agibot089PolicySignals.mo)
on both sides. It is a custom training case, without a pretrained SONIC policy.

## Prepare the GPU

From the repository root enter `nix develop .#ci-template-cuda` and follow
[the reference setup](rl-reference-setup.md) in the same shell. The setup
pins both external learners, the bundle, XML, collision meshes, and a shared
4.1.0 physics overlay. Both upstream trainers originally used different
versions of MuJoCo Warp. Label results **4.1 compatibility**. Keep the exact
GPU name, driver, clocks, toolchains and Git commit with each run.

```bash
export CUDA_VISIBLE_DEVICES=0 OMP_NUM_THREADS=1
nvidia-smi
git rev-parse HEAD
cargo build --locked --profile msl-fast -p rumoca --bin rumoca
RUMOCA="${CARGO_TARGET_DIR:-$ROOT/target}/msl-fast/rumoca"
BUILD=$(mktemp -d "$REFS/checks.XXXXXXXX")
echo "$BUILD"
```

Use a new output directory on each invocation. First use can compile Warp
kernels for several minutes. Wait for the learner summary before judging a
run. Simulation rate counts one transition per world per policy decision,
regardless of physics substeps or minibatches.

## Resume a MicroDuck walking policy

The task is `Mjlab-Velocity2-Rough-Backlash-MicroDuck`. The runner verifies
the training source revision and bundle checksums, checks the recorded
learner and simulation configuration, then restores the actor, critic,
observation statistics, Adam state and curriculum counter. The environment
starts a new set of episodes. The checkpoint does not resume each world's
exact trajectory.

```bash
pollen=(verify microduck-pollen "$POLLEN" "$BUNDLE")
pollen_env=(--python "$POLLEN_PYTHON" --libraries "$WARP41")
cargo xtask "${pollen[@]}" "$BUILD/duck" "${pollen_env[@]}" \
  --worlds 4 --updates 1 --capture
cargo xtask verify cuda-mjlab-policy "$RUMOCA" "$BUILD/duck-replay" \
  --check --capture "$BUILD/duck" --cublas-lt "$POLLEN_BLAS/libcublasLt.so.12"
```

Four worlds produce 96 transitions and 20 Adam steps. The capture saves
the initial moments, chronological sampled actions, returns, advantages,
minibatch permutation, gradients and updated parameters. The Rust replay
uses two input widths of the [same Modelica network](agibot_speed/MjlabPolicy.mo).
It checks normalization, four affine layers and three ELUs on 44 actor and
45 critic calls. The extra critic call bootstraps the final value. Each
call reloads its recorded inputs, statistics and parameters. Matching these
values establishes forward arithmetic only. Native rough terrain, backlash,
observation updates, returns and optimizer evolution still need an independent
closed-loop check.

On an RTX 3090 the four-world check started at Adam step 75,020.
It compared 1,075,392 actor values and 1,084,020 critic values.
All FP32 bit patterns matched. The last lines for each network should
show equal counts on the two sides of `policy bitwise=`.

To measure the external trainer at the release batch size, run the following
with an idle GPU. The first iteration includes startup work. Each later
iteration consumes the previous one's learned weights.

```bash
cargo xtask "${pollen[@]}" "$BUILD/duck-reference" "${pollen_env[@]}" \
  --worlds 4096 --updates 4
```

The output reports the full window and a second rate excluding the first
update. `training.bin` holds little-endian u32 worlds, decisions per world
and Adam steps, then f64 elapsed seconds. `elapsed.bin` holds cumulative
f64 seconds at each update. A flat-ground linear-policy benchmark exercises
a different system and cannot supply the native half of this ratio.

## Train an AgiBot velocity controller

Set `MSL_ROOT` to the extracted Modelica Standard Library 4.1.0 root and
`CUDA13` to CUDA 13.4.92 with CCCL 3.4.3. Keep the shell's NVCC 12.9.86
for the learner. The task build uses binary64 ports and binary32 typed
calls, identical to the native controller. Its layout is TOML.

```bash
device=(--nvcc "$CUDA13/bin/nvcc" --cccl-include "$CUDA13/include/cccl"
        --cudart-dir "$CUDA13/lib")
cargo xtask verify cuda-mjlab-signals "$RUMOCA" "$MSL_ROOT" "$BUILD/task" "${device[@]}"
signals="$BUILD/task/signals/policy_signals.cubin"
agi=(verify mjlab-agibot "$MJLAB" "$ASSETS" "$signals"
     --python "$MJLAB_PYTHON" --warp41-libraries "$WARP41")
cargo xtask "${agi[@]}" --worlds 32 --updates 1 --repeats 1 \
  --deterministic --capture-policy "$BUILD/mlp-reference"
cargo xtask verify cuda-mjlab-policy "$RUMOCA" "$BUILD/mlp-replay" \
  --check --capture "$BUILD/mlp-reference" --cublas-lt "$BLAS/libcublasLt.so.13" \
  --curand-include "$BLAS/../include"
cargo xtask "${agi[@]}" --worlds 32 --updates 2 --repeats 1 \
  --deterministic --capture-sampling "$BUILD/sequence"
```

At 32 worlds the first update contains 768 transitions. The learner
check on an RTX 3090 matched the sampled actions, log probabilities,
returns and normalized advantages. It also matched the 20 minibatches
across 50,491,660 FP32 and 40 FP64 values. These checks use recorded
observations and rewards. The next check computes them from live physics.

Use the [live physics procedure](agibot_speed/README.md#check-mjlab-motor-commands-and-native-physics)
with a **32-world** implicitfast trace and the same capture width. It requires
the additional native dynamics builds listed there. First check all 96 ticks
and the full update. Then check two consecutive updates using
`--mjlab-updates 2 --mjlab-check-sampling "$BUILD/sequence"`. A mismatch
stops the comparison. Each capture records its physics release. The native
runner selects the corresponding collision and dynamics path and rejects
mixed releases. Pre-marker AgiBot captures are treated as legacy 4.2.0.

For a small paired run, first build `check_mjlab` as in the live physics
procedure. Use the same values of `BUILD`, `BLAS` and `MSL_ROOT` throughout.
Run the following two commands one at a time.

```bash
cargo xtask "${agi[@]}" --worlds 32 --updates 2 --repeats 5
cargo xtask verify cuda-sonic-newton-init "$RUMOCA" "$MSL_ROOT" \
  "$BUILD/check-32" "${check_mjlab[@]}" --mjlab-samples 5 --mjlab-updates 2 \
  --mjlab-check-sampling "$BUILD/sequence" --compare-atomic-scatter
```

Each sample contains 1,536 policy transitions and 40 Adam steps. The
ordered native path must pass the deterministic checks before the atomic
run starts. The atomic path uses the same training schedule with unordered
floating-point sums. Its outputs can differ. This small batch is sensitive
to CPU scheduling and framework overhead.

One RTX 3090 run with driver 595.71.05 produced these wall-clock rates.
The reference ran first, followed by ordered Rumoca and atomic Rumoca.
Each row has five warmed samples with zero falls.

| 32 worlds, rollout + PPO | Median transitions/s | Range | Median / reference |
|---|---:|---:|---:|
| MJLab, default MuJoCo Warp 4.1 | 1,223 | 1,020–1,678 | 1.00× |
| Rumoca, ordered | 4,686 | 4,678–4,732 | 3.83× |
| Rumoca, atomic | 5,265 | 5,152–5,590 | 4.31× |

The reference uses RSL-RL's normal optimizer initialization during the
first update. Rumoca preallocates its optimizer buffers. These numbers
include framework costs and only describe this batch size. Only the
ordered path checked the two updates against deterministic Warp bit for
bit. The atomic path checked the random sequence, finite state and
parameter changes.

### Check the wider rollout

Reuse the initial 32-world policy and pose. Record the independent
sequence at exactly the number of worlds in the live check.

```bash
cargo xtask "${agi[@]}" --worlds 256 --updates 2 --repeats 1 \
  --deterministic --capture-sampling "$BUILD/sequence-256"
cargo xtask verify cuda-sonic-newton-init "$RUMOCA" "$MSL_ROOT" \
  "$BUILD/check-256" "${check_mjlab[@]}" --mjlab-live-worlds 256 \
  --mjlab-samples 5 --mjlab-updates 2 --mjlab-check-sampling "$BUILD/sequence-256"
```

On the RTX 3090 the ordered check matched all 192 ticks across two
updates, including solver counts and limit flags. Seven worlds reached
the solver iteration limit. No worlds fell. Both updates also matched
the action samples, log probabilities, returns, advantages, loss metrics,
observation statistics, parameters, Adam moments and learning rate bit for
bit. The check compares the numerical outputs. Kernel instruction bytes
and launch geometry can differ.

The same learner build accepts both widths. A minibatch has
1,536 rows at 256 worlds. The scalar reduction uses 256 threads and
each hidden-layer bias combines 24 partial sums. The observation means
and variances each combine 24 partials over 6,144 rows. The order matters
for the next rollout because both networks consume these statistics.

For timing, repeat the default-mode reference command with 256 worlds
and five samples. Add `--compare-atomic-scatter` to the native command
to time both modes. The faster of two MJLab runs is the denominator here.
Both native modes completed 12,288 transitions per sample.

| 256 worlds, rollout + PPO | Median transitions/s | Median / reference |
|---|---:|---:|
| MJLab, default MuJoCo Warp 4.1 | 9,843 | 1.00× |
| Rumoca, ordered | 26,356 | 2.68× |
| Rumoca, atomic | 31,503 | 3.20× |

The first MJLab run overlapped CPU compilation. An independent repeat
without that build measured 9,001 transitions/s. The native runs used
the GPU separately. The atomic result has no bitwise physics guarantee.

## Measure the same work

For throughput, restore default Warp mode by omitting `--deterministic`.
After the small ordered test, use the same batch size, update count and
repeat count in [the native large-batch run](agibot_speed/README.md#measure-a-larger-training-batch)
and the reference. For example, to collect an independent sampling check
and a separate timing on the reference, use these commands.

```bash
cargo xtask "${agi[@]}" --worlds 8192 --updates 2 --repeats 1 \
  --capture-sampling "$BUILD/large-sampling"
cargo xtask "${agi[@]}" --worlds 8192 --updates 2 --repeats 5
```

Pass `--mjlab-check-sampling "$BUILD/large-sampling"` to the live native
run. The default-mode capture stores the initial weights, all 24
observation frames, the bootstrap frame, rewards and termination flags.
Before warmup, Rumoca checks the starting weights and runs its learner
on these inputs. Each update carries the weights, learning rate, running
statistics and Adam state into the next one. A mismatch stops the run.

After the check, Rumoca resets the learner and runs live physics for
warmup and timing. It checks random draws and permutations at the deployment
width. Matching the learner on recorded observations leaves full physics
parity at that width unproven. Legacy captures without observations or
initial parameters check only the random draws and permutation. Record
any solver limits, falls and resets. Report ordered and atomic results
separately. Keep validation copies, compilation and graph warmup outside
both timers. Include collection, rewards, returns, PPO and synchronization
on both sides.

For 8,192 worlds and two updates, divide **393,216** by the timed seconds
for each sample. Divide the median native rate by the median reference
rate to obtain the speedup. Report both rates, spread across repetitions,
memory use, hardware and any failed checks. A short update measures
throughput. Learning quality requires a separate comparison over multiple
seeds at a shared evaluation score.

### RTX 3090 result at 8,192 worlds

These runs used the SONIC 089 task, Warp 4.1.0 compatibility configuration
and RSL-RL 5.5.2 schedule. Each row reports five warmed wall-clock samples
with two consecutive updates per sample, including all 40 PPO minibatches.
All three runs finished without falls.

| 8,192 worlds, rollout + PPO | Median transitions/s | Range | Median / reference |
|---|---:|---:|---:|
| MJLab, default MuJoCo Warp 4.1 | 71,767 | 69,995–72,490 | 1.00× |
| Rumoca, ordered | 64,993 | 64,742–65,285 | 0.91× |
| Rumoca, atomic | 88,462 | 88,329–88,602 | 1.23× |

The reference and both native modes reported solver iteration limits.
In the timed native runs, 302 worlds reached the limit with ordered
reductions and 298–315 with atomic reductions. Peak memory was not
measured. The two native modes differ in the order of the Hessian and
generalized force reductions. The faster atomic mode can produce
different trajectories on repeated runs.

At this width the deterministic Warp workspace exceeded its signed
32-bit array limit. On the recorded default-mode inputs, both native
checks matched the initial weights and the outputs of both PPO updates
bit for bit, including the final Adam moments and learning rate. Each
update reduced 196,608 advantages in 24 groups. The largest run that
checked every physics tick against deterministic Warp used 256 worlds.
