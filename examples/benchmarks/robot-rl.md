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

### Measure cold physics builds

Use the same compiler, CUDA toolkit and thread count for both robots.
Set `MSL_ROOT` to the Modelica Standard Library 4.1.0 source root.
Run these checks separately from GPU training.

```bash
export RAYON_NUM_THREADS=4
cargo xtask verify microduck-cuda "$RUMOCA" "$MSL_ROOT" "$BUILD/duck-physics" \
  --compile-only --assemble
cargo xtask verify agibot-speed "$RUMOCA" "$MSL_ROOT" "$ASSETS" "$BUILD/agi-physics" \
  --compile-only --assemble
```

Each scene starts with an empty Rumoca cache. The first interval includes
fixture staging and CUDA source generation. The second ends when the NVIDIA
toolchain produces the physics cubin. Rust builds, controller and learner
kernels, data capture, graph setup and warmup are outside those intervals.
Use these small physics cases to track compiler regressions. The live
training builds below assemble additional kernels and reuse some inputs.

### Measure the training kernels

Use a fresh output directory for each invocation. Read `Newton CUDA build`
for AgiBot and `Walking CUDA build` for MicroDuck. These wall times cover
the requested stages, which can overlap. Adding individual stage times
would double count work. Record any prebuilt dynamics, reduction headers,
collision modules, controller and policy inputs. Reference capture, replay,
graph initialization and building the Rust tools are outside these timers.

* For AgiBot, omit `--replay-stages`. To include the learner, pass
  `--build-mjlab-policy /absolute/path/to/nvcc /absolute/path/to/include`
  and supply a fresh policy directory to `--mjlab-update`.
* For MicroDuck, omit `--replay-walking` and use a new
  `--walking-servo-build` directory. To include the hosted task and PPO
  kernels, use a new `--walking-policy-build` directory and add
  `--build-walking-policy --cccl-include "$CUDA/include/cccl" --cudart-dir "$CUDA/lib"`.

Each benchmark stage supplies its Modelica source roots explicitly. The
runner removes `MODELICAPATH` from the child compiler environment so an
installed library cannot silently change the inputs or be scanned again
for every kernel. This applies to both staged and full source roots.
Ordinary `rumoca` builds still honor your environment.

The default worker count is half the logical CPUs rounded up, capped at 16.
`--full-source-roots` defaults to one worker to limit peak memory. Pass
`--build-jobs 1` to serialize stage builds for diagnosis.

For incremental measurements, add `--build-cache "$BUILD/stage-cache"`
to both runs, keeping the same cache and changing the output directories.
Use absolute paths to the compiler and nvcc. The first run populates a
trusted local cache. Modelica hits reuse generated files for an unchanged
compiler, isolated package inputs and target templates. Full source roots
bypass this part. CUDA hits reuse a cubin after preprocessing with the
selected architecture and checking the compiler tools and flags. Count
the `Modelica cache hit` and `CUDA cache hit` lines separately. Omit
`--build-cache` for fresh builds without cache lookup or publication.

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

### MicroDuck results on an RTX 3090

The measurements below predate the compiler change that folds integer
lookup tables. See the [current comparison](robot-comparisons.md) for
the new short PPO measurements and raw samples.

With `--updates 5` at 4,096 worlds the Pollen reference completed 491,520
transitions and 100 Adam steps. It measured 17,051 transitions/s over
28.826 seconds, or 19,064/s excluding the first update. The actor and
critic both changed and the losses stayed finite. This run used the
default nondeterministic MuJoCo Warp 4.1 mode.

The [flat walking test](microduck_training/README.md#compare-one-hosted-walking-ppo-update)
uses 15 actuators, a linear actor and critic, six decisions per world
and five full-batch PPO epochs. Each of five timed samples restarted the
same update. All five ordered native samples matched the deterministic reference
for the final state, weights and Adam moments. The default reference
provides a separate throughput measurement.

| 8,192 worlds, flat walking | Median transitions/s | Sample range |
|---|---:|---:|
| Rumoca, deterministic reductions | 300,147 | 277,438–307,665 |
| Rumoca, nondeterministic gradient norm | 310,955 | 293,681–316,969 |
| MuJoCo Warp, deterministic `ALL` | 12,978 | 12,941–13,035 |
| MuJoCo Warp, default nondeterministic `NONE` | 179,890 | 177,750–181,899 |

Use `--walking-worlds 8192 --timing-samples 5 --reuse-physics-graphs
--default-warp-control --compare-nondeterministic` for this case.
This earlier result (1.73×) included 60 graph submissions for Warp and
25 for Rumoca. In the [matched December 26 pilot](robot-comparisons.md)
each engine submitted 60 graphs. The ratios were 1.606× with Warp first
and 1.654× with Rumoca first. Both rates include host submission and
GPU completion on a busy desktop. These results use the shared linear
learner and say nothing about time to learn the released Pollen policy.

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
  --mjlab-check-sampling "$BUILD/sequence" --compare-nondeterministic
```

Each sample contains 1,536 policy transitions and 40 Adam steps. This
small batch is sensitive to CPU scheduling and framework overhead.

### Choose a determinism mode

Rumoca runs the deterministic reduction checks first. Add
`--compare-nondeterministic` to time both modes. The previous spelling
`--compare-atomic-scatter` remains an alias. Both runs use the same PPO
schedule. Nondeterministic reductions let GPU threads add floating-point
contributions to a shared sum in any order. This changes rounding and
can change the trajectory even with the same random seed.

| Mode | Rumoca native AgiBot | MuJoCo Warp 4.1 |
|---|---|---|
| Deterministic | Fixed reduction order for Hessian and generalized forces | `--deterministic` selects `ALL` for contact order, constraint order and reductions |
| Nondeterministic | FP32 atomics for those sums and strided constraint updates | The default `NONE` disables all three ordering guarantees |

The native switch preserves contact ordering. Compare the modes by
throughput and check numerical parity separately. A deterministic
reduction alone cannot guarantee an identical training run.

One RTX 3090 run with driver 595.71.05 produced these wall-clock rates.
The reference ran first, followed by Rumoca with deterministic and then
nondeterministic reductions.
Each row has five warmed samples with zero falls.

| 32 worlds, rollout + PPO | Median transitions/s | Range | Median / reference |
|---|---:|---:|---:|
| MJLab, default MuJoCo Warp 4.1 | 1,223 | 1,020–1,678 | 1.00× |
| Rumoca, deterministic reductions | 4,686 | 4,678–4,732 | 3.83× |
| Rumoca, nondeterministic reductions | 5,265 | 5,152–5,590 | 4.31× |

The reference uses RSL-RL's normal optimizer initialization during the
first update. Rumoca preallocates its optimizer buffers. These numbers
include framework costs and only describe this batch size. Only the
deterministic path checked the two updates against deterministic Warp bit for
bit. The nondeterministic path checked the random sequence, finite state and
parameter changes.

### Check the wider rollout

Reuse the initial 32-world policy and pose. Record the independent
sequence at exactly the number of worlds in the live check.

New MJLab captures include the task's constraint rows per world
(`njmax.bin`) and pooled contact capacity (`naconmax.bin`). Both
are little-endian unsigned 32-bit values. The live check divides the
contact capacity by the capture width before comparing budgets across
captures. A missing budget in both inputs selects the older resident
pitch. Re-record the sampling capture before comparing launch shapes.

```bash
cargo xtask "${agi[@]}" --worlds 256 --updates 2 --repeats 1 \
  --deterministic --capture-sampling "$BUILD/sequence-256"
cargo xtask verify cuda-sonic-newton-init "$RUMOCA" "$MSL_ROOT" \
  "$BUILD/check-256" "${check_mjlab[@]}" --mjlab-live-worlds 256 \
  --mjlab-samples 5 --mjlab-updates 2 --mjlab-check-sampling "$BUILD/sequence-256"
```

On the RTX 3090 the deterministic check matched all 192 ticks across two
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
and five samples. Add `--compare-nondeterministic` to the native command
to time both modes. The faster of two MJLab runs is the denominator here.
Both native modes completed 12,288 transitions per sample.

| 256 worlds, rollout + PPO | Median transitions/s | Median / reference |
|---|---:|---:|
| MJLab, default MuJoCo Warp 4.1 | 9,843 | 1.00× |
| Rumoca, deterministic reductions | 26,356 | 2.68× |
| Rumoca, nondeterministic reductions | 31,503 | 3.20× |

These rates predate the live row and contact launch changes. The first
MJLab run overlapped CPU compilation. An independent repeat
without that build measured 9,001 transitions/s. The native runs used
the GPU separately. The nondeterministic result has no bitwise physics guarantee.

### Verify a large policy batch in smaller physics groups

Warp 1.20.1 can exhaust the deterministic reduction workspace before
MJLab starts training. On the 24 GiB RTX 3090, the 8,192-world graph
first requested a 2,441,946,623-byte array with a signed 32-bit shape.
The gradient stage alone would need 28,549,050,879 bytes of scratch.

Use `--physics-batch` **only for an untimed deterministic sampling
capture**. The pinned Warp and MJLab packages stay unchanged. One
physics graph runs on consecutive groups of independent worlds at each
tick. Every group retains its own positions, velocities, time, controls,
warm starts and solver flags. Its contact pool is local to that group.
One set of Modelica signals, actor, critic, random stream, observation
statistics and PPO minibatches spans all worlds. Rumoca still integrates
the full batch in one deployment.

Check the grouping against a width that fits on the GPU first. The
only additional file is `physics_batch.bin`, the graph width as a
little-endian unsigned 32-bit value. Compare all other files, including
solver flags and learned parameters.

```bash
capture=(--updates 2 --repeats 1 --deterministic)
cargo xtask "${agi[@]}" "${capture[@]}" --worlds 32 \
  --capture-sampling "$BUILD/full-32"
cargo xtask "${agi[@]}" "${capture[@]}" --worlds 32 --physics-batch 8 \
  --capture-sampling "$BUILD/grouped-32"
diff -qr --exclude=physics_batch.bin "$BUILD/full-32" "$BUILD/grouped-32"

cargo xtask "${agi[@]}" "${capture[@]}" --worlds 8192 --physics-batch 256 \
  --capture-sampling "$BUILD/grouped-8192"
cargo xtask verify cuda-sonic-newton-init "$RUMOCA" "$MSL_ROOT" \
  "$BUILD/check-8192" "${check_mjlab[@]}" --mjlab-live-worlds 8192 \
  --mjlab-samples 1 --mjlab-updates 2 --mjlab-check-sampling "$BUILD/grouped-8192"
```

Allow about 8.5 GiB of storage for the two large rollouts. This checks
numerical agreement with grouped deterministic physics. Use the original
full-width default Warp graph for launch analysis and performance results.
It has a different reduction order and a shared contact pool.
See the [RTX 3090 checks](robot-training/PROGRESS.md#agibot-sonic-089-ppo)
for the byte comparisons at 32 and 512 worlds, the 8,192-world learner
and the separate full-width launch audit.

### Check the generated CUDA deployment

Use separate profiles for the reference capture and native check. The
commands below require Nsight Systems with graph node tracing, SQLite
3.44 or newer, and the same `check_mjlab` array as above. Build the
[counter library](agibot_speed/README.md#standalone-counter-prefixes-and-writeback) in
`$BUILD/counter` to enable Warp's two-pass publication order for changed
rows. This diagnostic runs separately from the timing comparison.

```bash
profile=(nsys profile --trace=cuda --sample=none --cpuctxsw=none
         --cuda-graph-trace=node --export=sqlite)
"${profile[@]}" -o "$BUILD/ordered" cargo xtask "${agi[@]}" \
  --worlds 256 --updates 2 --repeats 1 --deterministic \
  --capture-sampling "$BUILD/ordered-inputs"
audit=crates/rumoca-exec-cuda/examples/common/mjlab_launch_audit.sql
sqlite3 -readonly -bail -header -column \
  -cmd '.parameter set :worlds 256' -cmd '.parameter set :updates 2' \
  -cmd "ATTACH '$BUILD/ordered.sqlite' AS native;" "$BUILD/ordered.sqlite" \
  < "$audit" | awk '/^sonic089-mjw410-v1 /' > "$BUILD/launch.profile"
test -s "$BUILD/launch.profile"
"${profile[@]}" -o "$BUILD/native" cargo xtask verify cuda-sonic-newton-init \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/ordered-native" "${check_mjlab[@]}" \
  --mjlab-live-worlds 256 --mjlab-samples 1 --mjlab-updates 2 \
  --mjlab-check-sampling "$BUILD/ordered-inputs" --row-counter "$BUILD/counter" \
  --mjlab-launch-profile "$BUILD/launch.profile"
sqlite3 -readonly -bail -header -column \
  -cmd '.parameter set :worlds 256' -cmd '.parameter set :updates 2' \
  -cmd "ATTACH '$BUILD/native.sqlite' AS native;" "$BUILD/ordered.sqlite" < "$audit"
```

Read the audit from the top. Expect 192 ticks from one process on each
side, no missing ticks, overlaps, suspect events, sequence errors or
width errors. The first comparison counts ticks with different iteration,
row publication or total kernel counts. The next table lists differences
in the selected stages' launch counts or dimensions. The final table
includes register and shared memory use. A match on the selected stages
leaves the other kernels and graph dependencies unchecked. The audit
uses the last sample, so an export with `--compare-nondeterministic`
selects the nondeterministic process. Exclude profiler runs from throughput results.

On the RTX 3090, the 256-world audit paired all 192 ticks. Each tick
matched the selected 16 stages' grid and block dimensions, launch counts
and dynamic shared memory. The replay uses the reference's initial Hessian
grid of 4,416 blocks, incremental grid of 2,944 blocks and 224 threads for
the transpose. The sequence check covers the original serial landmarks.
Both sides ran 1,667 Newton iterations with 3,334
tracked row launches. The initial and iterative Jacobian products each
used 288 blocks of 256 threads, 40 registers per thread and no shared
memory. Contact initialization used 48 blocks of 256 and the contact
Jacobian used 768 blocks of 128. Rumoca assigns those eight-lane teams
to per-world buffers. Warp traverses a pooled contact list.

Entire physics graphs still differed. Across those ticks Rumoca executed
103,650 kernels and Warp executed 274,310. Register counts also differed
on several stages. For example, the contact Jacobian used 40 registers
per thread in Rumoca and 80 in Warp.

At 8,192 worlds, profile a default reference by omitting `--deterministic`.
Skip the ordered profile extraction and omit `--mjlab-launch-profile`.
Set both world counts and the SQL parameter to 8192 and replace
`--row-counter "$BUILD/counter"` with `--compare-nondeterministic`.
Use new output paths. One such comparison matched the grid and block
dimensions for the original 13 stages, including 5,248 contact Jacobian blocks
and 2,048 sparse product blocks. Newton iteration counts differed on
8 of 192 ticks, first on tick 38. Rumoca ran 1,910 iterations and
default Warp ran 1,906. Two independent default Warp captures ran
1,909 and 1,910 iterations. The variation within Warp does not establish
equivalent trajectories between the implementations.

To compare two compiled entries, find the module identifiers in the
reference log and the corresponding linked cubins in the Warp cache.
These names are for the pinned 4.1.0 reference on SM86.

```bash
cache="$HOME/.cache/warp/1.20.1/wp__mul_jac_vec_kernel__locals__kernel"
ray="$BUILD/ordered-native/ray/newton_ray.cubin"
cargo xtask verify cuda-compare-entry "${cache}_ce8fe82f_ce8fe82"/*.sm86.cubin \
  _mul_jac_vec_kernel__locals__kernel_620be4de_cuda_kernel_forward \
  "$ray" sonic_newton_initial_jacobian
cargo xtask verify cuda-compare-entry "${cache}_d3db81c9_d3db81c"/*.sm86.cubin \
  _mul_jac_vec_kernel__locals__kernel_62a9a368_cuda_kernel_forward \
  "$ray" sonic_newton_jacobian_ray
cargo xtask verify cuda-compare-entry \
  "$HOME/.cache/warp/1.20.1/wp_mujoco_warp._src.solver_8da1eba"/*.sm86.cubin \
  _solve_init_efc_332d2fcc_cuda_kernel_forward \
  "$BUILD/ordered-native/setup/newton_setup.cubin" sonic_newton_initialize_solver
```

The command fails if the target, parameter layout or a single byte in
the named instruction section differs. The initial residual matched
19 arguments and 13,184 instruction bytes. The search ray matched 18
arguments and 12,800 bytes. Both kernels use the [Modelica sparse
products](agibot_speed/Agibot089NewtonRay.mo) with FP32 fused multiply-add.
Solver initialization matched four arguments and 3,072 bytes. The
convergence check passed the argument comparison but failed the strict
instruction check at byte `0xb64`. Its six differing bytes were offsets
into constant bank 4 for two diagnostic calls. Both cubins resolved
the same `vprintf` function and 171-byte format string.

## Measure the same work

For paired runs with different initial weights see the
[multi-seed protocol](paired-training.md). It checks both acquisition
orders, matching warmups and a separate set of live replays.

For throughput, restore default Warp mode by omitting `--deterministic`.
After the small deterministic test, use the same batch size, update count and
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
any solver limits, falls and resets. Report both reduction modes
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

The [matched December 26 pilot](robot-comparisons.md) runs the SONIC 089
task with preallocated Adam state on both sides. Pass `--preallocate-adam`
to `cargo xtask verify mjlab-agibot` for timed samples. Keep the normal
capture commands for input and update verification.

| First process | Default Warp steps/s | Deterministic Rumoca steps/s | Nondeterministic Rumoca steps/s | Nondeterministic / default |
|---|---:|---:|---:|---:|
| MJLab | 77,996 | 62,647 | 86,125 | 1.104× |
| Rumoca | 78,170 | 62,311 | 85,859 | 1.098× |

Each throughput is the number of transitions in two updates (393,216)
divided by the median of five warmed durations. The geometric mean of the
two speedups is 1.101×. These are short tests on a busy host. Check the
[raw samples](results/rtx3090-20261226-matched-ppo.tsv) for run order and
spread.

### Earlier run with lazy reference Adam initialization

The initial pilot used the SONIC 089 task, Warp 4.1.0 compatibility configuration
and RSL-RL 5.5.2 schedule. Each row reports five warmed wall-clock samples
with two consecutive updates per sample, including all 40 PPO minibatches.
All three runs finished without falls.

| 8,192 worlds, rollout + PPO | Median transitions/s | Range | Median / reference |
|---|---:|---:|---:|
| MJLab, default MuJoCo Warp 4.1 | 73,064 | 72,120–74,510 | 1.00× |
| Rumoca, deterministic reductions | 59,607 | 59,345–60,098 | 0.82× |
| Rumoca, nondeterministic reductions | 83,262 | 82,728–83,559 | 1.14× |

The reference and both native modes reported solver iteration limits.
The final-step counts were 296–311 worlds in MJLab, 302 worlds with
deterministic Rumoca and 298–314 with nondeterministic Rumoca. Other jobs were
active on the CPU. Peak memory was not measured. The two native modes
differ in the order of the Hessian and generalized force reductions and
in the constraint row schedule (300 threads versus 64 strided threads).
Neither timed run uses the two-pass row counter. The faster mode can
produce different trajectories on repeated runs.

At this width the deterministic Warp workspace exceeded its signed
32-bit array limit. On the recorded default-mode inputs, both native
checks matched the initial weights and the outputs of both PPO updates
bit for bit, including the final Adam moments and learning rate. Each
update reduced 196,608 advantages in 24 groups. The largest run that
checked every physics tick against deterministic Warp used 256 worlds.
