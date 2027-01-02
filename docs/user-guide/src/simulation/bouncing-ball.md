# Sensitivities through a bounce

Drop a ball from five metres. Give it a tiny upward push at release.
How much faster will it be moving at a particular time after seven bounces?

The lower right plot has the surprising answer. To first order, **the change
in velocity is exactly the change at release**. Each impact dissipates energy,
but the push also delays each impact. The derivative includes both effects.

[![Six plots from Rumoca showing height, velocity and their derivatives. The
velocity derivative with respect to launch velocity stays at one, while
finite differences drift upward.](../assets/bouncing-ball.svg)](../assets/bouncing-ball.svg)

This reproduces the bouncing-ball experiment in
[Andersson and Goppert, American Modelica Conference 2024, §4.1, Figure 1](https://doi.org/10.3384/ecp20799).
The curves above come from the Modelica model below, integrated in Rumoca
with `rk-like`. The paper used CasADi and CVODES. Both runs start at rest
with downward acceleration 9.81 m/s² and restitution 0.8.

## Run the experiment

Use `examples/models/BouncingBall.mo` for this experiment. Its release
height and velocity differ from the [quick start ball](../getting-started/quickstart.md).
To check the numbers from the repository root, run
`rumoca sim examples/models/BouncingBall.mo --model BouncingBall.Sensitivities --solver rk-like --dt 0.01 -o bounce.csv`.
At 7 s, look for `impacts = 7` and `dv_dv0` close to one.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.bouncing_ball.toml
```

From the repository root, run
`rumoca sim -c examples/simulation/rumoca-scenario.bouncing_ball.toml`.
Try changing the release height `h0`. The first impact moves, but the
`dv_dv0` line stays flat as long as the nominal launch velocity is zero.
A nonzero `v0` changes that result.

## Follow one sensitivity through impact

Pick a parameter `p`, either `h0` or `v0`. Let `H` and `V` be the derivatives
of height and velocity with respect to `p`, measured at a **fixed time**.
During flight, `der(H) = V` and `der(V) = 0`. The two columns start from
`(1, 0)` and `(0, 1)` because each initial condition changes independently.

At a downward crossing the ball reaches height zero at a time `T` that
also depends on `p`. Use the incoming velocity `v⁻` and the two incoming
sensitivities `H⁻` and `V⁻` to update the column.

| Step | Calculation |
|---|---|
| Find the time shift from the ground crossing | `T′ = −H⁻ / v⁻` |
| Evaluate incoming velocity at the shifted impact | `V⁻ − g T′` |
| Apply restitution at that impact | `−e (V⁻ − g T′)` |
| Return to the original observation time | `H⁺ = e v⁻ T′` and `V⁺ = −e V⁻ + (1 + e) g T′` |

For the first impact, `T ≈ 1.009638 s`. With respect to launch velocity,
`T′ = 1/g`, so the incoming velocity at the moving impact has derivative
zero. At fixed time the derivative after impact is `−0.8 + 1.8 = 1`.
The same argument applies on every later flight. Right at a jump, the
left and right traces describe separate limits. There is no ordinary
two-sided velocity derivative there.

The model integrates these sensitivity equations explicitly and uses
[`pre` and `reinit`](../language/events.md) to update them. The general
`--inspect trajectory-sensitivity` command currently refuses models that
reset states. The time-shift formula requires a nonzero incoming velocity.
Stop before the infinitely many diminishing bounces accumulate.

## Check against finite differences

Run `rumoca sim examples/models/BouncingBall.mo --model BouncingBall.Comparison --solver rk-like --dt 0.01`
to simulate the nominal flight and two independent perturbations. Increase
one initial condition at a time by `deltaH` (0.1 m) or `deltaV` (0.1 m/s).
The four `fd_*` signals divide the resulting state differences by that
increment. These increments are choices for this reproduction.

The dots above sample the raw slopes every 0.1 s when the two impact counts
agree. At 7 s the nominal ball has bounced seven times, but the higher ball
has bounced only six times. Their velocity difference spans an impact, so
that point cannot check the local derivative. The model keeps the raw
signals and all three counts for inspection.

At the same time, the faster ball and the nominal ball have both bounced
seven times. Their velocity difference gives `fd_v_v0 ≈ 1.0359`. Reduce
`deltaV` to 0.01 m/s and compare again. The measured slope drops to
`1.00359`, ten times closer to the analytical value of one.

## A soft contact inside a control interval

The time of contact also matters when position and velocity stay continuous.
Try a gravity-compensated mass approaching a floor at 1 m/s from a gap of
4 mm. A spring and damper push the mass upward from touchdown until the
compressive force reaches zero. The observation time stays at 20 ms.

```bash
rumoca sim examples/models/ContactSensitivity.mo --source-root modelica \
  --model ContactSensitivity.Comparison --output contact.csv
```

One call to `rollout` covers the whole interval. Read the first row of
`contact.csv` to see the results. Touchdown occurs at **4 ms** and the
force vanishes at **13.317848 ms**. The final gap is positive, so a test
of the two endpoint gaps alone would miss the entire contact.

| Derivative with respect to initial gap | Holding both event times fixed, `frozen` | Including timing, `fromGap` | Centered differences, `fdGap` |
|---|---:|---:|---:|
| Gap at 20 ms | −0.938716 | −0.571740 | −0.571740 |
| Speed at 20 ms (1/s) | −68.6088 | ≈ 0 | ≈ 0 |

Changing the initial gap shifts the entire contact in time. The speed
entering contact and the time spent on the spring remain the same, which
explains the zero speed derivative. The example recomputes both event
times for every finite difference. It also checks the reverse gradient
of a weighted sum of final state and both event times.

### Use the same calculation on another model

The standard Modelica package `Rumoca.DifferentialEquations.EventSensitivity`
takes explicit inputs from your model. For each smooth segment, continue
the incoming motion through a trial step. Give `firstCrossing` the value
and rate of each guard at both ends. For a foot approaching a plane the
guard could be the signed gap. After touchdown the active guard might
instead be the compressive force. Refine the candidate against the
trajectory, apply the event, then recompute the rest of the control interval.

For a single transverse event with guard `g`, reset `R`, and vector fields
`f⁻` and `f⁺`, form the incoming rate `r = g_x f⁻ + g_t` and the change
`q = f⁺ − R_x f⁻ − R_t`. The following two operations implement the
[saltation update](https://arxiv.org/abs/2306.06862) without building a
dense matrix.

- `forward` receives the fixed-time guard and reset tangents, including
  direct parameter terms. It computes `dT = −dg/r` and returns
  `dR − q dT` at the original clock.
- `guardAdjoint` receives the outgoing state seed `λ` and a possible direct
  time seed `w`. Add the guard pullback with seed `(λ·q − w)/r` to
  the ordinary reset pullback with seed `λ`.

At touchdown the damper jumps into action. At release the force is already
zero, so the state correction vanishes even though release time still
changes. For contact examples where the time of impact affects gradient
accuracy, see [Zhong et al.](https://proceedings.mlr.press/v211/zhong23a.html).

The cubic interpolant can find an entry and exit between samples, but it
cannot certify the true motion between them. Use `guardHorizon` to defer a
query only when you have bounds on approach speed and acceleration over
the trial interval. Account for rotation and moving obstacles, reserve a
margin for error, and recompute the bounds after a mode change.

If both endpoints are already available, `clearInterval` can skip the
cubic root search. It checks whether all four Bernstein control values
stay strictly on the same side of zero, with an allowance for uncertainty
and rounding at the executing precision. An inconclusive result requires a
full search. A grazing or simultaneous event requires separate treatment.
Check `surface` and `regular` before propagating a derivative.

For a CPU timing comparison, run
`cargo xtask verify contact-sensitivity /tmp/contact-timing` from the
repository root with OpenModelica installed. Choose a fresh directory.
Compare `samples.tsv` with `errors.tsv` to see how much time each method
takes and how closely it matches the exact spring solution.
Use `held-out.tsv` to check other touchdown phases and a release close to a tick.

For a GPU comparison use the same example with NVCC and a fresh output directory.

```bash
cargo xtask verify cuda-contact-sensitivity /tmp/contact-cuda \
  --compiler "$(command -v rumoca)" --nvcc "$(command -v nvcc)"
```

The CUDA benchmark compares direct event handling, packing possible contacts
into a work queue and uniform sampling. Inspect `state_ok` and
`dv_dgap_error` together. A small error in release time can coexist with a
large error in the derivative of terminal velocity. The
[benchmark protocol](https://github.com/CogniPilot/rumoca/tree/main/examples/benchmarks/contact_sensitivity)
describes the inputs and timing boundaries.
