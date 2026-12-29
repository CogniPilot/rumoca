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
