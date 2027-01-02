# Shared Models

These files define top-level models and packages shared by simulation and
code generation scenarios. Start in the repository root with `rumoca` on
your path. Each command writes a CSV file in the current directory and
needs no additional Modelica library.

| Question | Command | What to check |
|---|---|---|
| How fast does a quantity decay? | `rumoca sim examples/models/SympyDecay.mo --model SympyDecay --t-end 2 --dt 0.25 -o decay.csv` | At 2 s, `x` is about 0.36788. |
| When does a ball bounce? | `rumoca sim examples/models/Ball.mo --model Ball --t-end 3 --dt 0.1 -o ball.csv` | Velocity changes sign near 1.533 s. |
| How fast does a capacitor charge? | `rumoca sim examples/models/Circuit.mo --model Circuit.Test --t-end 0.1 --dt 0.005 -o rc.csv` | At 0.1 s, `cap.v` is about 4.908 V. |

For a package, use the full class name such as `Circuit.Test`.
Open [the quick start](../../docs/user-guide/src/getting-started/quickstart.md)
for an HTML plot or [the library guide](../../docs/user-guide/src/language/libraries.md)
to set up additional source roots.

## More models

- [ACA01Guide](ACA01Guide.mo) computes static beam deflection directly.
  [ACA01](ACA01.mo) and [ACA02](ACA02.mo) use `Rumoca.FEA`.
- [ACA05](ACA05.mo) examines membrane strain under traction.
- [CantileverBuckling](CantileverBuckling.mo) compares a single beam element with Euler's critical force.
- [ContactSensitivity](ContactSensitivity.mo) compares sensitivities through touchdown and release with finite differences.
- [FmiTensorDecay](FmiTensorDecay.mo) gives two exponential decays with different rates for interface checks.
- [Ball](Ball.mo): bouncing ball with `reinit` event behavior.
- [BouncingBall](BouncingBall.mo) follows the sensitivities through seven impacts and checks them against perturbed flights.
- [Circuit](Circuit.mo): small package-style circuit model.
- [GalecCounter](GalecCounter.mo): fixed-sample discrete model used by the GALEC/eFMI
  codegen example.
- `KalmanFilter.mo`: a constant-velocity target tracked by a linear Kalman filter (`Rumoca.Estimation.LinearKalman`) in a clocked partition.
- [NeuralLatentOscillator](NeuralLatentOscillator.mo): eight latent states and a decoder with preset coefficients.
- [NeuralODEBackprop](NeuralODEBackprop.mo): native backpropagation training demonstration.
- [NeuralODETensor](NeuralODETensor.mo): tensor-shaped spiral Neural ODE with matrix-vector layers.
- [NeuralPredatorPrey](NeuralPredatorPrey.mo): tensor-shaped predator-prey Neural ODE.
- [PIDMSL](PIDMSL.mo): MSL-backed PID example.
- [SwitchedRLC](SwitchedRLC.mo): local switched RLC model.
- [SwitchedRLC_MSL](SwitchedRLC_MSL.mo): MSL-backed switched RLC model.
- [SympyDecay](SympyDecay.mo): small model used by symbolic codegen examples.
