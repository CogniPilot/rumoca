# Shared Models

This directory contains Modelica models shared by simulation and codegen
scenarios. The files are intentionally top-level models or packages, not an
`Examples` package, so a `rumoca-scenario.toml` scenario can sit next to any workflow and point
at the model it needs.

- `Ball.mo`: bouncing ball with `reinit` event behavior.
- `BouncingBall.mo` follows the sensitivities through seven impacts and checks them against perturbed flights.
- `Circuit.mo`: small package-style circuit model.
- `GalecCounter.mo`: fixed-sample discrete model used by the GALEC/eFMI
  codegen example.
- `KalmanFilter.mo`: a constant-velocity target tracked by a linear Kalman filter (`Rumoca.Estimation.LinearKalman`) in a clocked partition.
- `NeuralLatentOscillator.mo`: larger latent Neural ODE with learned decoder.
- `NeuralODEBackprop.mo`: native backpropagation training demonstration.
- `NeuralODETensor.mo`: tensor-shaped spiral Neural ODE with matrix-vector layers.
- `NeuralPredatorPrey.mo`: tensor-shaped predator-prey Neural ODE.
- `PIDMSL.mo`: MSL-backed PID example.
- `SwitchedRLC.mo`: local switched RLC model.
- `SwitchedRLC_MSL.mo`: MSL-backed switched RLC model.
- `SympyDecay.mo`: small model used by symbolic codegen examples.
