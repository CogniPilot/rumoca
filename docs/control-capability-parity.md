# Control design capability parity

Use the documented public APIs of ControlSystemsBase 1.25.7, the corresponding ControlSystems.jl frontend, and ModelPredictiveControl.jl 3.1.1 as the first reference versions. Compare behavior on shared numerical cases, including failures and continuous and discrete conventions. Julia remains a reference and a downstream analysis option. Modelica owns portable model equations and control math. Rust drives compilation, verification, and benchmarks. [ControlSystems.jl](https://juliacontrol.github.io/ControlSystems.jl/stable/), [ModelPredictiveControl.jl](https://juliacontrol.github.io/ModelPredictiveControl.jl/stable/)

## Linear analysis and design

| Public capability | Available starting point | Work to close or verify |
| --- | --- | --- |
| Continuous and discrete state space, transfer functions, zeros and poles, static systems, and names | Rumoca exports named continuous-time Jacobians. MSL has simulation blocks and Modelica_LinearSystems2 has representation records and conversions. | Verify lossless import and export, I/O selection and renaming, static and heterogeneous realizations, continuous and discrete conversion with timebase, and delay systems. |
| Nonlinear linearization, operating points, and gain scheduling | Rumoca can linearize a Modelica model at a supplied point. The F-16 guide solves one family of trim conditions. | Generalize trim and feasibility reporting. Verify point batches, trajectory linearization, offsets, and parameter sweeps. |
| Interconnection and feedback | Modelica has equation-based interconnections. Modelica_LinearSystems2 has algebraic operations on realizations. | Verify series, parallel, append, channel selection, feedback, two-degree-of-freedom feedback, linear fractional transformations, and sensitivity families. |
| Simulation and response information | Rumoca simulates Modelica plants, and MSL simulates linear blocks. Modelica_LinearSystems2 has linear response functions. | Verify step, impulse, arbitrary inputs, initial-state responses, step metrics, and repeated evaluation with preallocated workspaces. |
| Frequency response, stability, and plotting | MSL has a sweep Bode block. Modelica_LinearSystems2 has frequency response and root-locus tools. | Verify complex response, Bode, Nyquist, Nichols, singular-value and root-locus output, pole and zero data, damping, DC gain, Markov parameters, gain and phase margins, delay margins, and multivariable interaction measures. |
| Matrix equations, norms, and structural analysis | Rumoca and MSL have matrix primitives. Modelica_LinearSystems2 implements several linear system algorithms. | Verify Lyapunov and Riccati equations, Gramians, covariance, system norms, controllability and observability, and stable and unstable mode separation. |
| Model reduction and transformations | Modelica_LinearSystems2 provides state-space transformations. | Compare similarity transforms, balancing, minimal realizations, balanced truncation, and modal reduction, including singular and poorly scaled cases. |
| Synthesis and estimation | Rumoca exposes PID and linear Kalman primitives. Modelica_LinearSystems2 includes LQG and pole placement. | Verify continuous and discrete LQR and Kalman design, pole placement, observer forms, tracking filters, PID construction and tuning, polynomial control, discretization of models and weights, and delay approximations. |
| Analysis interfaces and examples | F-16 trim and state-space interface. | Verify numerical results through Modelica, MATLAB, python-control, and Julia adapters. Add reproducible textbook examples behind plotting and simulation APIs. |

[Constructors](https://juliacontrol.github.io/ControlSystems.jl/stable/lib/constructors/), [analysis](https://juliacontrol.github.io/ControlSystems.jl/stable/lib/analysis/), [synthesis](https://juliacontrol.github.io/ControlSystems.jl/stable/lib/synthesis/), [time and frequency response](https://juliacontrol.github.io/ControlSystems.jl/stable/lib/timefreqresponse/), [Modelica_LinearSystems2](https://build.openmodelica.org/Documentation/Modelica_LinearSystems2)

## Predictive control and estimation

| Public capability | Available starting point | Work to close or verify |
| --- | --- | --- |
| Plant and operating-point interfaces | Rumoca compiles ODE and DAE models and offers numerical and automatic derivatives. | Verify offsets, named signals, held inputs, measured and unmeasured outputs and disturbances, model updates, and LTI models derived at a trim point. |
| Linear, explicit, and nonlinear MPC | `Rumoca.Control.Mpc` has a sampled, warm-started multiple-shooting SQP prototype for quadratic tracking. | Add or verify linear QP MPC, the analytical unconstrained controller, and nonlinear ODE and DAE workflows. Support steady targets and reference and disturbance trajectories. |
| Transcription and solver configuration | Multiple shooting and a per-step optimizer interface. | Verify replaceable solver binding. Add single shooting, trapezoidal and orthogonal collocation, move blocking, separate horizon lengths, configurable integration, and clean warm-start and reset behavior. |
| Constraints and objectives | Diagonal state, input, and terminal tracking weights. | Add time-varying full weights, move penalties, input, rate, output, state and terminal bounds, soft constraints, and custom linear and nonlinear constraints and objectives. Report feasibility, status, residuals, costs, and solve times. |
| State estimation and offset-free operation | `Rumoca.Estimation.LinearKalman` has predict and update. Navigation-specific error-state and unscented filters also exist. | Verify general steady and time-varying Kalman, Luenberger, extended and unscented Kalman, manual and internal-model estimation, moving-horizon estimation, augmentation, and filter versus predictor timing. |
| Closed-loop use, analysis, and export | Rumoca can simulate sampled Modelica controllers and export native targets. | Verify closed-loop trajectories with disturbances and noise, custom targets, diagnostics, plots and controller export. Benchmark generated controllers and varying horizons. |

[Plant models](https://juliacontrol.github.io/ModelPredictiveControl.jl/stable/public/sim_model/), [controllers](https://juliacontrol.github.io/ModelPredictiveControl.jl/stable/public/predictive_control/), [estimators](https://juliacontrol.github.io/ModelPredictiveControl.jl/stable/public/state_estim/), [generic functions](https://juliacontrol.github.io/ModelPredictiveControl.jl/stable/public/generic_func/)

## Benchmark acceptance

- Match inputs, operating points, weights, horizons, tolerances, hard and soft bounds, initial guesses, and result accuracy. Compare both implementations before timing.
- Use a warmed, single-threaded run for latency and allocation or working-buffer comparison. Measure compilation, Julia import, and first evaluation separately.
- Start with F-16 operating-point linearization, a linear response and root-locus fixture, a constrained linear MPC problem, and a nonlinear MPC and moving-horizon estimation problem. Record absolute time, equivalence tolerances, and both library versions. Use `cargo xtask` to make the workloads repeatable.

### Initial F-16 comparison

The first workload computed all four Jacobian blocks for the 16-state, four-input, six-load-output English plant at 20,000 varying airspeeds per trial. Both runs used one logical CPU on a Ryzen 9 5950X, with compilation and imports excluded. The Rust driver queried the generated FMI 3 shared library. The Julia reference used ControlSystemsBase 1.25.7 and ForwardDiff 1.5.1 on Julia 1.11.9. The maximum absolute matrix entry difference at the reference point was `5.83e-11`. The timing varied the airspeed between 539.9 and 540.1 ft/s with the other coordinates held fixed.

| Evaluation path | Median per point, five trials |
| --- | --- |
| Rumoca FMI 3 directional-derivative calls | 162.84 µs |
| Julia ControlSystemsBase automatic derivatives | 130.72 µs |
| Experimental Rumoca batch with one settled point | 114.00 µs |

The batch reuses one settled model snapshot for all 20 tangent directions. All matrix entries agreed exactly with the FMI result at all 1,000 distinct operating points in the timing sweep. It is a benchmark prototype. The existing CLI and Python entry points still use the shared solver linearization path. A supported prepared API and its own validation are required for this gain in production.

## Proposed operating-point interface

Author the flight condition and residual equations in a Modelica class. Rumoca compiles that class with the plant and prepares the residual and Jacobian from the same lowered equations. The Python and CLI interfaces set the condition and initial guess, solve the prepared problem, and return a named operating point. A sweep over nonstructural conditions reuses the prepared problem, with the previous feasible point available as the next initial guess.

The F-16 illustrates the initial contract. The condition sets airspeed, altitude, bank, flight-path angle, and target Euler rates. The seven decision variables are throttle, three surface commands, angle of attack, sideslip, and pitch. The seven residual equations constrain airspeed, angle-of-attack, sideslip, and body angular accelerations and the climb rate. The attitude kinematics give body rates for the requested Euler rates. North and east travel remain free. Command bounds are hard limits. Starts and scales belong to the problem so the solver can handle metres, radians, and throttle fractions together.

| Case | Solve and report |
| --- | --- |
| Square feasible problem | Solve the residual equations, then check all bounds and report the residual and distance to each limit. |
| Additional free variables | Let the author supply an objective, such as minimum deviation from a nominal setting, while retaining hard equations and bounds. |
| Infeasible exact trim | Return the violated constraints and their physical residuals. Expose an approximate solution only when the caller requests a relaxed problem. |
| Piecewise dynamics or multiple solutions | Return the active branch and limits, and retain the initial guess and solver status with the result. Check derivative choices at table knots and saturation. |

The result carries the operating time, model and parameter identity, state and input values, solved rates, per-constraint residuals, active limits, and convergence status. The same point can feed linearization or set up a nonlinear replay. The implementation can reuse the current Solve residual and derivative engine and add a bounded nonlinear solve interface. CasADi uses a similar separation between the authored symbolic problem, solver interface, and optionally compiled evaluation. [CasADi solver and code-generation documentation](https://web.casadi.org/docs/)
