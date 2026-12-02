# SPEC_0055: Numerics, the Run-Time Numerical Library in Modelica

## Status
PROPOSED

## Summary
Rumoca's run-time numerical methods (time integration, nonlinear and linear
solves, root finding, initialization) are written once, in standard Modelica,
in one library named `Numerics` at `modelica/Numerics/` in this repository.
The compiler stays in Rust and does every transformation of the model. The
library ships as source inside every rumoca binary and is compiled with each
model, so every backend runs the same methods. diffsol is removed when the
gates in §5 pass. All of CogniPilot/modelica_models moves into `modelica/`
first; its numerical packages become `Numerics` and everything else `Robotics`.

## Motivation
- One implementation for every backend (native, C, WASM, FMI, CUDA, embedded)
  instead of one per backend; the same direction as Solve IR owning all
  optimization (thin backends).
- No external solver dependency. Today rumoca uses exactly one thing from
  diffsol: variable-order BDF with Newton and a sparse LU.
- Compiling our own methods is the strongest test of the compiler there is.

Measured on main c2782fc85 (Dec 1, 2026), the MSL 4.1.0 examples: 379 of 566
simulate, all on diffsol's BDF (what `auto` picks). With rumoca's own explicit
RK45 only, 351 complete within 150 s; 26 complete only on BDF (stiff electrical
and magnetic circuits); 2 complete on neither. Completion only, not accuracy.

## Specification

### 0. The move and the organisation

| ID | Rule |
|---|---|
| NUM-001 | `modelica/` at the repository root is a MODELICAPATH root that holds libraries only. Its contents rule is in `docs/modelica/CONTRIBUTING.md`, enforced by the architecture gate. |
| NUM-002 | All of CogniPilot/modelica_models moves into `modelica/` by one subtree merge that keeps its history, then is regrouped into two roots, each with one version: `Numerics` and `Robotics`. `Robotics` is a working name the owner may change at review; a rename before the move is one find-and-replace. |
| NUM-003 | `Numerics` holds the run-time numerics: `LinearAlgebra`, `Optimization`, `Polynomials`, `MathUtilities`, and the new `NonlinearEquations` and `DifferentialEquations`. `Numerics.Examples` holds its examples, which are also its tests. |
| NUM-004 | `Robotics` holds every other library as a subpackage: the geometry layer `Geodesy` and `LieGroups`, and `Avionics`, `Collision`, `Control`, `Estimation`, `Marine`, `Meshing`, `MultiBodyLie`, `NeuralNetworks`, `Planning`, `RigidBody`, `SLAM`, `Vehicles`, `Vision`. They are not versioned apart: measured in code on modelica_models 08c3628 (comments and documentation strings excluded), the libraries other than Tests have 26 import edges between them, and the import graph has no cycle. |
| NUM-005 | Membership of `Numerics` is decided by imports: measured, LinearAlgebra, MathUtilities and Optimization import no other package and Polynomials imports only LinearAlgebra. The names change once, mechanically: imports (looked up globally), global references and `within` clauses gain their root, and so does every other reference to a Numerics package; a reference to a Robotics package from inside Robotics keeps its spelling, since normal lookup still finds it. |
| NUM-006 | Layering is checked by CI: `Numerics` imports nothing outside itself; inside `Robotics`, `Geodesy` and `LieGroups` import only `Numerics`; library code never imports a `Tests` package. The Robotics import graph stays acyclic. References are read from code: comments and documentation strings are not imports. |
| NUM-007 | Tests: each root keeps its own (`Numerics.Examples`, `Robotics.Tests` from the old top-level `Tests`); CI runs them in a job separate from the compiler tests: the `Numerics` job blocks a compiler pull request, the `Robotics` job does not. The repository's tools go to `infra/`, its docs to `docs/modelica/`; its flake and Python project merge into rumoca's or are dropped if unused. |
| NUM-008 | Method selection and settings follow one pattern across `Numerics` (today `Optimization.SolverMethod` / `SolverSettings`); a second settings pattern is refused in review. |

### 1. The split: numbers in Modelica, models in Rust

| ID | Rule |
|---|---|
| NUM-010 | **Run-time numerics** are written in Modelica, in `Numerics`: integration methods and their step control, Newton and line search, linear solves (dense, and sparse on a pattern the compiler supplies), locating an event indicator's crossing within a step, initialization iterations, and the MSL's external numerical functions once each is ported. |
| NUM-011 | **Model transformation** stays in Rust: flattening, symbolic differentiation for Jacobians, index reduction, BLT and tearing, sparsity analysis, code generation, and the elementary functions (`sin`, `exp`, ...). These operate on equations, not numbers; standard Modelica has no type for an equation. |
| NUM-012 | Forbidden in Rust: from this spec's acceptance, any new numerical method; the existing ones stay only until their stage (§5) replaces them. A Rust method whose `Numerics` version has passed its gate is deleted in the same change that switches to the Modelica one; no fallback. |
| NUM-013 | Forbidden in Modelica: any transformation of a model (no expression trees, no rewriting of equations). Anything a method cannot express in standard Modelica goes to the owner as a question, not to a quiet Rust fallback. |
| NUM-014 | `Numerics` is plain standard Modelica (MLS 3.7): no rumoca-only annotations, operators or extensions. |

### 2. The interface a method receives

| ID | Rule |
|---|---|
| NUM-020 | A method receives the model's problem as functions with fixed signatures, declared once as partial functions in `Numerics`: the right-hand side or residual, its Jacobian (or Jacobian-vector product), the event indicators, and the initialization residual and its Jacobian. The compiler supplies them from the Solve IR it already builds; the method never sees equations. |
| NUM-021 | Sparsity reaches a method as data (a structural pattern), computed by the compiler. A sparse solve in Modelica works on that given pattern; finding the pattern is NUM-011 work. |
| NUM-022 | A function-typed input (MLS §12.4.2) is how a method takes the model's functions. Rumoca refuses it today (ER011, and §12.4.2.1 partial application in DAE construction); supporting it, or specializing the method to the model at compile time with the same result, is stage 1's first task and is checked by rows that a generic method compiles and runs. |
| NUM-023 | A method returns, for each accepted step, the candidate endpoint and a continuous extension (dense output) of that step, exactly as an integrator plugin does now (SPEC_0044 ME-INT-001); the host uses the extension for the output schedule and to place a crossing. |
| NUM-024 | The event line: `Numerics` only locates an indicator's crossing within its step. The host keeps everything after it: Event Mode, relation memory, the mode search (issued by the Solve IR schedule), `reinit`, and the event iteration, plus the output schedule, accepted-step validation and the FMI lifecycle. |

### 3. Embedding and offline use

| ID | Rule |
|---|---|
| NUM-030 | The `.mo` source of `Numerics`, and only `Numerics`, is embedded in the rumoca binary at build, and in the WASM and Python packages, always on the load path, versioned with the compiler. Any parse or type-check cache is built from the same source at build time; there is no second implementation. |
| NUM-031 | `Robotics` ships through the load path (`modelica/` on MODELICAPATH) and the release zip (NUM-041), not inside the binary. A user's MODELICAPATH may override `Numerics`; the embedded copy is used otherwise. |
| NUM-032 | CI runs a built binary that simulates a model using `Numerics` with no network and no MODELICAPATH set. |
| NUM-033 | Only a library a model imports, and what that library imports, is compiled with the model; the rest of `modelica/` costs the model nothing. |

### 4. Use outside rumoca

| ID | Rule |
|---|---|
| NUM-040 | CI checks every library in `modelica/` (load and its own tests) with OpenModelica as well as rumoca, so "works elsewhere" is tested. |
| NUM-041 | Each rumoca release attaches the libraries of `modelica/` as a zip that other tools can load. |

### 5. Stages and gates

| Stage | Done when |
|---|---|
| 0. The move | modelica_models is merged with its history and regrouped into `Numerics` and `Robotics`, imports switched, tests per root, and the layering check (NUM-006) and the contents check (NUM-001) pass; every test that passes on modelica_models at the merged revision passes in rumoca. |
| 1. Function arguments | NUM-022 rows pass: a generic step function taking the right-hand side compiles and runs on native, C and WASM. |
| 2. Explicit methods | Fixed-step RK4 and adaptive Dormand-Prince with step rejection in `Numerics.DifferentialEquations` replace `rumoca-solver-rk45`; every MSL example that completes on the Rust RK45 today completes on them, with no ranked rise and no band or certification loss in the MSL gate (SPEC_0050), and the Rust crate is deleted (NUM-012). |
| 3. Implicit method | One implicit method (SDIRK or BDF) with Newton in `Numerics.NonlinearEquations` and a linear solve in `Numerics.LinearAlgebra` completes the 26 stiff examples, with no ranked rise and no band or certification loss in the MSL gate (SPEC_0050). |
| 4. diffsol removed | The MSL gate passes with `auto` selecting only `Numerics` methods; `rumoca-solver-diffsol`, `rumoca-bind-wasm-diffsol`, the `solver-diffsol` features and the diffsol dependency are deleted in that change. |

Every stage is its own pull request with red rows first, the MSL gate run and
the wasm32 checks; the compile-time and run-time cost of each switch is
measured and stated in the pull request, not assumed.

## Not in scope
- Rewriting the compiler or any model transformation in Modelica (NUM-011).
- Publishing `Numerics` as a separate package registry entry.
