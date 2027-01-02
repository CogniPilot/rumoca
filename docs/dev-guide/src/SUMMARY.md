# Summary

[Introduction](./introduction.md)

# How the Compiler Works

- [Pipeline Overview](./compiler/pipeline-overview.md)
- [The Four IRs](./compiler/irs.md)
- [Front End: Parse to Flat](./compiler/front-end.md)
- [DAE Lowering and Structural Analysis](./compiler/dae-structural.md)
- [Solve IR and Execution](./compiler/solve.md)
- [Diagnostics and Spans](./compiler/diagnostics.md)

# Runtime and Backends

- [Simulation Runtime](./runtime/simulation-runtime.md)
- [Simulation System Composition Review](./runtime/system-composition-review.md)
- [Add a vehicle readout](./runtime/entity-controls.md)
- [Rumoca Lab and the Modelica GUI](./runtime/gui-overlay-proposal.md)
- [Drawing cockpit instruments](./runtime/display-output.md)
- [Bevy Native Host](./runtime/bevy-native-host.md)
- [Embedding in LunCo](./runtime/lunco-integration.md)
- [Solver Benchmarks](./runtime/diffsol-maintenance.md)
- [Code Generation Engine](./runtime/codegen.md)
- [Rendering and Differentiable Vision](./runtime/rendering.md)
- [Astronomy and Atmospheric Rendering Proposal](./runtime/astronomy-and-atmospheric-rendering.md)
- [WASM, LSP, and Editors](./runtime/wasm-lsp.md)

# Contributing

- [Getting Started](./contributing/setup.md)
- [Where the Rules Live: Specs](./contributing/specs-process.md)
- [Testing and Quality Gates](./contributing/testing.md)
- [Modelica Library Conventions](./contributing/modelica-library.md)
- [Estimator Licensing](./contributing/estimator-licensing.md)
- [Pull Requests](./contributing/prs.md)

# Architecture Reference

- [Crate Map](./architecture/crate-boundaries.md)
- [Rust-first compiler assurance](./architecture/assurance-evidence.md)
- [Target Template Layout Proposal](./architecture/target-template-layout-proposal.md)
- [Predicting execution time for GPU training](./architecture/execution-time-model.md)
- [Learning a cost model for the scheduler](./architecture/compute-identification.md)
- [Choosing scalar, sparse and dense regions](./architecture/hybrid-expression-graphs.md)
- [Verifying GPU schedules with CUDA Rust and Lean](./architecture/cuda-kernel-verification.md)
- [Totality Debt Audit, 2026-08-22](./architecture/totality-debt-audit-2026-08-22.md)

# Tooling

- [Native Emission Diagnostics](./tooling/native-expansion-report.md)
- [Docs and Pages](./tooling/docs-and-pages.md)
- [Scenario Config and VS Code](./tooling/scenario-config.md)
- [MSL Quality Gate](./tooling/msl-quality-gate.md)
- [MultiBody Coverage Work](./tooling/multibody-coverage.md)
- [MultiBodyLie Dynamics and Benchmarks](./tooling/multibodylie-dynamics.md)
- [Validate the Modelica Library](./tooling/modelica-validation.md)
- [Legacy SLAM Browser Snapshots](./tooling/slam-export.md)
- [Electrical Coverage Work](./tooling/electrical-coverage.md)
- [MSL Baseline Promotion Analysis, 2026-06-05](./tooling/msl-baseline-promotion-analysis-2026-06-05.md)

# Policies

- [Strict Eval Rollout](./strict-eval-rollout.md)
- [IR Schema Versioning](./schema-versioning.md)
