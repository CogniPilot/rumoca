# Pinned FMI-LS-DAE draft fixtures

Upstream: <https://github.com/modelica/fmi-ls-dae>

Pinned commit: `9505686a75b5b896e45285d5363554641136493e`, the head of
[modelica/fmi-ls-dae#72](https://github.com/modelica/fmi-ls-dae/pull/72)
("Specify initialization in DAE mode"). The pull request is open: this is a
draft on top of 1.0.0-alpha.1, pinned because the target implements its
initialization (`providesDAEInitialization`, `InitialAlgebraicVariables`,
`InitialResidual`).

Vendored files (SHA-1):

- `fmi3LayeredStandardDaeManifest.xsd`: `71131c7404e66a76b8962b52d3fa0a266f9666ab`
- `LICENSE.txt`: `b296dee6f153d4f425e16b47e1785460ac05fc88`

The schema reads `fmi3LayeredStandardManifest.xsd` and
`fmi3VariableDependency.xsd` from the `main` branch of modelica/fmi-standard.
`schemas/catalog.xml` resolves both to the FMI 3.0.2 schemas vendored in
`../fmi-ls-wasm-schema`, so validation needs no network and reads pinned bytes.

## Use case

These schemas are the pinned draft of the built-in `fmi-ls-dae` target, which
exposes a Model Exchange FMU that is a normal FMI 3 ODE component by default
and can enter the FMI-LS-DAE residual profile in Configuration Mode. It is
intended for DAE-capable importers that need the original algebraic residual
structure rather than a reconstructed post-solve approximation.

## Contract

- Input: a constructor-linked aggregate containing the checked DAE residual
  facet and the checked FMI ODE execution facet derived from the same model.
- Output: an FMI 3 Model Exchange source FMU plus the layered-standard manifest
  and the exact vendored schema under the required `extra/` path.
- Algebraic variables, residual identities, dependencies, tensor domains, and
  provenance come directly from checked DAE owners.
- The default ODE mode and enabled DAE mode must both remain valid, as required
  by the pinned draft.

## Unsupported

The target must not reconstruct residual ownership from scalar Solve rows.

## Verification

- Construction tests cover residual/variable bijection, tensor domains,
  dependency closure, and same-model provenance:
  `rumoca-sim` `solve_lowering::tests::fmi_dae_mode`.
- Package tests validate both official FMI 3 metadata and the pinned layered
  schema, check value-reference disjointness, then execute default ODE and
  enabled DAE modes: `suite_template_runtime::fmi_ls_dae_contract` and
  `fmi_ls_dae_execution`.
- Ablated manifests, mismatched DAE/ODE aggregates, and missing residual owners
  are rejected: the same tests.

Updating the pin updates these schemas, their hashes in the contract test, and
the lifecycle and rejection tests above (SPEC_0044 §3).
