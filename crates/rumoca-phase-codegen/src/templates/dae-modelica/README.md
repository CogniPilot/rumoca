# `dae-modelica`

## Use case

Use this target to inspect the canonical checked DAE that numerical and export
lowering consume. It provides a readable counterexample artifact when source,
Flat, DAE, and Solve behavior must be compared independently.

## Contract

- Readiness level 1. See the checks below for the example covered.
- Input: checked DAE IR.
- Output: one Modelica class representing DAE variables, tensor domains,
  continuous and initial equations, and supported functions. The manifest
  rejects runtime events and external functions.
- Every reference is derived from typed DAE identity and provenance.

## Unsupported

It is not original Modelica and does not reverse structural transformations.
Unsupported coordinates, built-ins, function statements, or owners invoke a
span-bearing `unsupported-feature:dae-modelica-*` failure; they are never
printed as placeholders.

## Verification

- `checked_dae_tests` covers supported tensor/function/event forms and focused
  fail-closed cases.
- `modelica_interchange_runtime::targets_round_trip_through_the_compiler`
  recompiles a generated decay model with Rumoca.
- `modelica_interchange_runtime::targets_are_accepted_by_required_omc` runs
  OpenModelica’s `checkModel` on that fixture. Local runs can skip this check
  when `omc` is unavailable. The strict CI lane requires it.

## Example

Run from the repository root. The second command checks that Rumoca can
read the generated file and prints its flattened representation as JSON.

```sh
rumoca compile examples/models/SympyDecay.mo --model SympyDecay --target dae-modelica --output generated/dae
rumoca compile generated/dae/SympyDecay_dae.mo --model SympyDecay --emit flat-json
```

The residual `0 = der(x) - (-(k * x))` expresses the same decay law as
`der(x) = -(k * x)` in the source.
