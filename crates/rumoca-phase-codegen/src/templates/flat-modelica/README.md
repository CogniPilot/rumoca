# `flat-modelica`

## Use case

Use this target to inspect the compiler immediately after instantiation and
flattening, or to replay that exact flattened equation system in OMC during
compiler-parity investigations. It is especially useful for locating whether
a discrepancy first appears before or after DAE lowering.

## Contract

- Readiness level 1. See the checks below for the example covered.
- Input: checked Flat IR.
- Output: one self-contained Modelica class containing the flattened variables,
  equations, initial equations, and assertions.
- Expression structure and tensor dimensions are retained; class hierarchy and
  connection syntax have already been eliminated.

## Unsupported

This is not a source formatter and cannot recover original component names,
layout, comments, or annotations. It does not claim that every Modelica tool
will accept compiler-internal names; unsupported syntax must fail closed.

## Verification

- `cli_tests::compile_target_flat_modelica_uses_flat_template_context` checks
  the target boundary.
- `modelica_interchange_runtime::targets_round_trip_through_the_compiler`
  recompiles a generated decay model with Rumoca.
- `modelica_interchange_runtime::targets_are_accepted_by_required_omc` runs
  OpenModelica’s `checkModel` on that fixture. Local runs can skip this check
  when `omc` is unavailable. The strict CI lane requires it.

## Example

Run from the repository root. The second command checks that Rumoca can
read the generated file and prints its flattened representation as JSON.

```sh
rumoca compile examples/models/SympyDecay.mo --model SympyDecay --target flat-modelica --output generated/flat
rumoca compile generated/flat/SympyDecay_flat.mo --model SympyDecay --emit flat-json
```

Look for the parameter `k = 0.5` and the equation `der(x) = -(k * x)`.
Public declarations precede any protected declarations.
