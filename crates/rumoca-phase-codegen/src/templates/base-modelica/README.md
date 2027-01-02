# `base-modelica`

## Use case

Use this target to hand a flattened Rumoca model to a tool that consumes the
emerging Base Modelica interchange form, or to inspect whether hierarchy and
connections were eliminated without scalarizing arrays. It is an interchange
and debugging artifact, not a simulation runtime.

## Contract

- Input: checked Flat IR and the DAE attribute shapes needed to expand
  scalar modifiers on arrays.
- Output: one Modelica-family source file with declarations and flattened
  equations kept in deterministic source order.
- Arrays and structured equations remain expressed at the Flat boundary.
- The current readiness is experimental; the target does not claim conformance
  to a finalized Base Modelica standard revision.

## Unsupported

The output is not original source, does not preserve class hierarchy or
annotations, and must not be presented as a formatter. A Flat construct that
cannot be represented must fail rendering instead of being omitted.

## Verification

- `template_target_ci::builtin_template_targets_render_or_are_explicit_readiness_zero_manifests`
  exercises the real manifest render path.
- `modelica_interchange_runtime::targets_round_trip_through_the_compiler`
  recompiles a generated decay model with Rumoca.
- `modelica_interchange_runtime::targets_are_accepted_by_required_omc` runs
  OpenModelica’s `checkModel` on that fixture. Local runs can skip this check
  when `omc` is unavailable. The strict CI lane requires it.

## Example

Run from the repository root. The second command checks that Rumoca can
read the generated file and prints its flattened representation as JSON.

```sh
rumoca compile examples/models/SympyDecay.mo --model SympyDecay --target base-modelica --output generated/base
rumoca compile generated/base/SympyDecay_base.mo --model "'SympyDecay'.'SympyDecay'" --emit flat-json
```

The file starts with `//! base 0.1.0`. The package and its enclosed model
share the quoted name `'SympyDecay'`. Select both parts when reading it back.
