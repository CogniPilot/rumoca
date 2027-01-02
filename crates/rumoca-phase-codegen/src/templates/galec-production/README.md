# `galec-production`

## Use case

Use this target to deploy a fixed-sample controller as an eFMI Production Code
eFMU while retaining its Algorithm Code representation for traceability and
tool interchange.

## Contract

- Experimental eFMI 1.0.0 Beta 2. The published Algorithm Code schema
  rejects the six functions required by §§3.4 and 4.1.3. Conformance is open.
- Input: one checked Algorithm Code aggregate.
- Output: directory and `.efmu` archive containing both AlgorithmCode and
  ProductionCode representations.
- Generated C99 functions and storage have interface LogicalData and Function
  mappings.
- GALEC Real values use C99 `float`; the Production Code manifest declares
  `efmiFloat32` and `32-bit` precision for the same storage.
- GALEC error signals are accumulated in a 32-bit status field using the
  standard bit encoding and mapped to Algorithm Code `ErrorSignalStatus`.
- The checksum graph binds both representations and every generated code file
  to the exact packaged bytes.
- Both C files and the Production Code manifest (a `rumoca.solveProgram` tool
  annotation, schema-valid under the manifest's `Annotations` list) record the
  BLAKE3 digest of the refined Solve block the C was printed from.

## Directory targets

The built-in manifest declares the structured reference for both Algorithm
Code artifacts. Version 1 copies that predate this declaration inherit the
roles of their registered file IDs and templates. Keep these identities when
renaming a copy. If declaring roles explicitly, mark both Algorithm Code
artifacts with `structured_reference = true`. The executable, its header
and its manifest must all use the emitted projection. The loader refuses
conflicting roles before rendering.

## Safety-assurance status

Run `cargo xtask verify generated-c` for the C99 build and link inventory.
This cannot authorize release. No guidelines attribute is emitted.
See [Production Code release verification](../../../../../infra/verification/production-assurance.md)
for the generator assessment, evidence gaps and deviation handling.

Production Code uses the same fixed-storage, bounded, non-recursive C subset as
`embedded-c-galec` and is designed for analysis against the MISRA C:2025
assurance profile in SPEC_0034 GAL-029/030. This is **not a MISRA compliance
claim**: MISRA Compliance:2020 planning, guideline classification, generator
evidence, deviations, and review records belong to the deploying project.
The shared template uses const pointers to flat element storage for function inputs.

The checksummed eFMU is useful configuration evidence for a DO-178C lifecycle,
but it is not itself a DO-178C compliance showing. Model-to-generated-code
statements retain source-id/byte-range anchors, but a packaged file/line trace
map, project-level structural coverage, target/compiler assumptions, and a
reviewed choice between DO-330 tool qualification and independent output
verification remain required.

## Unsupported

A Production-Code-only container is never emitted. Continuous dynamics,
unsupported GALEC/C constructs, external calls, random operations, and runtime
event iteration fail before any package is committed.

## Verification

- `cli_target_galec_production` checks the AC schema conflict, other schemas, checksum/reference graphs,
  LogicalData coverage, C compilation, and runtime method behavior.
- Negative controls corrupt representation checksums and required mappings.
- `galec_solve_digest_routing` recomputes the recorded Solve digest from the
  checked package and requires a changed program to change it.
- The co-emitted Algorithm Code receives the same parser round-trip checks as
  the `galec` target.

## Example

```sh
rumoca compile Controller.mo --model Controller --target galec-production --output generated
```
