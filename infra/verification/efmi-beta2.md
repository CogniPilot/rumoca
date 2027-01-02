# eFMI 1.0.0 Beta 2 release checklist

The exporters are experimental. The [published candidate](https://www.efmi-standard.org/media/home/eFMI-Standard-1.0.0-Beta-2.html)
and its [distribution](https://www.efmi-standard.org/resources/) are the
reference. The [schema pin](../../crates/rumoca-phase-codegen/src/templates/galec/schemas/README.md)
records the archive checksum and license.

## Reproduce the official schema discrepancy

With a CLI built with `fmu-packaging`, unpack the pinned ZIP separately and
set `XSD` to its `xml-schema-definitions` directory. Work in a clean directory
for each independent checker run.

```sh
rumoca compile examples/models/GalecCounter.mo --model GalecCounter \
  --target galec-production -o target/beta2
pkg=target/beta2/GalecCounter
diff -qr -x README.md "$XSD" "$pkg/schemas"
xmllint --noout --schema "$XSD/efmiContainerManifest.xsd" "$pkg/__content.xml"
xmllint --noout --schema "$XSD/ProductionCode/efmiProductionCodeManifest.xsd" "$pkg/ProductionCode/manifest.xml"
xmllint --noout --schema "$XSD/AlgorithmCode/efmiAlgorithmCodeManifest.xsd" "$pkg/AlgorithmCode/manifest.xml"
```

Sections 3.4 and 4.1.3 require six functions. The published AC schema
(lines 32–35) permits exactly three and rejects the fourth. The CLI tests
require this rejection and validate against a temporary copy with only
that cardinality changed to six. The copy never enters the package.
A test against this interpretation cannot establish official validity.

The 2026-10-07 Beta 2 distribution has SHA-256
`4bf2c9d345abdcb4b561ec0a0df908e48857d8116f6fa088b5a7868fe0ff34fa`.
The AC XSD has SHA-256
`20973f05a2c2f76a12ca9a94d090a68bf715cadd3a1b270875f8e8b0e9672407`.
For GalecCounter the container and Production Code manifests validate.
Algorithm Code should also validate with all six normative functions.
Instead xmllint exits 3 at `InitializeInputs` on manifest line 15.
This blocks a conformance claim. No upstream correction has been verified.

## Independent replay

The Linux binaries job records `beta2.json` on current builds. Use a fresh
report path and xmllint. For the optional compatibility check, set
`checker` to a checkout of [MAP's Python checker](https://github.com/modelica/efmi-compliancechecker)
at `edf33452ed0628bde1d8102c77b1030259ad5f57` (1.0.1). Use an isolated
CPython 3.13.11 x86-64 Linux environment. For schema-only replay, skip the
install step and omit `--checker`.

```sh
python -m pip install --require-hashes --only-binary=:all: --no-deps \
  -r infra/verification/efmi-checker-requirements.txt
python -B -m unittest discover -s infra/verification -p test_efmi_beta2.py
python -B infra/verification/check_efmi_beta2.py \
  --package target/beta2/GalecCounter.efmu --report target/beta2/beta2.json \
  --checker "$checker"
```

The regression requires the exact lifecycle, links, schema tree, published
diagnostic and successful isolated six-function control. Unexpected success,
additional diagnostics or checker source drift require investigation.
A successful run records `conformance_established: false`.

The 2025-11-18 maintenance checker predates this draft. It rejects the
original extension, then a byte-identical copy renamed to `.fmu` for lacking
the `eFMU/` prefix. Only a separate prefixed archive reaches its AC schema
and `block.samplePeriod` parser errors (line 13, column 14). These are
compatibility observations. Preserve the §4.1.2 clock reference and keep
the original package unchanged.

[Container Manager 1.0.1](https://github.com/modelica/efmi-containermanager/releases)
could add independent archive checks on Windows with .NET Framework 4.8.
The Linux verification environment has no such runtime or verified release
executable. A Windows job needs a pinned binary digest, confirmed noninteractive
invocation and validated expected results first. No such run is credited.
The [MAP test case library](https://github.com/modelica/efmi-testcases) is
a candidate for additional fixtures after pinning a revision and checking
draft compatibility and redistribution terms. Ordinary FMI 3 FMU checks
with FMPy or fmusim provide separate evidence.

## Remaining evidence

- [ ] Resolve the AC contradiction upstream. Verify all manifests against
  unmodified release schemas, recompute the checksum web, check each logical
  binding and run an independent [compliance checker](https://github.com/modelica/efmi-compliancechecker)
  with support for the same grammar.
- [ ] Verify the complete §§3.2–3.9 syntax and analyses with independent
  positive and negative fixtures. The checked subset restricts helper effects,
  declaration forms, array definitions, subscript proofs and operator lifts.
  It does not establish full liveness of every element. In particular the
  generated clock can be used only by the manifest. Review all accepted
  cases against the normative use requirements and the range syntax.
- [ ] Exercise tunable overrides, recalculation before stepping, input
  replacement, resets, partial failures and the caller's protocol obligations.
  Use the five explicit initialization functions in order. The convenience
  C startup expects the host to supply inputs. Do not treat it as a seventh
  interface function.
- [ ] Check §3.10 status handling and §3.11 numerical cases across the
  independent evaluator, Solve and deployed C. Include loss of precision,
  signed zeros, NaNs, infinities and the GALEC `atan2` domain boundary.
  A GALEC result on that boundary can differ from a host Modelica math
  library. No general cross-language equivalence claim follows from replay.
- [ ] Run the [Production Code assurance gate](production-assurance.md)
  for the actual product and target. Resolve findings, validate scratch and
  stack bounds, and complete project-level compliance records.
- [ ] Rerun the [numerical comparison](../../docs/dev-guide/src/contributing/testing.md)
  with the final compiler. Require the original deterministic budgets and
  parity thresholds. Keep host timing separate from target measurements.

## Checked subset and integration boundary

The checked path rejects ambiguous quoted bindings (EG012), unproved
explicit loop directions (EG044) and ranges outside the supported ordered
finite numeric literals (EG045). Range literals must match the declared
type and exclude negative zero. Pure-call lowering also refuses ranged
parameters and helper names that collide with built-ins, including lifted
forms. The evaluator can exercise parameter saturation independently.
A checked GALEC program can therefore still be refused by Solve.

Carry the phase-issued refinement through emission. The low-level Solve
root checks storage and initialization order. It permits updates to earlier
classes for saturation. The source-level permission for each write relies
on GALEC validation and refinement. In particular, a manifest clock alone
does not establish the GALEC read requirements in §3.9. Check both the
sample period and the clock constant on the actual product.

### Real built-in domain boundaries

Beta 2 section 3.11 L-3 gives a NaN for direct GALEC `atan2(y,x)` on
the origin and the nonpositive axis at zero y. Modelica evaluation can
distinguish the zero signs there. The Modelica exporter rejects an unproved
domain before rendering with `unsupported-feature:atan2-domain`. A normal
binary32 nonzero literal y or positive literal x suffices. Dynamic pairs,
even if a caller always supplies safe inputs, need stronger evidence.
Direct GALEC keeps the draft behavior. The scalar sign lowering propagates
an unordered Real. Lifted sign requires a per-element selection and is
currently refused with a source diagnostic.

Review nonfinite inputs separately from finite equivalence. In particular,
GALEC Real extrema propagate NaNs. Modelica-side evaluators can retain the
other operand and differ on argument order. No cross-language equivalence
claim covers those cases. Derivative expansion can propagate additional
NaNs through zero products without setting a GALEC signal.
