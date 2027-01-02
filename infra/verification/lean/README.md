# Exact cover certificate model

Run `./check.sh` with Lean 4.33.1 (the pin matches the version used in
`docs/dev-guide/src/architecture/cuda-kernel-verification.md`). The toolchain
file permits an elan-managed installation; optionally set `LEAN` to an
absolute executable path. This proof runner is deliberately separate from
Cargo and deployment: it costs no compiler or simulation runtime work.

**Proved:** the streaming certificate predicate accepts an endpoint-adjacent
list of positive, bounded half-open ordinal runs. For every natural ordinal,
if the checker accepts, the count of runs containing it is exactly one inside
`[0, expected)` and zero outside. This holds for arbitrary natural extent and
list length, not merely the seven executable controls (positive, gap,
overlap, duplicate, out-of-range, empty zero extent, zero-width refusal).
The theorem reports its Lean kernel axioms, and warnings (including sorry)
are errors.

**Not proved:** Rust's checked placement-to-range derivation, BTreeMap
insertion/merging, integer machine overflow or representation correspondence,
nor code generation. The mathematical result is the intended acceptance
kernel of `ComputeBlock::validate_exact_output_cover` in
`rumoca-ir-solve/src/tensor/source_view.rs`: the integration still needs
independent Rust tests for refinement to the canonical interval list. A
certificate of this theorem alone never admits a Rust or generated executable
product. No claim about floating-point values, dynamics or speed.
