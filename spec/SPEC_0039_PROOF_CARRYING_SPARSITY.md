# SPEC_0039: Proof-Carrying Structural Sparsity

## Status
DRAFT

## Summary

Rumoca derives structural sparsity from checked programs and compact domains.
A structural pattern is a sound may-depend relation: entries outside the
pattern are proven zero for every valid execution. Numerical zeros and storage
formats are separate runtime or target choices.

## Specification

### Meaning and Ownership

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| A pattern is a may-depend relation | structural/Solve artifacts | False positives are safe |
| A false negative is a construction defect | all producers | Missing derivatives can corrupt solves |
| Numerical zeros do not change structural patterns | runtime | Values are point-dependent |
| Dense, CSR, CSC, interleaved, and planar are storage policies | runtime/codegen | Layout is not mathematics |
| DAE retains expressions and compact domains, not Jacobian patterns | DAE IR | Sparsity is derived solver metadata |
| Solve artifacts own Jacobian and mass-matrix patterns | phase-solve | Optional solver-facing products |
| Tensor operand patterns stay on checked tensor operations | Solve IR | Kernel semantics need local structure |

`Full` is an explicit conservative pattern, never an implicit default. Every
checked Solve operation has an exhaustive dependency rule. An unavailable
derivative operation fails artifact construction; an unclassified operation is
a compiler error rather than a silently dense or empty dependency.

### Canonical Pattern

A finalized structural pattern has private fields, a checked rectangular
shape, generated provenance, and one canonical representation:

| Representation | Contract |
|---|---|
| `Empty` | No output row depends on an input column |
| `Full` | Every entry may be nonzero |
| `Diagonal` | Only `(i, i)` for the rectangular diagonal may be nonzero |
| `Banded` | Entries are bounded by checked lower/upper bandwidths |
| `Csr` | Row offsets and strictly increasing bounded columns are canonical |
| `Affine` | A compact index domain plus checked row/column affine maps |
| `Stacked` | Segments, each a non-stacked pattern over every column whose local rows a one-to-one contiguous, nested-strided, or listed map places; segments share no row and unplaced rows are empty |

CSR uses `u32` indices. Its row-offset count is `rows + 1`, begins at zero,
ends at the column-index count, and is monotone. Columns are in bounds and
strictly increasing within each row. Duplicate and unsorted entries are
rejected. Affine patterns remain O(domain rank + access count); materializing
one entry per domain point in canonical IR is prohibited.

Pattern fields do not derive `Default` or `Deserialize`. Private current-wire
records decode through the same pattern operations. Derived patterns are absent
from canonical Solve wire data and are reconstructed deterministically from
the decoded programs and domains.

### Packed layout facts at exact call sites

The Solve phase can bind an Integer index vector to the call or region entry
that supplies it. The accepted origins are aggregate cells with exact issued
Integer intervals and direct reads of existing immutable bindings. A scalar-row call
must establish every cell from its checked reaching write and the callee's
Integer domain. Model storage reads supply no literal value. Typed calls
preserve operand order, and compact regions can forward invariant captures.
Fold carries and binders supply no immutable input fact. Each result stays
scoped to its invocation path and does not refine other sites of the same
owner or an independently entered runtime frame.

For packed triangular rows, inclusive row ends and one-based columns can
construct the same checked storage layout and parent-order witness as a
directly supplied offset table. The source facts establish storage and
dependency order. Numerical specialization needs the original operation and
fault proof as well.

### Dependency Derivation

Every initialized register carries one exact may-depend set. Absence from the
register table is a construction error; there is no unknown dependency state.

Fixed tensor-update dependency selection consumes a rank-sized view containing
only whole axes and constant indices. Runtime indices and slices retain the
conservative patch-and-selector rule; a prior Boolean classification cannot
authorize an unreachable dynamic case inside fixed selection.

| Operation | Derived dependency |
|---|---|
| Literal/time/ordinary parameter load | Empty with respect to solver seeds |
| Seed or selected unknown coordinate | Its checked singleton column |
| Move/unary | Operand dependencies |
| Binary/comparison | Union of both operands |
| Select/conditional | Union of condition and every value branch |
| Static array index | Exact selected dependency |
| Bounded dynamic index | Union of the complete selectable run |
| Function call | Checked argument substitution into the function summary |
| Recursive function group | Least monotone fixed point over finite summaries |
| Map/stencil | Compact affine propagation over its owner domain |
| Matrix multiply | Algebraic propagation from both operand patterns |
| Linear solve | All matrix/RHS dependencies unless a proved diagonal or block rule applies |
| Runtime/effect operation | Union of its explicit register operands; the independent effect query records the runtime effect |
| Compute block of several nodes | `Stacked` segments of its nodes over the rows each owns; an affine node keeps its `Affine` relation over its domain ordinals, placed through its output map, and a matrix product or solve is `Full` over its rows |

Algebraic cancellation does not remove a dependency unless a separately proved
rewrite establishes the identity under the selected numeric semantics.

Numerical AD may omit arithmetic for tangents proved zero by its derivative
rules in the declared seed domain. This proof follows construction, never
sampled zero values, and does not prove the primal value constant: a discrete
operation can have zero tangent while its value changes. Original primal
operations, call owners, assertions, activation, and tensor domains remain
intact. Ordinary parameter independence applies only
to solver-Y differentiation; initialization and parameter sensitivities retain
their parameter seeds. A restricted projection seed domain requires a separate
source-bound artifact and cannot replace a general sensitivity artifact.
Materializing inactive tangents or changing AD lane layout preserves compact
tensor fills, transposes, and concatenations. A transpose may be shared only
for the same immutable register run, shape, and lowering context; tensor extent
must not become a list of scalar copy operations.

### Differentiation, Coloring, and Execution

`SolveArtifacts` may contain structural patterns for continuous, implicit,
manifold, initialization, and requested sensitivity Jacobians. Patterns use
typed row and layout identities during construction; finalized ordinals are
layout only.

Column coloring is derived from a finalized pattern. Construction proves:

- every column occurs in exactly one color;
- columns in one color have disjoint affected-row sets;
- ordering is deterministic.

Compressed AD is selected when the color count is lower than the column count.
Otherwise ordinary AD is used. A backend may choose dense execution for a
sparse pattern, but may not discard or weaken the certificate.

The versioned execution policy compares deterministic operation, storage, and
symbolic-fill estimates. A tie selects dense execution. The first native
consumer is the Diffsol/Faer Model Exchange host; generated and additional
runtime targets consume the same artifact rather than re-deriving sparsity.

#### Parent-ordered forward schedules

A checked square lower-triangular pattern whose rows each contain exactly
their parent's complete column prefix followed by their own diagonal can issue
an ancestry schedule. The checker follows the ordered support directly and
admits the ancestry before constructing packed storage. A diagonal-only row
is a root. A forward schedule may group maximal single-child paths into
stages. Each row appears once, every chain starts at a root or reads a parent
from a completed stage, and chains in one stage have disjoint destinations.
A chain preserves parent-first order.

A maximal single-child chain starting at a root also owns the root update of
its tree. Its destinations are its packed matrix cells and right-hand-side
rows. Each destination receives the same descendant pivots in descending
order before the chain's own pivots execute. The tail's contribution list
issues this order once, because every off-chain descendant inherits the
tail's complete prefix. Distinct destinations can run concurrently when
their arithmetic and failure contracts are preserved.

A typed call can also supply an explicit packed layout through its one-based
Integer vectors of row offsets and column indices. Admission checks the exact
argument definitions, the initial and final offsets, each row range and its
strictly increasing columns, then applies the same parent-prefix check.
An eager selection between bitwise identical literal tensors preserves
their value. Computing the condition retains its original effects and faults.
An explicit layout certifies addresses only. It cannot supply a derivative
pattern or certify zeros outside its stored entries.

The schedule only proves dependencies in that pattern. An execution plan
must tie the pattern to the original operations and prove their arithmetic,
reads, writes, and fault order before using the schedule. Lane count and
storage remain target choices. A matrix pattern alone cannot certify a
separate kinematics producer or a numerical precondition such as positivity.

For a Binary64 packed substitution, Solve preparation may verify the native
ordered update schedule of an exact entered call by a bounded trace. The trace
uses distinct symbols for its unknown Real input cells, evaluates checked
Integer addresses and branch decisions, and preserves ordered Real operators
and unresolved Real predicates as value terms. The numerical witness requires
equality of the result terms and successful completion of the original
assertion outputs. The selected schedule keeps only the checked compact row
layout. A trace with unsupported operations, unproved bounds or failure,
or exhaustion of the checking budget leaves the original call available.

#### Rank updates on an ancestry pattern

A checked ancestry schedule can admit the potential updates from a diagonal
weighted product of a checked row pattern, such as `Jᵀ W J`. Each row's
support must fit inside the complete ancestry prefix of its last supported
coordinate. The prefix property then proves that every pair of coordinates
in that row has a storage slot in the original lower triangle. Empty rows
have no destinations. A row that spans separate branches or roots declines
the whole admission.

The view retains the original Jacobian pattern and packed layout. It proves
storage closure without generating per-entry outer-product operations. An
executable refinement also checks the original tensor operations, activation,
row order, and arithmetic and failure contracts. Target preparation can group
independent destinations across lanes or tile widths using the declared target
profile in SPEC_0048. The final emitter lowers those groups. When several
source rows update the same destination, the executor retains the authored
update order for that destination.

### Complex Values

Complex sparsity is first expressed at semantic element-block granularity.
Checked derivative rules expand each complex dependency to a real-lane block.
The conservative expansion is a full 2-by-2 block. Internal block zeros are
removed only by a proved derivative rule. This section is governed jointly
with [SPEC_0035](SPEC_0035_COMPLEX_NUMERIC_TYPES.md).

### Correct Construction and Evidence

Raw pattern claims, unchecked constructors, mutable pattern fields, and
post-construction root validation are prohibited. Solve construction derives
patterns rather than accepting caller annotations.

Certification receipts retain the semantic owner, source/generated
provenance, derivation rule, input/output identities, and resulting pattern
identity. Runtime IR need not retain a full proof tree. The intended formal
theorem is that dependency derivation never omits a coordinate that can affect
an output.

## Verification

- Unit tests cover every Solve operation and dependency rule.
- Negative tests cover malformed CSR/affine data, overflow, duplicates,
  missing provenance, and cross-owner identities.
- Property tests compare optimized derivation with an independent conservative
  reference interpreter.
- Sparse/color-compressed and dense executions produce equivalent results.
- Scaling tests prove compact affine metadata is independent of domain
  cardinality.
- Representative structured MSL models exercise the Faer consumer and record
  deterministic policy decisions.

## Implementation Plan

| Phase | Delivers | Promotion evidence |
|---|---|---|
| 1 | Checked canonical patterns and sound dependency lattice | Operation and negative tests |
| 2 | Constructor-derived Solve patterns and coloring | Artifact and wire round trips |
| 3 | Compressed AD and tensor-kernel consumption | Dense/sparse equivalence |
| 4 | Diffsol/Faer native consumer and deterministic policy | MSL simulations and benchmarks |

**Promotion:** ACCEPTED after phases 1-4 are implemented and all production
pattern entry points construct rather than deserialize or mutate raw fields.

## References

- [SPEC_0007](SPEC_0007_IR_PIPELINE.md) — phase and artifact ownership
- [SPEC_0032](SPEC_0032_RANGE_PRESERVING_TENSORS.md) — compact domains
- [SPEC_0035](SPEC_0035_COMPLEX_NUMERIC_TYPES.md) — complex element blocks
- [SPEC_0036](SPEC_0036_VALID_BY_CONSTRUCTION_IR.md) — construction rules
