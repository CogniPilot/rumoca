# SPEC_0001: DefId for Stable References

## Status
ACCEPTED

## Summary
Rumoca uses source declaration `DefId`s for resolved declarations and
instance-unique identity for post-instantiation Flat/DAE runtime components.

## Specification

### DefId Structure
```rust
/// Located in rumoca-core/src/ir_primitives.rs
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct DefId(pub u64);

impl DefId {
    pub fn new(index: u64) -> Self;
    pub fn index(&self) -> u64;
}
```

A `DefId` is an identity: its size and order mean nothing. In a human-readable
format (JSON) it is written as a decimal string, because a JSON number is exact
only up to 2^53 in JavaScript; in a binary format it is the plain `u64`. A
reader also accepts the plain number that artifacts recorded before this rule
carry.

### Identity Domains

| Identity | Owner/Where | Rule |
|---|---|---|
| Source declaration `DefId` | Resolve / class tree | One id per syntactic declaration |
| Instance identity | Flat, DAE, Solve, Sim | One id/key per concrete runtime component instance |
| Rendered name | Diagnostics, serialization, display | Never compiler semantic identity |

Source declaration identity and instance identity are different domains. A
component declaration inside a reusable class has one source declaration
`DefId`, but each instantiation of that declaration is a different runtime
component and MUST have unique post-instantiation identity.

### Assignment Rules

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| DefIds are assigned during resolve for source/class-tree declarations | Resolve | Declaration lookup needs stable ids |
| Each syntactic declaration gets exactly one source declaration DefId | Resolve | Source declarations are not duplicated |
| Flat/DAE runtime components use instance-unique identity | Flatten and later | Reused classes create distinct unknowns |
| `DefId(0)` is the unset identity; resolve never mints it | Core ids, resolve | A defaulted field is provably unset |
| A DefId is derived from what the declaration is: a builtin, class or component from its kind, qualified name and ordinal among declarations of that kind and name; a loop or comprehension iterator from its enclosing class's DefId, its order in that class and its name. Never from allocation order or a source position | Resolve (`identity`, the one mint) | The same declaration has the same DefId in every session and on every machine, so an artifact reused after an unrelated edit, or fetched from a shared cache, names the same declarations |
| Two different declarations never share a DefId: a hash collision is recorded at the mint and fails the resolve (`ER140`) | Resolve | A collision must refuse the build, not merge two declarations |
| No code reads a DefId's magnitude: builtin membership is a set, not a range | Resolve and later | A hash has no order |
| Flat output identity never includes a `DefId` or `TypeId` value | Flat ([FLAT-C07](SPEC_0040_IR_STAGE_CONTRACT_CATALOG.md#0-flat-stage-contract-catalog-spec_0007-stage-2)) | A `TypeId` is still session-local; `Model::canonical_json` renumbers both by first appearance |

Instance-unique identity may be represented by a dedicated instance `DefId`, or
by a small structured key whose identity fields are all `DefId` /
`InstanceId`-like opaque ids. Rendered names, flat paths, and
component-reference display text are not valid identity fields.

### What Gets a DefId
- Class definitions (model, block, connector, record, function, etc.)
- Component declarations
- Parameter declarations
- For-loop iterators
- Function formal parameters
- Nested class definitions

### What Does NOT Get a DefId
- Expressions
- Equations
- Statements
- Annotations

### Semantic Identity Keys

**Hard rule:** compiler semantic identity is resolved-id based. Compiler data
structures that identify declarations MUST key by `DefId`; compiler data
structures that identify concrete post-instantiation components MUST key by an
instance-unique resolved id/key. After name resolution, string hashing is not
permitted for compiler semantic identity. Inside name resolution, the identity
mint is the one place that hashes a declaration's qualified name, to derive
its `DefId`.
Rendered strings, `VarName`, flat names, component-reference display text, and
other textual names are display/source/protocol data, not semantic identity.

Hashing rendered text for compiler identity is prohibited. This includes
hashing a `String`, `&str`, `VarName`, cached display name, rendered
`ComponentPath`, or rendered `ComponentReference` in any semantic map. Hashing a
wrapper around those textual values is also prohibited. If code wants such a key
after resolution, that is a phase-boundary bug: move the `DefId` to that point
and key by `DefId`.

Allowed semantic keys after resolution:
- `DefId` for source declarations
- Instance `DefId` for concrete Flat/DAE runtime components
- Tuples or structs whose identity fields are `DefId` / `InstanceId` values
- Opaque local indices allocated from resolved-id-keyed tables and not
  reconstructable from rendered text

Allowed exceptions:
- Name-resolution scopes before a declaration has been resolved. These must use
  structured component-reference keys, not raw string keys, and must produce
  `DefId` results. They must not escape the resolution phase or be reused as
  downstream semantic identity.
- Serialized JSON, diagnostics, user-facing output, and source text boundaries.
- Builtin registries or protocol/config maps where the external contract is a
  textual name.

If a phase needs to look up metadata for a resolved class, component, iterator,
or function parameter, the lookup key is the declaration's `DefId`. Re-parsing
or hashing a rendered name to recover identity is prohibited. If the code only
has a textual name at that point, carry the `DefId` forward instead of
recreating identity from text.

For flattened component instances, source declaration DefId and instance
identity are distinct concepts. A variable such as `a.y` and a sibling variable
`b.y` may originate from the same source declaration `y`, but they are different
runtime unknowns and MUST have different post-instantiation identity. Downstream
DAE/Solve/Sim code must key or compare such variables by the instance identity,
not by the reused source declaration DefId.

If downstream code needs to answer "does this instance originate from this
source declaration?", it must use explicit ancestry metadata such as the
declaration chain from `ClassDefIndex::def_ancestry` or the occurrence owner
chain in `flat::Model::instance_relations`, not string prefix checks or equality
on reused source declaration ids.

`InstanceId(0)` is reserved as `InstanceId::UNSET`: instantiation allocates
occurrence identities from one, so a defaulted occurrence field is provably
unset and stage contracts reject it instead of accepting it as an instance.

## Rationale
- Inspired by Rust compiler's `DefId` which provides stable cross-crate references
- 64 bits keep a collision between content-derived ids negligible (about one
  library in 3.7 billion at 100,000 declarations), and the collision check
  makes the remainder a refused build
- Copy semantics enable efficient passing without cloning

## References
- Rust compiler DefId: https://rustc-dev-guide.rust-lang.org/ty.html
