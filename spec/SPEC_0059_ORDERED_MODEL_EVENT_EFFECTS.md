# SPEC_0059: Ordered Model Event Effects

## Status
PROPOSED

## Summary

Retain a checked sequence of resource reads, in-memory outputs and assertions across function calls, bounded loops and accepted model events.

## Specification

### Amendments for maintainer vote

This extends [SPEC_0056](SPEC_0056_ORDERED_INITIALIZATION_EFFECTS.md) beyond an explicit `initial algorithm`. [SPEC_0040 SOLVE-C63](SPEC_0040_IR_STAGE_CONTRACT_CATALOG.md) covers two implemented cases. A discarded event call publishes a numeric matrix for optional host export. A direct initial call with a Boolean receiver and fixed matrix parameter retains a v4, v6 or v7 buffer. The same initial branch can append to its own v4 buffer. The broader effects below remain proposed.

| Rule | Owner / where | Brief justification |
| --- | --- | --- |
| EFFECT-001. Extend the closed [FLAT-C06](SPEC_0040_IR_STAGE_CONTRACT_CATALOG.md) catalog only for parameter reads of numbered lines and the pure scanners below. Resolve every retained call by its exact instance, declaration, ordered arguments, result positions and defaults. Preserve each receiver, including omitted outputs. | Flat and DAE construction | Ignoring a result still evaluates the call once. |
| EFFECT-002. Retain an ordered program rooted at an explicit initial algorithm or a model algorithm guarded by `initial()`, a `sample` event or `terminal()`. Admit an isolated resultless call in a `when terminal()` equation with no competing effect on its resource. Preserve branch order, loop iteration order, local bindings, returns, assertion levels and source spans through nested calls. Prove finite iteration domains on entry to each effectful loop. Refuse recursion through effects and conflicting unordered owners. | [SPEC_0007](SPEC_0007_IR_PIPELINE.md), DAE-C11 and DAE-C31 | A source statement can execute many times in one event. |
| EFFECT-003. Before iterative initialization, require available guards and inputs independent of projection. Evaluate each active initialization invocation once and freeze its typed results for every initialization iteration. A single source invocation has one owner across initialization and the first event. | DAE construction and linked initialization | Projection retries must observe the same inputs. |
| EFFECT-004. For later events, prove the program can follow event settlement. Use the selected branch and its captured source operands. Reject dependencies from an effect result back into event selection or current algebraic settlement. Commit effects only after an accepted step and a settled event, in source order. | DAE construction and [SOLVE-C63](SPEC_0040_IR_STAGE_CONTRACT_CATALOG.md) | Speculative states must leave outputs unchanged. |
| EFFECT-005. Identify an invocation by component execution, committed event ordinal, owner, call path, statement and enclosing iteration coordinates. Never execute on trial steps, root searches, rejected attempts or choice probes. Refuse capabilities permitting rollback across an irreversible operation. | Linked component lifecycle | Distinct accepted events can share a timestamp. |
| EFFECT-006. A fatal operation failure or failed error assertion stops the program at its source span. Preserve completed actions and report the call chain. Do not produce a synthetic return value, retry the action or execute later operations. | Execution and timed diagnostics | A later assertion cannot replace the original failure. |
| EFFECT-007. Recheck identities, order and availability on wire replay. Interpreter and native execution consume the same program. Refuse unsupported targets at refinement. | Solve construction and target refinement | An export cannot silently discard actions. |

### Proposed interfaces

The output ownership rules in [SPEC_0056](SPEC_0056_ORDERED_INITIALIZATION_EFFECTS.md#output-ownership) also apply to events. The model can refer only to its own execution's outputs when replacing a result. A checked foreign declaration alone grants no access to the host filesystem.

Each external interface requires `external "C"` and the MSL 4.1.0 declaration shape, including argument direction, type, rank, output order and return form. The names below are external symbols.

| Rule | Owner / where | Brief justification |
| --- | --- | --- |
| Reuse INIT-006 for MAT reads and console printing. For retained calls, resolve `ModelicaInternal_fullPathName(name)` in the same namespace as its operand. Use a virtual name for an in-memory output. | Shared checked interfaces | Paths and matrix shapes retain existing semantics. |
| In an output replacement, `ModelicaInternal_stat(name)`, `ModelicaStreams_closeFile(fileName)` and `ModelicaInternal_removeFile(fileName)` apply only to that same execution-owned buffer. Require a proven binding to the output. Preserve the caller's status checks and branches. | Execution output storage | An output label must never resolve to a host path. |
| `ModelicaInternal_readLine(fileName, lineNumber, endOfFile)` returns a String and sets the Boolean output using one-based lines. Use a fixed file snapshot for translation. Scope retained handles to the component execution. | Execution file provider | Repeated line reads must respect the requested index. |
| Keep the INIT-003 writer lifecycle and INIT-004 failure behavior. Extend `ModelicaIO_writeRealMatrix` to overwrite formats `"6"` and `"7"` and append to an existing dense little-endian real v4 buffer. Validate the entire input before replacement. Preserve unrelated matrices and replace by exact name. | `Rumoca.IO.MAT` | Encoding operates entirely on Modelica arrays. |
| `ModelicaStrings_skipWhiteSpace(string, startIndex)` returns the next Integer index. `ModelicaStrings_scanInteger(string, startIndex, unsigned, nextIndex, number)` supplies both Integer outputs. For parameter reads, also check `ModelicaStrings_scanReal` with a Real second output and `ModelicaStrings_scanString` and `ModelicaStrings_scanIdentifier` without the unsigned input and with a String second output. Keep the scanner's failure index and the caller's error path. | Pure Modelica string operations | Invalid data must reach the caller's syntax assertion. |

### Existing construction boundaries

`crates/rumoca-phase-dae/src/construction/terminal_print.rs`

```rust
pub(in crate::construction) fn terminal_print_message<'a>(
    flat: &flat::Model,
    callee: &Reference,
    arguments: &'a [Expression],
) -> Option<&'a Expression>
```

The current print operation passes through `EventActionOperation<'dae>::Print` in `crates/rumoca-ir-dae/src/events.rs` and `SolveEventActionKind::Print` in `crates/rumoca-ir-solve/src/model.rs`.

### Acceptance evidence

| Control | Required observation | Brief justification |
| --- | --- | --- |
| Initialization and RAM | Verify every loaded bit, malformed and missing lines, repeated projection, two loop iterations and two independent components in both policies. | Frozen reads preserve initialization data. |
| Sampled FFT and terminal actions | Verify unchanged host files, decoded output buffers, dimensions, message order and operation counts across retries, inactive branches and equal-time events. | A trace alone cannot verify a file. |
| Matrix round trips | Independently decode all formats, replacement and append. Check unchanged input after a malformed trailing record, and no later print after a failed write. | File contents and failure order are observable. |
| Construction and export | Reject altered signatures, cyclic guards, unordered conflicts, forged wire plans and exports lacking the capability. | Refusals precede any host operation. |

After approval and implementation, fold these amendments into SPEC_0007, SPEC_0029, SPEC_0038 and their catalogs, and synchronize SPEC_0022.
