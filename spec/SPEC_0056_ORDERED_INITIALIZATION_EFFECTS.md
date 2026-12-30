# SPEC_0056: Ordered Initialization File Effects

## Status
PROPOSED

## Summary

An explicit initial algorithm can call the resolved MAT readers, an in-memory MAT v4 encoder and terminal printing through one checked initialization execution path.

## Specification

### Amendments for maintainer vote

| Rule | Owner / where | Brief justification |
| --- | --- | --- |
| INIT-001. Preserve the parameter-binding path of [FLAT-C06](SPEC_0040_IR_STAGE_CONTRACT_CATALOG.md). When the same MAT reader interfaces remain as source calls, carry their checked external identity and ordered operands into DAE. Admit the two readers, the writer and terminal print listed below as a closed set. | Flatten and DAE | A source call binds its declared foreign interface. |
| INIT-002. Admit effects reached directly or through function calls from an explicit model `initial algorithm` when construction proves the execution order, guards and operand availability. Preserve nesting, source spans, call-frame declaration bindings and the checked statement order. Refuse effectful recursion, repeated effect sites inside loops, conflicting initialization writers and operands or guards that need projection results. | [SPEC_0007](SPEC_0007_IR_PIPELINE.md) Stage 3 and DAE construction | Unique source ownership fixes order and availability. |
| INIT-003. Issue one ordered initialization program per proven owner before lowering the iterative projection. The program reads typed String values, scalar operands and tensor descriptors. Each fresh execution runs each active effect site once, with identity scoped to its call occurrence. Retain completed typed results for subsequent projection and update passes. Wire replay rechecks the same ownership and types. A probe of solver choice consumes the retained state or omits effects. | SPEC_0007 Stage 4, Solve construction and shared runtime lifecycle | Projection can revisit values without redoing IO. |
| INIT-004. A read with an invalid path, variable, format or shape fails the current initialization at its original call span. A fatal writer error fails initialization at the writer call span before the surrounding assertion or any later operation. A completed write supplies the declared Boolean result to the surrounding program. A failed assertion ends the attempt before later operations. Completed outputs remain observable if later initialization fails. | Shared initialization execution | Failure preserves source order and diagnostic ownership. |
| INIT-005. Execute the ordered program through the linked simulation component under both interpreter and native execution policies. The solver body and backend consume the same retained values. A target without the checked initialization capability refuses at refinement before emission. | Linked execution and target refinement | Each target either preserves the lifecycle or refuses early. |
| INIT-006. Keep the readers' ordered interface and resource resolution shared with translation. Give the bytes-to-matrix decoder a phase-independent owner and keep file access under the calling lifecycle. Reuse [DAE-C31](SPEC_0040_IR_STAGE_CONTRACT_CATALOG.md)'s terminal call predicate. | [SPEC_0029](SPEC_0029_CRATE_BOUNDARIES.md) and [SPEC_0041](SPEC_0041_CRATE_OWNERSHIP_CATALOG.md) | Both lifecycles use the same read and print identities. |

In INIT-002, ordinary pure calls and assignments can use loops, branches and tensor arguments accepted by their existing execution contracts. The effect restriction applies to the placement of the listed operations. The established model-algorithm `when` event path keeps its own lifecycle under DAE-C31 and SOLVE-C63. This includes direct writes of fixed Real matrix parameters under `when initial()` with a Boolean receiver. The wider scope for explicit `initial algorithm` statements remains proposed.

### Output ownership

A model may produce arrays and byte buffers. Only the calling application may choose a host destination and persist a result. The bundled `Rumoca.IO.PartialFileIO` interface provides read access only. A filename in a model grants no permission to create, truncate, rename or delete a host file or directory. Keep model outputs isolated from input resources, host files and other executions. Enforce output size limits before allocation. Refuse unsupported effects at their source spans, including after wire replay.

### Closed foreign interfaces

Each row requires `external "C"`, its exact symbol, the ordered argument types and output positions, and the row's declared return form. Admission uses the external declaration's identity. The table describes the proposed scope.

| Foreign symbol | Checked operation | Brief justification |
| --- | --- | --- |
| `ModelicaIO_readMatrixSizes` | Read the named rank-two real numeric MAT variable and return its two dimensions through the declared Integer output. Resolve the input path under the FLAT-C06 rules. | Header and matrix extents use the same decoder. |
| `ModelicaIO_readRealMatrix` | Read the named variable using the exact file name, matrix name and checked Integer row and column arguments. Validate the full shape before producing the Real matrix descriptor. Use FLAT-C06's supported formats, conversions and loading-message behavior. | The descriptor certifies the actual matrix extent. |
| `ModelicaIO_writeRealMatrix` | Accept the Boolean return form `success = symbol(fileName, matrixName, matrix, size(matrix, 1), size(matrix, 2), append, format)`. Admit proved `append=false` and `format="4"`. Encode one named rank-two Real matrix into a simulation-owned byte array with `Rumoca.IO.MAT`. The row and column operands must agree with the actual descriptor. The supplied file name identifies the output within this execution only. Return `true` only after the encoded result is available to the caller. Fail at the call if the result cannot be retained. | Failure belongs to the writer operation. |
| `ModelicaInternal_print` | Accept the existing two-String interface with the empty filename, including its declared default. Render the typed message at the operation and report it once in the run's timed diagnostics. | The print follows preceding operations and their assertions. |

The MAT reader interface is shared by translation and DAE through `rumoca_core::foreign_read::MatRead`. DAE construction checks the ordered argument types, output shapes and return form, and derives the checked reader identity again on wire replay. The phase-independent codec is `rumoca_mat`, and `rumoca_core::resource_roots::ResourceRoots` resolves the caller's loaded package roots. The caller owns file access.

### Acceptance evidence

| Control | Required observation | Brief justification |
| --- | --- | --- |
| Translation-only properties | The existing MSL translation-file-read fixtures pass. Changed external signatures and shapes are refused at construction. | The shared catalog preserves structural uses. |
| Initialization ownership | Both linked policies produce one diagnostic with more than one projection pass. An inactive branch produces none. A projection-dependent operand, a repeated effect site and a competing writer each receive a spanned refusal. | Re-entry and guard behavior are observable. |
| MAT read | Compare a valid matrix with the translation evaluator. Reject a missing variable, incompatible extents and malformed data with the responsible call span. | File failure and shape failure preserve provenance. |
| Wreck flow | Run `RumPakStd.Worlds.Ocean.ShipwreckFlow.YatushFlow.run` with the one-cell mesh and unchanged function. Compare continuity and `velocity` with OpenModelica. Verify the single terminal message and returned MAT bytes under both policies. | The fixture exercises nested IO and variable shapes. |
| MAT writer failure | Exceed the output limit. Verify a fatal diagnostic at the writer call span and unchanged host files. The `Could not save ENU velocity` assertion and the later `Cells` diagnostic are absent. | A failing writer produces no Boolean result or later effect. |
| Unsupported export | Request a target without an initialization effect capability and verify a typed refinement refusal. | Emitted targets cannot omit effects. |

After implementation and the vote, incorporate these rules into SPEC_0007 and SPEC_0029 and update their SPEC_0040 and SPEC_0041 catalogs together. Synchronize the Modelica coverage descriptions in [SPEC_0022](SPEC_0022_MLS_COMPILER_COMPLIANCE.md). This proposal grants no execution capability before the implementation and vote.
