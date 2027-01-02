# Production Code assurance

Both built-in C exports target C99 and the MISRA C:2025 design profile.
[eFMI Beta 2](https://www.efmi-standard.org/media/home/eFMI-Standard-1.0.0-Beta-2.html)
recognizes both 2023 and 2025. Reassess older evidence before reuse.
Production manifests omit `guidelines`. **No compliance claim is supported.**
Normal generation, public CI and release builds require no per-output
MISRA checker. A successful build does not close a generator obligation.

## Reproduce an eFMU and check the evidence

The normal `galec-production` CLI export writes a directory, the eFMU and
a sibling `<model>.efmu.evidence.json`. The companion stays outside the
standard container. Save the three outputs and trusted pins from the build
together. For example, run from the repository root in Bash.

```bash
cargo build --locked -p rumoca --bin rumoca --features fmu-packaging
cli=target/debug/rumoca
entry=examples/models/GalecCounter.mo
out=$(mktemp -d)
"$cli" compile "$entry" --model GalecCounter --target galec-production \
  --cache-dir "$out/cache" -o "$out/product"
package="$out/product/GalecCounter.efmu"
sha() { sha256sum "$1" | cut -d' ' -f1; }
pins=(--compiler "$cli" --compiler-sha256 "$(sha "$cli")"
      --entry "$entry" --entry-sha256 "$(sha "$entry")"
      --model GalecCounter --target galec-production --package "$package"
      --receipt-sha256 "$(sha "$package.evidence.json")")
python3 -B infra/verification/replay_efmu.py "${pins[@]}"
python3 -B infra/verification/test_replay_efmu.py "${pins[@]}"
```

For later review obtain the pins and invocation from a controlled build
record. Recomputing trusted pins from untrusted files defeats the identity
check. Preserve the path spelling and target configuration. For static
sharing pass `--inline-policy all` to generation and replay. The verifier
uses only the supplied local compiler and fresh cache. It checks the
original ZIP and directory byte for byte, reissues the checked program,
then reconstructs only the session UUIDs, UTC time and dependent manifest
links. Session fields change between exports. The original archive digest
is specific to one export. Use this replay for built-in, single-entry
models. It does not establish independent semantics or tool qualification.

The `rumoca.efmu-evidence.v1` record binds nonempty source buffers where
available, render inputs, representation files and archive by SHA-256.
It includes BLAKE3 identities for the structured reference, logical and
deployed Solve programs, ordered sharing representatives and schedule
configuration. Keep the entry pin even if no source buffers survived.
The companion supplies artifact identities to the project evidence index.
Measurements, requirements coverage and project approvals stay separate.

The schedule binds the optional DoStep `terminal_plan`. A null plan keeps
the original stores and status packing. For the shared straight-line
subset, Solve checks that every input read precedes publication, all six
signal slots receive false, and no later operation can signal or fault.
Each projected aggregate requires one disjoint output field and a complete
ordered cover by in-bounds constant coordinates. The template writes the
same scalar at its original operation ordinal, skips the redundant copies
and publishes zero status. The caller must provide exclusive access to the
instance during the step. This preserves the public call boundary without
assuming finite inputs. A separate
`terminal_initialization_plan` may apply to literal output initialization
when the same checks exclude every rollback edge. A `scratch_free` flag
requires an unnested ordinary frame with no private members, no surviving
pooled register and no higher-rank input mirror. The header excludes only
the certified method frames from the lifecycle union. Rebuild all callers
with that header. Stack use and storage for other methods remain separate.

Replay compares both plans against a fresh deployment. When the resource
certificate is available, replay also checks method order, cell totals,
axis bounds and the complete row-major cover at the indicated instruction
ordinals. These checks validate the disclosed arithmetic. Reissuance still
establishes which rows belong to the source. No formal proof credit follows. For the generic
`MatchedAD` comparison, check both the portable and `--share-calls` reports
and the exceptional-input corpus before accepting a change.

The matched binary32 host reference evaluates the ordered product rule,
including zero seeds, under nontrapping nearest-even arithmetic with gradual
underflow. Beta 2 §3.10 specifies quiet NaN propagation. No unique payload
or sign is assumed here. The host class check requires a quiet NaN at each
expected position and exact bits elsewhere, including signed zeros. It
rejects signaling NaNs, stale status and incorrect recovery. Keep the strict
bitwise differential as a separate result. If an integration requires
specific NaN encodings, exclude the opt-in schedule without evidence for
its exact compiler, flags and target. Neither result generalizes to other
programs, trapping arithmetic or fast-math builds.

### What the checked bounds cover

The optional `rumoca.deployed-resources.v1` receipt is limited to a
straight-line, statically shared deployment. Every one of six methods must
qualify. Method rows count Solve instructions, slot cells, register cells
and their sum. Axis rows record instruction, dimension, inclusive one-based
bounds and extent. A bulk instruction counts once. These figures cannot
substitute for linked flash, target bytes, stack bounds, or WCET. Replay
recomputes the facts from checked Solve, sharing its interval analysis.

For Beta 2 §3.8 the source validator checks the call graph, static
dimensions and decidable bounds. The sharing pass admits only bounded
coordinate loops and resolves every selected cell. General interprocedural
bounds and source-level operation counts remain open. The published HTML
has a heading without detailed text for §3.8 item 4. The released XSD
discrepancy is documented in [the checker guide](efmi-beta2.md).

`RefinedAlgorithmBlock::finite_step_certificate(Some(k))` checks a
conditional magnitude bound for the admitted shared Real graph. Every
input must already be finite with magnitude at most 2^k. For each ordered
addition or subtraction the upper exponent is one above the larger
operand bound. Multiplication adds the exponents. The checker requires
representable endpoints in the selected binary32 or binary64 profile.
Under nearest-even rounding this excludes overflow, invalid arithmetic,
NaN and infinity for those operations. Inexact and tiny results remain
possible. Division, transcendental functions, unrestricted state, opaque
calls and unproved effects cannot use this argument. The CLI presumes no
input contract and records no such certificate. No guard is removed on
this basis. Check the premise separately before using the Rust replay API.

Run `cargo test --locked -p rumoca-phase-solve --lib lower::algorithm_block`
for mutation tests and the Cartesian read/update oracle over ranks one
and two, extents 1 through 8 and constant indices −1 through 9. This is
SPEC_0037 L1 differential evidence. There is no new Kani or Lean proof.

The direct allocator check for Dir 4.12 and Rule 21.3 constrains six
spellings in the shared kernel templates and fixed wrappers under the
documented substitution assumptions. Preprocessing, indirect calls,
other substitutions and integration remain open.

## What must hold for every admitted program

Quantify over checked GALEC packages with the corresponding checked Solve
refinement, the two default built-in C targets and their fixed shared runtime.
Each template branch and every allowed typed substitution must preserve the
applicable property. Account for combinations across template branches and
translation units. A test exercises a witness. It cannot establish that
quantifier. Custom templates, experimental scheduling profiles, FMI 3, the
Rust implementation as a C product and application integration are outside
this assessment. Reopen the scope before reusing evidence there.

| Boundary | Preservation argument to check | Counterexample or outstanding work |
| --- | --- | --- |
| Template-local | Inspect all literal declarations, expressions, headers and exits, including fault paths. Use only the selected checked operations. | Review the complete set of emitted constructs and configuration branches. |
| Typed substitution | Trace each name, size, index, literal, operation and call to its checked source, type, domain and permitted C spelling. Reject unproved values upstream. | Check collisions after identifier conversion, overflow, zero extents and out-of-range indices. A typed IR alone cannot prove safe C interpolation. |
| Schedule and lifetime | Prove reads follow initialization and storage reuse respects last use, alias restrictions, nested calls and rollback. Keep selection and allocation upstream of printing. | Adversarial branches, failure paths, overlapping arrays and simultaneous calls need independent coverage. |
| Whole program and runtime | Supply one matching runtime pair, resolve external symbols and verify every library precondition including sizes and non-overlap. | Review adopted headers, library behavior, generated helpers and linked callers including other models. |
| Target | Verify the exact C implementation, ABI, object size limits, binary32 semantics and compiler configuration in the integration review below. | Host results do not cover target-specific branches or floating-point modes. |
| Manual and process | Record applicability, reviewer, enforcement limits, project evidence and controlled deviations. | A document hash establishes identity only. Review its truth, adequacy and authority independently. |

[Source arguments](misra_generator.py) link partial analyses to actual
constructs, checks and remaining gaps. Every active guideline starts open.
Other rows have no supplied argument. The [ledger](misra_assessment.py)
separates reviewed records, partial evidence and unknowns. It binds a source
inventory, not a complete build closure. Record the exact commit, dependencies,
compiler, configuration and caller separately. Reassess any changed input.
The same obligations can be reused for another native C backend only after
mapping and reviewing its substitutions, templates and runtime.

## Replay the generator assessment privately

Use the authorized project's independently reviewed ID-to-class mapping for
the exact edition. Keep private inputs, reviews and generated records out
of Git and CI artifacts. No standard text is required by the scripts.
Use a fresh ledger path. The inventory uses flat JSON keys such as
`Rule 9.1` and `Dir 1.1`. Compute its SHA-256 over sorted compact UTF-8 JSON.
The script also checks an independent pin, classes, counts and duplicate keys.

```sh
python3 -B -m unittest discover -s infra/verification -p test_misra_assessment.py
assess() {
  python3 -B infra/verification/misra_assessment.py "$1" \
    --edition 'MISRA C:2025' --inventory "$inventory" \
    --inventory-sha256 "$inventory_sha256" --ledger "$ledger"
}
assess build
assess check
```

Expect 222 open current guidelines without project evidence. One disapplied
and five withdrawn IDs stay separate. Build records the scope digest.
For a subsequent review, use a new ledger and add `--records "$records"` to
both commands. Supply a scope-bound row per reviewed ID, following
`REVIEW_KEYS` and [the synthetic controls](test_misra_assessment.py).
Include domain, construct, applicability and rationale, preservation
argument, guards, negative tests, residual gaps, reviewer and private
evidence references. Cover every listed generator construct. For each
`generator_basis.gaps` entry, map its full text in `basis_dispositions` to
a distinct supporting manual evidence locator for the same ID. Use an empty
object when there is no basis gap. Reviewers must check that each note
resolves the whole obligation, including every case in a compound gap.
A reasoned non-applicability disposition still needs
evidence. Record adverse results. Replay returns 1 for open work and 2 for
invalid or stale inputs. A zero exit means documentary replay only.
The script cannot establish a universal theorem or authorize a release.

## Functional C builds

```sh
cargo xtask verify generated-c
cargo test --locked -p xtask --bin xtask -- verify_cmd::misra
```

Public CI and `verify full` compile and host-link both built-in outputs and
check the shared runtime pair. The printed directory under
`target/verification/misra/` contains generated files and `preflight.json`
with compiler, input and C/H hashes. This is a C99 build inventory.
The link probe is not run. Use separate numerical and fault tests below.
The retired `verify misra` command fails to parse so an old assessment
pipeline cannot mistake build success for a compliance finding.

### Partial host evidence

Run `cargo test -p xtask verify_cmd::misra::tests` on Unix to replay the
negative controls. They exercise the installed compiler and linker using
small substitute products. The actual product checks run separately via
`verify generated-c`. For the exact C/H hashes in each report, these items remain
open for review even after a successful preflight.

| 2025 rule | Host evidence | Review still needed |
| --- | --- | --- |
| 8.6 (required) | Link rejects a duplicate definition across units and an unresolved call in the kernels. Compilation uses `-fno-common`. | Reconcile the final target link map with every exported symbol, including unused interfaces and adopted code. |
| 9.1 (mandatory) | The compiler rejects a direct read of an uninitialized local. | Check all control paths, initial state, reused workspace and rollback reads. Inspect the caller and any skipped initializers. |
| 17.3, 17.4 (mandatory) | A call without a declaration and a missing value-return path each fail compilation. | Review declarations under the target headers and every reachable helper exit, including fault exits. |
| 18.8 (required) | `-Wvla` rejects a local array with a runtime extent. | Check all target-specific branches and headers for variable-length arrays. |

### Integration review

1. Rebuild the delivered configuration. The gate generates the two built-in
   defaults. Custom templates, scheduling overrides, host wrappers and
   linked libraries need separate evidence against their exact bytes.
   Run `cargo test -p rumoca --features fmu-packaging --test suite_galec_fmu`.
   Check `galec_solve_digest_routing`, `galec_solve_c_faults`,
   `galec_solve_c_inline_fp` and `galec_equivalence` against the intended use.
2. Record compiler, linker, optimization, runtime and headers. Confirm
   exact-width integers, alignment, object representation, endianness,
   binary32 evaluation and target handling of rounding, subnormals, NaNs,
   infinity and exceptions. Disable contraction and unsafe math optimizations
   in **every** unit. Review actual math-library error handling and each
   `memcpy` extent, overlap and initialization assumption. Check 21.15
   against the pointer types used by bit-copy helpers and whole-object
   transfers between nested ABI arrays and flat workspace.
3. Review the caller's state lifetime and initialization before backup,
   buffer lengths, aliasing and exclusive access to each instance. Trace
   each initializer, tunable update, sampled call and status read. Inject
   faults and verify rollback where required. Confirm stack and workspace
   limits from the linked target build. Review 15.1 on fault exits and
   19.2 on scratch unions. These items remain open for review.

### Replay the derivative fixture

The [derivative comparison](../../docs/dev-guide/src/contributing/testing.md#compare-primal-and-derivative-outputs)
compiles **expanded** Modelica. After the smoke run, use the same compiler
binary and the retained expansion for a separate preflight. Adjust the
default binary path if the comparison used a custom build.

```sh
ad=target/verification/ad-smoke
compiler=${CARGO_TARGET_DIR:-target}/debug/rumoca
cargo xtask verify generated-c --rumoca-binary "$compiler" \
  --entry "$ad/rumoca/expanded/MatchedAD.mo" --model MatchedAD
```

Match `preflight.json` fields `rumoca_sha256`, `entry_sha256` and
`files_sha256.galec-production` to the compiler, expansion and complete
Production Code C/H set in the benchmark's `report.json` (`sha256` and
`results.rumoca.sources`, matching generated files by basename). Investigate
any mismatch before associating evidence. Retain the original model, its
expansion, Solve digest and both reports together. Numerical agreement and
NaN recovery do not exercise rollback or establish guideline compliance.

## Deviations and claims

There are **no accepted deviations** in this gate. Fix findings at the
generator or record an unresolved blocker. Any future exception needs a
reviewed machine-readable record tying the guideline, exact artifact hash,
location and construct to the applicable scope, rationale, risk assessment,
verification, approving reviewer and expiry or revalidation trigger.
Check that the project classification permits a deviation before considering
one. No general exception applies to generated code.

A project-level claim
requires a [MISRA Compliance:2020](https://www.misra.org.uk/app/uploads/2021/06/MISRA-Compliance-2020.pdf)
plan, guideline classification and enforcement records, review of coverage
gaps and adopted code, approved deviations and a compliance summary.
The workflow provides neither safety certification nor tool qualification.

### Checked forward coloring on the host

The optional library path in `rumoca::scheduled_coloring` takes a checked
scalar JVP. It derives the structural pattern from the source itself and
uses Solve's canonical column groups. The recovery table checks that a
color never owns two columns of one row. Grouping is admitted only for
short additive seed programs. With at most 24 instructions per program,
binary seeds, loads, addition and output stores, all intermediate sums are
nonnegative exact integers no greater than 2^24. Absent derivatives are
positive zero. There is no mutable input, clock, conditional, helper call
or exceptional arithmetic in this domain. The evaluator must implement
the given Solve program. An evaluation error discards the partial result.

Pin the target, arithmetic and implementation build in a profile digest.
Obtain the workload identity with `ForwardRecovery::problem`, measure
the available `candidate` runs including seed preparation, sweeps,
allocation and scatter, and supply inclusive resource evidence with the
corresponding trials. The caller remains responsible for measurement
integrity, allocator overhead and the accuracy of linked bounds. Save
the decision, trials and limits separately. Replay reconstructs the choice
and returns the executable forward plan for this source. A change in the
input evidence requires a new decision.

Run `cargo test --locked -p rumoca --lib scheduled_coloring -- --nocapture`
to compare the same checked scalar evaluator on individual and grouped
seeds. Timing is observational. The test uses synthetic resource limits,
with no target memory claim. The 32 by 64 pair-sum control has two colors.
The dense derivative benchmark needs three independent columns and has
no compression benefit. The generic schedule price comparison can also
represent independently admitted reverse sweeps and retained Jacobians.
The forward adapter does not issue those witnesses. Row coloring and use
of this recovery plan by the eFMI and FMI 3 emitters remain open.
