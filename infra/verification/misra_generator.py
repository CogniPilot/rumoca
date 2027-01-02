# SPDX-License-Identifier: Apache-2.0
"""Source pointers and partial arguments for the built-in GALEC C generator.

A source anchor identifies something to inspect. It neither executes a test
nor establishes that a proof is valid for all possible substitutions.
"""

CODEGEN = "crates/rumoca-phase-codegen/src/"
TEMPLATES = CODEGEN + "templates/embedded-c-galec/"
MODEL = TEMPLATES + "model.c.jinja"
HEADER = TEMPLATES + "model.h.jinja"
KERNEL = TEMPLATES + "kernels.c.jinja"
SOLVE = "crates/rumoca-ir-solve/src/typed_program/"
LOWER = "crates/rumoca-phase-solve/src/lower/algorithm_block/"
CLI_TEST = "crates/rumoca/tests/suite_galec_fmu/cli_target_embedded_c_galec.rs"

DOMAIN = {
    "quantifier": "Every admitted checked GALEC package and matching Solve refinement, "
    "over all typed substitutions in the two built-in default C profiles.",
    "targets": ["embedded-c-galec", "galec-production"],
    "constructs": [
        "lifecycle and helpers",
        "ABI and scratch headers",
        "shared array kernels",
    ],
    "assumptions_to_verify": [
        "C99, exact-width integer types, representable object sizes and alignments.",
        (
            "Binary32 nearest-even with gradual underflow, signed zero, NaNs and infinities, "
            "FLT_EVAL_METHOD 0, no unsafe math transformations or contraction."
        ),
        (
            "Valid zero-initialized instance, exclusive access, complete input and parameter "
            "initialization, lifecycle order and status checks per model.h."
        ),
        (
            "Valid lengths, initialization and aliasing per kernel API. One shared runtime "
            "definition per linked image. Verify headers, linker, compiler and library behavior."
        ),
    ],
    "excluded": [
        "custom targets and policies",
        "experimental scheduling",
        "FMI3",
        "Rust compiler implementation as a C product",
        "application integration",
    ],
}


def partial(
    obligations, constructs, domain, argument, guard, negative_test, gap, *references
):
    return {
        "obligations": obligations,
        "constructs": constructs,
        "domain": domain,
        "applicability": "applicable",
        "rationale": "Generated constructs include " + ", ".join(constructs) + ".",
        "argument": argument,
        "guard": guard,
        "negative_test": negative_test,
        "gaps": [gap],
        "source_refs": list(references),
    }


# The domain of each argument is deliberately narrower than DOMAIN.
# Keep the unresolved extension to the whole generator visible on every row.
PARTIAL = {
    "Rule 8.6": partial(
        ["whole-program", "template-local"],
        ["kernel definitions", "lifecycle entry points"],
        "Single block plus one copy of the shared kernel pair.",
        "Six explicit method expansions each supply one lifecycle body. External array helpers live "
        "in the common source, while fixed-size header helpers have internal linkage. "
        "Linking two independent copies of the source defeats this argument.",
        "The runtime checks the paired version macro. It cannot count linked definitions.",
        None,
        "Check symbol collisions across models, version collisions and missing or duplicate "
        "definitions in the final link. No generator-wide negative link control established.",
        (MODEL, "macro method("),
        (KERNEL, "#if RUMOCA_GALEC_KERNELS_VERSION"),
        (TEMPLATES + "kernels.h.jinja", "static inline void rumoca_galec_copy_real_"),
        (CLI_TEST, "fn emitted_c_compiles_links_and_reproduces_the_discrete_dynamics("),
    ),
    "Rule 9.1": partial(
        ["typed-substitution", "whole-program"],
        ["local reads", "function outputs", "frame reuse"],
        "Guarded assignments and reads admitted by algorithm-block lowering.",
        "A definition under a conjunction can justify a read on a path implying the "
        "conjunction. Writes to a guard operand invalidate the old fact. A fallback "
        "zero in C must never justify accepting an undefined source read.",
        "require_defined_reads and require_defined_function check incoming definitions.",
        "a_read_of_a_possibly_unassigned_local_is_refused",
        "Prove preservation through pooling, nested calls, skipped writes and fault exits. "
        "Check caller initialization before the first rollback.",
        (LOWER + "definedness.rs", "fn require_defined_reads("),
        (LOWER + "definedness.rs", "fn require_defined_function("),
        (
            LOWER + "tests/refusals.rs",
            "fn a_read_of_a_possibly_unassigned_local_is_refused(",
        ),
        (
            SOLVE + "program/tests/frame_pools.rs",
            "fn a_captured_array_stays_live_through_the_regions_that_read_it(",
        ),
    ),
    "Rule 17.2": partial(
        ["whole-program", "typed-substitution"],
        ["direct calls", "function owners"],
        "Resolved GALEC user calls lowered to pure-call owners.",
        "In callee-first order each admitted edge descends in position. A back edge "
        "encounters an open visit, so this ordering cannot encode a user-call cycle. "
        "General Solve recursion support alone would not imply this property.",
        "GALEC reports cycles and the algorithm-block visit rejects recursive calls.",
        "recursive_call_cycles_rejected",
        "Check that every emitted edge follows this order and that library and host "
        "callbacks introduce no cycles or instance re-entry.",
        ("crates/rumoca-ir-galec/src/validate/termination.rs", "fn report_cycles("),
        (LOWER + "functions.rs", "Some(Visit::Open) => return Err("),
        (
            "crates/rumoca-ir-galec/tests/integration/validate.rs",
            "fn recursive_call_cycles_rejected(",
        ),
    ),
    "Rule 17.3": partial(
        ["template-local", "typed-substitution"],
        ["helper calls", "C declarations"],
        "Calls between generated functions, kernel calls and standard library calls.",
        "Callee-first owner definitions place earlier helper signatures in scope at later "
        "call sites. The kernel unit includes its declaration header before the bodies.",
        "callee_first supplies ordering. No universal C declaration check established.",
        None,
        "Check symbol substitutions, headers and macro expansion across configurations. "
        "Add a negative control for a missing declaration.",
        (LOWER + "functions.rs", "fn callee_first"),
        (MODEL, "for owner in solve_block.functions.owners"),
        (KERNEL, '#include "rumoca_galec_kernels.h"'),
    ),
    "Rule 17.4": partial(
        ["template-local", "typed-substitution"],
        ["integer status returns", "dot products"],
        "Returning helper bodies, with and without a signal-carrying fault edge.",
        "A normal helper exit returns zero. Fault exits either return a failure code "
        "directly or pass through status publication first. The counted dot kernel "
        "returns its initialized accumulator even for an empty run.",
        "Template selects the common exit from the presence of fault sites and status slots.",
        None,
        "Enumerate all returning template branches and add a missing-return mutation.",
        (MODEL, "set fault = namespace(used=false, action=("),
        (MODEL, "return 1;"),
        (KERNEL, "return accumulator;"),
    ),
    "Rule 18.1": partial(
        ["typed-substitution", "runtime/standard-library", "target"],
        ["flat indexing", "kernel array parameters"],
        "Positive dimensions, zero-based flattened storage and a representable total extent.",
        "Starting at offset zero, appending a checked one-based coordinate i of extent d "
        "maps offset o to o*d+i-1. If o is below the prefix product then the result "
        "is below the extended product. Kernel traversal additionally requires a run "
        "of at least count elements within the same array.",
        "SolveValueType::tensor checks extents and count. The offset macro faults on "
        "an out-of-range coordinate before using it.",
        "a_later_bad_index_keeps_products_and_signals_then_recovers",
        "Verify size_t and byte bounds on the target, alias and lifetime preservation, "
        "every static or specialized indexing path and external run lengths.",
        (SOLVE + "types.rs", "CheckedExtents::new("),
        (MODEL, "macro offset("),
        (TEMPLATES + "solve_c.jinja", "macro matrix_fields("),
        (KERNEL, "element < count"),
        (
            CLI_TEST,
            "fn nested_state_arrays_cross_row_and_plane_boundaries_in_flat_storage(",
        ),
        (
            "crates/rumoca/tests/suite_galec_fmu/galec_tiled_product.rs",
            "fn a_later_bad_index_keeps_products_and_signals_then_recovers(",
        ),
    ),
    "Rule 18.8": partial(
        ["typed-substitution", "template-local"],
        ["frame declarations", "pool sizes"],
        "Array members derived from checked Solve extents.",
        "Tensor extents are positive integers with a checked element product. Frame "
        "array counts are issued as integers before rendering. Substituting each as "
        "a decimal literal introduces no runtime size expression.",
        "SolveValueType::tensor rejects zero and overflowing shapes. Frame extent "
        "uses at least one element for storage.",
        "wire_rejects_forged_tensor_scalar_count",
        "Verify every other declarator including helper locals and header variants. "
        "The wire mutation tests shape integrity only.",
        (SOLVE + "types.rs", "fn wire_rejects_forged_tensor_scalar_count("),
        (
            SOLVE + "program/print_layout/frame/members.rs",
            "value_type.scalar_count().max(1)",
        ),
        (TEMPLATES + "solve_c.jinja", "[{{ member.extent }}]"),
    ),
    "Rule 21.3": partial(
        ["runtime/standard-library", "template-local"],
        ["kernel loops", "block scratch"],
        "Direct library use in model bodies and the fixed kernel pair.",
        "The common kernels traverse supplied arrays. Model working buffers are "
        "addressed through the instance or automatic locals. These constructs need "
        "no calls to a library allocator.",
        "scope.allocation_obligation excludes direct allocator spellings in the shared "
        "kernel pair and lifecycle wrapper suffix under the listed assumptions.",
        "test_rejects_allocator_spellings_and_substitution_escapes",
        "Review all other substitutions, macro expansion, adopted headers and "
        "library behavior. The lexical check cannot exclude indirect allocation.",
        ("infra/verification/misra_allocation.py", "def allocation_obligation("),
        (
            "infra/verification/test_misra_assessment.py",
            "def test_rejects_allocator_spellings_and_substitution_escapes(",
        ),
        (KERNEL, "void rumoca_galec_copy_real("),
        (HEADER, "Scratch rumoca_galec_scratch"),
    ),
    "Dir 4.12": partial(
        ["whole-program", "runtime/standard-library", "manual/process"],
        ["instance ownership", "method scratch", "callee frames"],
        "Instance-owned execution storage across initialization and repeated calls.",
        "An issued frame layout determines the storage needed before a call. "
        "Methods use the instance workspace and the header overlays mutually "
        "exclusive frames. This argument presupposes exclusive access.",
        "workspace_layout issues method and function frame plans. The lexical check "
        "in scope.allocation_obligation covers only kernels and lifecycle wrappers.",
        "test_rejects_allocator_spellings_and_substitution_escapes",
        "Review remaining operations, indirect allocation, target libraries, "
        "postprocessing, caller provisioning and stack bounds independently.",
        ("infra/verification/misra_allocation.py", "def allocation_obligation("),
        (
            "infra/verification/test_misra_assessment.py",
            "def test_rejects_allocator_spellings_and_substitution_escapes(",
        ),
        (SOLVE + "algorithm_block/workspace.rs", "fn workspace_layout("),
        (HEADER, "Scratch rumoca_galec_scratch"),
        (MODEL, "scratch->level"),
    ),
    "Rule 1.3": partial(
        ["target", "runtime/standard-library"],
        ["binary32 expressions", "floating-point build flags"],
        "Selected host floating-point preconditions for real arithmetic.",
        "The binary32 precision and exponent guard and the evaluation-mode guard "
        "exclude several incompatible C implementations before translation completes.",
        "Preprocessor checks in both the model source and kernel header.",
        "generated_c_rejects_builds_that_discard_ieee_semantics",
        "Check every operation for C language hazards, implementation assumptions, "
        "library exceptions, subnormal behavior, contraction and target flags.",
        (MODEL, "FLT_EVAL_METHOD != 0"),
        (TEMPLATES + "kernels.h.jinja", "__FAST_MATH__"),
        (CLI_TEST, "fn generated_c_rejects_builds_that_discard_ieee_semantics("),
    ),
}
