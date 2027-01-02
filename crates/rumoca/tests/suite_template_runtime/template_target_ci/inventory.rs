//! The reviewed template paths and their names in the shared namespace.

// Each support partial has exactly one shared name. Pin its path and
// alias together so the render sweep and namespace check review the same files.
const SUPPORT_PARTIALS: &[(&str, &str)] = &[
    (
        "base-modelica/enumerations.jinja",
        "modelica-flat-enumerations.jinja",
    ),
    (
        "base-modelica/equations.jinja",
        "modelica-flat-equations.jinja",
    ),
    (
        "base-modelica/functions.jinja",
        "modelica-flat-functions.jinja",
    ),
    (
        "base-modelica/variables.jinja",
        "modelica-flat-variables.jinja",
    ),
    (
        "c-ode/library_functions.c.jinja",
        "c-library-functions.jinja",
    ),
    (
        "cuda-ode/cooperative_factor.cu.jinja",
        "cuda-cooperative-factor.cu.jinja",
    ),
    (
        "cuda-ode/device_support.cu.jinja",
        "cuda-device-support.cu.jinja",
    ),
    (
        "cuda-ode/map_dispatch.json.jinja",
        "cuda-map-dispatch.json.jinja",
    ),
    ("embedded-c-galec/solve_c.jinja", "galec-solve-c.jinja"),
    ("embedded-c-galec/symbols.jinja", "galec-c-symbols.jinja"),
    ("fmi3/dae_mode.jinja", "fmi-dae-mode.jinja"),
    ("fmi3/loop_program.c.jinja", "fmi-loop-program.c.jinja"),
    ("fmi3/matrix_product.jinja", "fmi-matrix-product.jinja"),
    ("fmi3/me_projection.jinja", "fmi-me-projection.jinja"),
    (
        "fmi3/ordered_arithmetic.c.jinja",
        "fmi-ordered-arithmetic.c.jinja",
    ),
    (
        "fmi3/owner_definition.c.jinja",
        "fmi-owner-definition.c.jinja",
    ),
    (
        "fmi3/packed_symmetric_product.c.jinja",
        "fmi-packed-symmetric-product.c.jinja",
    ),
    ("fmi3/panel_cholesky.c.jinja", "fmi-panel-cholesky.c.jinja"),
    ("fmi3/rank_update.c.jinja", "fmi-rank-update.c.jinja"),
    ("fmi3/scalar_events.jinja", "fmi-scalar-events.jinja"),
    ("fmi3/scalar_kernel.jinja", "fmi-c-kernel.jinja"),
    (
        "fmi3/state_serialization.jinja",
        "fmi-state-serialization.jinja",
    ),
    ("fmi3/step_math.jinja", "fmi-step-math.jinja"),
    ("fmi3/total_tangent.jinja", "fmi-total-tangent.jinja"),
    ("fmi3/typed_arithmetic.jinja", "fmi-typed-arithmetic.jinja"),
    ("fmi3/typed_functions.jinja", "fmi-typed-functions.jinja"),
    ("fmi3/typed_tensors.jinja", "fmi-typed-tensors.jinja"),
    (
        "fmi3/unilateral_prefix.c.jinja",
        "fmi-unilateral-prefix.c.jinja",
    ),
    ("rust-fixed-ode/bracket.rs", "rust-fixed-ode-bracket.jinja"),
    ("rust-fixed-ode/events.rs", "rust-fixed-ode-events.jinja"),
    (
        "rust-fixed-ode/location_kernels.rs.jinja",
        "rust-fixed-ode-location-kernels.jinja",
    ),
    (
        "rust-ode/library_functions.rs.jinja",
        "rust-library-functions.jinja",
    ),
    ("rust-ode/typed_owners.rs.jinja", "rust-typed-owners.jinja"),
    (
        "wgsl-ode/typed_functions.jinja",
        "wgsl-typed-functions.jinja",
    ),
];

const SHARED_ARTIFACTS: &[(&str, &str)] = &[
    ("cuda-ode/model_ode.cu.jinja", "cuda-model-ode.cu.jinja"),
    (
        "embedded-c-galec/clang_format.jinja",
        "galec-clang-format.jinja",
    ),
    ("embedded-c-galec/kernels.c.jinja", "galec-kernels.c.jinja"),
    ("embedded-c-galec/kernels.h.jinja", "galec-kernels.h.jinja"),
    ("embedded-c-galec/model.c.jinja", "galec-model.c.jinja"),
    ("embedded-c-galec/model.h.jinja", "galec-model.h.jinja"),
    (
        "fmi-ls-wasm/manifest.xml.jinja",
        "fmi-ls-wasm-manifest.xml.jinja",
    ),
    ("fmi3/model.c.jinja", "fmi3-model.c.jinja"),
    ("fmi3/model.h.jinja", "fmi3-model.h.jinja"),
    (
        "fmi3/modelDescription.xml.jinja",
        "fmi3-modelDescription.xml.jinja",
    ),
    ("fmi3/rmc_assign.c.jinja", "fmi3-rmc_assign.c.jinja"),
    ("fmi3/rmc_functions.c.jinja", "fmi3-rmc_functions.c.jinja"),
    ("fmi3/rmc_isolators.c.jinja", "fmi3-rmc_isolators.c.jinja"),
    ("fmi3/rmc_jacobian.c.jinja", "fmi3-rmc_jacobian.c.jinja"),
    ("fmi3/rmc_rows.c.jinja", "fmi3-rmc_rows.c.jinja"),
    (
        "fmi3/terminalsAndIcons.xml.jinja",
        "fmi3-terminalsAndIcons.xml.jinja",
    ),
    ("galec/manifest.xml.jinja", "algorithm-code-manifest.jinja"),
    ("galec/model.alg.jinja", "algorithm-code-source.jinja"),
];

pub(super) fn support_paths() -> Vec<&'static str> {
    SUPPORT_PARTIALS.iter().map(|&(path, _)| path).collect()
}

pub(super) fn shared_names() -> Vec<(&'static str, &'static str)> {
    let mut names = SHARED_ARTIFACTS
        .iter()
        .chain(SUPPORT_PARTIALS)
        .map(|&(path, name)| (name, path))
        .collect::<Vec<_>>();
    names.sort_unstable();
    names
}
