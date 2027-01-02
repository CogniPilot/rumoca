//! The template runtime gate's test groups.

use super::{TemplateRuntimeBackend, TemplateRuntimeTestGroup};

/// The `template-runtime-tests` sources live in one Cargo test target as normal
/// modules below `tests/suite_template_runtime/`, so repeated whole-compiler
/// links collapse into one. Libtest names carry each module prefix, which lets
/// the groups below select one member file at a time.
const TEMPLATE_RUNTIME_TEST: &str = "suite_template_runtime";

pub(super) const TEMPLATE_RUNTIME_GROUPS: &[TemplateRuntimeTestGroup] = &[
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Render,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["template_target_ci::"],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Render,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["codegen_example_regression::"],
    },
    // The projected template schema pin and the refresh-list tests read what
    // is rendered and need no external toolchain, so the render group runs them.
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Render,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &[
            "dae_template_context_",
            "event_pass_refresh_lists::",
            // The common Python metadata test reads both renderings as ASTs.
            "backend_template_runtime_regression::symbolic_metadata_names::",
            "explicit_rhs_targets_reject_implicit_algebraic_models",
        ],
    },
    // Renders the fmi3 C and rust-fixed-ode sources and reads their walk of the
    // issued pass-fixed list; it builds nothing, so it needs no toolchain.
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Render,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["mode_search_fixed_roots::"],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::C,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["c_ode_", "ode_targets_"],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Casadi,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["casadi_"],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Cuda,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["cuda_ode_"],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Fmi,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &[
            "cli_target_fmi::",
            "fmi_ls_dae_contract::",
            "fmi_ls_dae_execution::",
            "me_projection_device_initialization::",
            "packed_substitution::",
            "rank_update::",
            "unilateral_prefix::",
        ],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Fmi,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &[
            "backend_template_runtime_regression::fmi2_and_fmi3_",
            "explicit_rhs_targets_reject_implicit_algebraic_models",
            "fmi3_exact_runtime_",
        ],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Jax,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["jax_"],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Modelica,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["modelica_interchange_runtime::"],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Rust,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["rust_ode_", "rust_fixed_ode_"],
    },
    TemplateRuntimeTestGroup {
        backend: TemplateRuntimeBackend::Wasm,
        test: TEMPLATE_RUNTIME_TEST,
        filters: &["fmi_ls_wasm_"],
    },
];
