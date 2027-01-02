//! Language Server Protocol implementation for Modelica.
//!
//! This crate provides LSP support for Modelica files, including:
//! - Real-time diagnostics (syntax errors, lint warnings)
//! - Document symbols (file outline)
//! - Semantic tokens (rich syntax highlighting)
//! - Code completion (scope-aware with dot-completion)
//! - Hover information (keywords, components, classes, builtins)
//! - Go-to-definition (local + cross-file via DefId)
//! - Find references (occurrence-based)
//! - Rename (all occurrences + end-name)
//! - Workspace symbols (fuzzy search)
//! - Signature help (function parameter hints)
//! - Folding ranges (classes, sections, comments)
//! - Document formatting (via rumoca-tool-fmt)
//! - Code lens (balance status for models)
//! - Code actions (quick fixes from diagnostics)
//!
//! # Architecture
//!
//! The handler code uses `lsp_types` directly and compiles to WASM.
//! The `tower-lsp` server is behind the `server` feature flag (native only).

pub mod completion_metrics;
pub mod handlers;
pub mod helpers;
mod text_position;
mod traversal_adapter;

#[cfg(feature = "server")]
mod server;

#[cfg(feature = "server")]
pub use server::{
    LspTimingPaths, ModelicaLanguageServer, run_server, run_server_with_timing_paths,
};

// Re-export key handler functions
pub use handlers::{
    compute_diagnostics, get_semantic_token_legend, handle_code_actions, handle_code_lens,
    handle_completion, handle_document_symbols, handle_folding_ranges, handle_formatting,
    handle_goto_definition, handle_hover, handle_semantic_tokens, handle_signature_help,
    handle_workspace_symbols, partial_format_options_from_client,
};

/// Refine a checked GALEC package into the Solve algorithm block an
/// `algorithm-block` target prints its C from (#483). The browser bindings
/// reach the Solve phase only through this tool crate.
///
/// # Errors
/// The refinement's refusal, rendered with its code.
pub fn refine_algorithm_block(
    package: &rumoca_ir_galec::package::AlgorithmCodePackage,
    profile: rumoca_ir_solve::SolveArithmeticProfile,
) -> Result<rumoca_phase_solve::RefinedAlgorithmBlock, String> {
    rumoca_phase_solve::lower_algorithm_block(package, profile).map_err(|error| error.to_string())
}

/// Issue a renderable package without separating the Solve block from its source.
pub fn refine_algorithm_package(
    package: &rumoca_ir_galec::package::AlgorithmCodePackage,
    profile: rumoca_ir_solve::SolveArithmeticProfile,
) -> Result<rumoca_phase_solve::AlgorithmBlockRefinement<'_>, String> {
    rumoca_phase_solve::AlgorithmBlockRefinement::issue(package, profile)
        .map_err(|error| error.to_string())
}
