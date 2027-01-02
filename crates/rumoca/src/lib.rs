//! # Rumoca Modelica Compiler
//!
//! Rumoca is a Modelica compiler written in Rust that compiles Modelica models
//! into Differential Algebraic Equation (DAE) representations.
//!
//! ## Features
//!
//! - **Parsing**: Parses Modelica files into an abstract syntax tree (AST)
//! - **Type Checking**: Resolves names and checks types
//! - **Instantiation**: Creates instances with modifications applied
//! - **Flattening**: Flattens the instance tree to a flat equation system
//! - **DAE Creation**: Converts to DAE representation (MLS Appendix B)
//! - **Template Rendering**: Renders DAE using Jinja2 templates
//!
//! ## Usage
//!
//! ```ignore
//! use rumoca::Compiler;
//!
//! let result = Compiler::new()
//!     .model("MyModel")
//!     .compile_file("model.mo")?;
//!
//! // Export DAE IR to JSON
//! let json = result.to_ir_json(rumoca::TemplateIr::Dae)?;
//! ```

#![cfg_attr(coverage_nightly, feature(coverage_attribute))]

mod compiler;
mod error;
#[cfg(all(not(target_arch = "wasm32"), feature = "native-fmi-ls-build"))]
pub mod native_fmi_ls;
pub mod scheduled_coloring;

// The CLI surface — argument parsing/dispatch (`cli`) plus the per-command
// implementations below — depends on the scheduled simulation feature
// (transports, signal-hook, anyhow, `rumoca_sim::scheduled_sim`). Library consumers of
// this crate (the Python binding, wasm builds) need only the batch compile
// surface re-exported below, and must build without those native-only deps, so
// the whole CLI is gated on `scheduled-sim`. The `rumoca` binary enables it
// through its package-level `default`, so it always sees the CLI.
#[cfg(feature = "scheduled-sim")]
pub mod cli;

// CLI subcommand implementations. Declared here (rather than in `main.rs`) so
// both the binary and the reusable `cli` module can reach them; `cli` owns the
// argument types and dispatch, these own the per-command work.
#[cfg(feature = "scheduled-sim")]
pub(crate) mod cache_cmd;
#[cfg(any(feature = "scheduled-sim", feature = "fmu-packaging"))]
use rumoca_compile::compile_products;
#[cfg(all(not(target_arch = "wasm32"), feature = "component-build"))]
mod component_delivery;
#[cfg(all(feature = "scheduled-sim", not(target_arch = "wasm32")))]
mod expansion_report;
#[cfg(feature = "scheduled-sim")]
pub(crate) mod fmt_cli;
#[cfg(feature = "scheduled-sim")]
pub(crate) mod main_helpers;
pub(crate) mod packaging;
#[cfg(feature = "scheduled-sim")]
pub(crate) mod sim_bench;
#[cfg(feature = "scheduled-sim")]
pub(crate) mod sim_inspect;
#[cfg(feature = "scheduled-sim")]
pub(crate) mod sim_trajectory;
#[cfg(feature = "scheduled-sim")]
pub(crate) mod standard_modelica;
pub(crate) mod target_manifest;
#[cfg(feature = "scheduled-sim")]
pub(crate) mod targets_cmd;

pub use compiler::scene::{SceneContract, SceneManifest, SceneParticipant};
pub use compiler::{CompilationResult, Compiler, TemplateIr};
pub use error::CompilerError;
// In-memory twin of `compile --target`; public so template-target CI renders
// through the exact CLI path (capability gates + name-dispatched renderers).
pub use target_manifest::render_target_files;
// The generic declarative checksum/packaging build step (contract §4). Exposed
// like `render_target_files` so CI can drive the exact build step the CLI uses
// for the `galec`/`galec-production` eFMU targets (contract §9 WI-5).
pub use packaging::{
    ArtifactRenderContext, ArtifactSession, render_web, render_web_files, sha1_hex, topo_sort,
};
#[cfg(feature = "fmu-packaging")]
pub use packaging::{
    PackageSpec, PreparedTargetPackage, PublishedPackage, ZipPackage, render_and_package,
};
#[cfg(feature = "fmu-packaging")]
pub use target_manifest::{
    compile_packaged_target, prepare_packaged_target, publish_wasm_component,
};
