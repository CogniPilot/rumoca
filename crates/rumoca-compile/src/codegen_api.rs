use rumoca_ir_ast as ast;
use rumoca_ir_dae as dae;
use rumoca_ir_flat as flat;
use serde_json::Value;

pub use rumoca_phase_codegen::CodegenError;

pub fn dae_to_template_json(dae_model: &dae::Dae) -> Result<Value, CodegenError> {
    rumoca_phase_codegen::dae_template_json(dae_model)
}

pub fn render_dae_template(dae_model: &dae::Dae, template: &str) -> Result<String, CodegenError> {
    rumoca_phase_codegen::render_template(dae_model, template)
}

pub fn render_dae_template_with_name(
    dae_model: &dae::Dae,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    rumoca_phase_codegen::render_template_with_name(dae_model, template, model_name)
}

pub fn render_flat_template_with_name(
    flat_model: &flat::Model,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    rumoca_phase_codegen::render_flat_template_with_name(flat_model, template, model_name)
}

pub fn render_ast_template_with_name(
    ast_tree: &ast::ClassTree,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    rumoca_phase_codegen::render_ast_template_with_name(ast_tree, template, model_name)
}

pub use rumoca_phase_codegen::{
    AlgorithmCodeTemplateRenderer, NativeFmiTemplateRenderer, SolveTemplateRenderer,
    render_algorithm_code_template_with_artifact, render_library_functions,
    render_solve_template_with_name, render_wgsl_value_function,
};

/// Built-in target metadata, re-exported from the codegen crate.
pub mod templates {
    pub use rumoca_phase_codegen::templates::{
        BUILTIN_TARGETS, BuiltinTarget, BuiltinTargetTemplate, builtin_target, builtin_targets,
        builtin_template_source,
    };
}
