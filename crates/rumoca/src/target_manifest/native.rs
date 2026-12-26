//! Compile the checked Solve component directly and retain its original metadata.
use super::{CompilationResult, TargetManifest};
use crate::packaging::ArtifactSession;
use anyhow::{Context, Result};
use rumoca_ir_solve::fmi::{FmiComponent, FmiNativeDeploymentView};
use rumoca_phase_codegen::NativeFmiTemplateRenderer;

pub(super) fn declared(manifest: &TargetManifest) -> bool {
    manifest.package.as_ref().is_some_and(|package| {
        package
            .inputs
            .iter()
            .any(|input| input.build.get("kind").map(String::as_str) == Some("direct-native-wasm"))
    })
}

pub(super) struct NativeTarget {
    pub(super) renderer: NativeFmiTemplateRenderer,
    pub(super) artifact: ArtifactSession,
    #[cfg(all(not(target_arch = "wasm32"), feature = "component-build"))]
    program: Program,
}

#[cfg(all(not(target_arch = "wasm32"), feature = "component-build"))]
struct Program {
    deployment: rumoca_ir_solve::fmi::FmiDeploymentView,
    inputs: rumoca_ir_solve::RetainedNativePreparation,
    access: FmiNativeDeploymentView,
}

impl NativeTarget {
    pub(super) fn resolve(
        component: FmiComponent,
        result: &CompilationResult,
        manifest: &TargetManifest,
    ) -> Result<Self> {
        let requested = manifest
            .fmi_deployment
            .clone()
            .context("missing Wasm deployment")?;
        let deployment = component.into_codegen_view().try_deployment(requested)?;
        let root = deployment.runtime_view().retain_assertion_root();
        let inputs = root.native_preparation()?;
        let access = FmiNativeDeploymentView::from_preparation(&inputs)?
            .with_terminal_declarations(&result.flat.terminal_declarations)?;
        Ok(Self {
            renderer: NativeFmiTemplateRenderer::new(access.clone())?,
            artifact: ArtifactSession::new(&manifest.files)?,
            #[cfg(all(not(target_arch = "wasm32"), feature = "component-build"))]
            program: Program {
                deployment,
                inputs,
                access,
            },
        })
    }

    #[cfg(all(not(target_arch = "wasm32"), feature = "component-build"))]
    pub(super) fn publish(
        self,
        package: crate::packaging::PreparedTargetPackage,
        output: &std::path::Path,
    ) -> Result<crate::packaging::PublishedPackage> {
        let Program {
            deployment,
            inputs,
            access,
        } = self.program;
        let code = rumoca_exec_wasm::compile_retained_native_preparation_wasm(inputs)?;
        let library = rumoca_exec_wasm::NativeModelLibrary::from_preparation(code, deployment)?;
        let model = rumoca_sim::PreparedNativeFmiLsModel::from_library(library)?;
        let core = crate::component_delivery::fixed_guest()?;
        crate::native_fmi_ls::NativeFmiLsPackage::link(model, core, access, package)?
            .publish_products(output)
    }
}
