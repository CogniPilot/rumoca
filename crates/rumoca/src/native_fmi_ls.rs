//! Closed source-correlated direct-native FMU construction and publication.

use anyhow::{Context, Result, bail};
use rumoca_compile::codegen::targets::TargetTemplateSource;
use rumoca_exec_wasm::FixedNativeGuestCore;
use rumoca_ir_solve::fmi::{FmiCarryPair, FmiNativeDeploymentView};
use rumoca_phase_codegen::NativeFmiTemplateRenderer;
use rumoca_sim::{LinkedNativeFmiLsComponent, PreparedNativeFmiLsModel};
use std::{collections::BTreeMap, path::Path};

use crate::packaging::{ArtifactSession, PreparedTargetPackage};

/// Same-source metadata, actual linked component and exact original package binding.
/// There is no arbitrary request, XML, bytes or publication-token constructor.
pub struct NativeFmiLsPackage {
    package: PreparedTargetPackage,
    component: LinkedNativeFmiLsComponent<ArtifactSession>,
    access: FmiNativeDeploymentView,
}

impl NativeFmiLsPackage {
    /// Derive every publication input internally from the consumed native source pair.
    /// The fixed core is built once by its existing source-owned builder, not here.
    ///
    /// `carried` declares the host contract that feeds an output to an input
    /// between evaluations (SPEC_0040 SOLVE-C101): the pairs are validated
    /// against the model's storage here and recorded in `modelDescription.xml`,
    /// so a host reads the pairing from the package.
    pub fn construct(
        model: PreparedNativeFmiLsModel,
        core: FixedNativeGuestCore,
        model_name: &str,
        carried: &[FmiCarryPair],
    ) -> Result<Self> {
        let inputs = model.library().inputs();
        let (access, _) = FmiNativeDeploymentView::from_preparation(inputs)?
            .declaring_carried(inputs.schedule(), carried)?;
        let package = prepare_metadata(&access, model_name)?;
        Self::link(model, core, access, package)
    }

    pub(crate) fn link(
        model: PreparedNativeFmiLsModel,
        core: FixedNativeGuestCore,
        access: FmiNativeDeploymentView,
        package: PreparedTargetPackage,
    ) -> Result<Self> {
        let request = package.build_request("component")?;
        let component = model.link_fixed_guest(core, &request)?;
        check_correlation(&package, &component, &access)?;
        Ok(Self {
            package,
            component,
            access,
        })
    }

    pub fn artifact(&self) -> &ArtifactSession {
        self.package.artifact()
    }
    pub fn component_bytes(&self) -> &[u8] {
        self.component.bytes()
    }
    pub fn model_description(&self) -> &[u8] {
        self.package
            .rendered_file(Path::new("modelDescription.xml"))
            .expect("the closed target requires its original XML")
    }

    /// Publish only this facade's original metadata and linked input, atomically.
    pub fn publish(self, output: &Path) -> Result<()> {
        self.publish_products(output).map(drop)
    }

    pub(crate) fn publish_products(
        self,
        output: &Path,
    ) -> Result<crate::packaging::PublishedPackage> {
        check_correlation(&self.package, &self.component, &self.access)?;
        let Self {
            package, component, ..
        } = self;
        package.publish(
            BTreeMap::from([("component".to_owned(), component.into_bytes())]),
            output,
        )
    }
}

fn check_correlation(
    package: &PreparedTargetPackage,
    component: &LinkedNativeFmiLsComponent<ArtifactSession>,
    access: &FmiNativeDeploymentView,
) -> Result<()> {
    if !package.accepts_build(component.binding()) {
        bail!("native component belongs to a different publication inventory");
    }
    let root = component.original_model().original().inputs().root();
    if !access.root().shares_root_owner(root)
        || !std::ptr::eq(access.root().metadata(), root.metadata())
    {
        bail!("native metadata belongs to a different emitted source");
    }
    Ok(())
}

fn prepare_metadata(access: &FmiNativeDeploymentView, name: &str) -> Result<PreparedTargetPackage> {
    let bundle = rumoca_compile::codegen::targets::TargetBundle::builtin("fmi-ls-wasm")
        .context("direct FMI-LS target")?;
    let manifest = bundle.parse_manifest()?;
    let artifact = ArtifactSession::new(&manifest.files)?;
    let renderer = NativeFmiTemplateRenderer::new(access.clone())?;
    crate::target_manifest::prepare_rendered_package(
        &bundle,
        &manifest,
        &artifact,
        |template, context| {
            let source = bundle
                .template_source(template)
                .unwrap_or(std::borrow::Cow::Borrowed(template));
            Ok(renderer.render_with_name_and_artifact(source.as_ref(), name, context)?)
        },
    )
}

#[cfg(test)]
mod tests;
