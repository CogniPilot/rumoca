//! Semantic DAE/Solve projection into checked GALEC Algorithm Code.
//!
//! This phase owns admissibility and lowering only. Checked export data and
//! constructor invariants live in `rumoca-ir-galec`; textual rendering and
//! packaging live beyond this phase.

mod admissibility;
mod diagnostic;
mod input;
mod lower;
mod mangle;

pub use admissibility::{AdmittedClock, AdmittedClockDomain, check_admissibility};
pub use diagnostic::GalecTargetError;
pub use input::{GalecInput, GalecOptions};
pub use lower::lower_to_algorithm_code;

use rumoca_ir_galec::package::{
    AlgorithmCodePackage, EmissionPolicy, ProductChoice, ScalarizePolicy,
};

/// Dense operations in a product graph. Addition and subtraction keep their
/// two-dimensional output shape and never acquire a contraction extent.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProductOperation {
    /// Output rows, contraction extent, output columns.
    Multiply {
        shape: [u32; 3],
        transpose_rhs: bool,
    },
    Add([u32; 2]),
    Subtract([u32; 2]),
}

/// Discovery data only. Lowering derives all facts again from the branded DAE.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProductSite {
    /// Function specialization and definition ordinal within this DAE.
    pub id: String,
    /// Earlier site in this helper for each operand, indexed in the complete
    /// graph. Parameters keep the dense call ABI across all invocations.
    pub inputs: [Option<usize>; 2],
    pub operation: ProductOperation,
    pub scalar: bool,
    pub tiled: bool,
}

struct ProductPlan<'a> {
    choices: &'a [ProductChoice],
    sites: Vec<ProductSite>,
    allow_tiles: bool,
}

fn product_error(detail: String) -> GalecTargetError {
    GalecTargetError::UnsupportedFeature {
        feature: "product-schedule".to_owned(),
        detail,
        span: None,
    }
}

/// Two projections of a single immutable DAE with identical naming options.
/// No caller can substitute a second model with a lookalike interface.
#[derive(Debug)]
pub struct AlgorithmCodeProjections {
    production: AlgorithmCodePackage,
    reference: AlgorithmCodePackage,
}

impl AlgorithmCodeProjections {
    /// Discover with an empty slice. Otherwise supply exactly one choice per
    /// returned site, in reachable helper traversal and definition order.
    /// Each specialization has one implementation across all its callers.
    /// A pointwise bridge occupies one site and takes only a portable choice.
    /// Global scalarization remains unsupported.
    /// The input tile flag controls eligibility. Every admitted graph uses
    /// compact storage, even when discovery admits only portable and scalar.
    pub fn lower_products(
        input: &GalecInput<'_>,
        options: &GalecOptions,
        choices: &[ProductChoice],
    ) -> Result<(Self, Vec<ProductSite>), Vec<GalecTargetError>> {
        let mut plan = ProductPlan {
            choices,
            sites: Vec::new(),
            allow_tiles: options.emission_policy.tile_contractions,
        };
        // Suppress automatic tiling throughout this projection. Site choices
        // apply only within fully admitted, straight-line helpers.
        let mut scoped = options.clone();
        scoped.emission_policy.tile_contractions = false;
        let production = lower::lower_projection(input, &scoped, Some(&mut plan))?;
        if !choices.is_empty() && plan.sites.is_empty() {
            return Err(vec![product_error(
                "no reachable straight-line product helper admits these choices".to_owned(),
            )]);
        }
        if !choices.is_empty() && choices.len() != plan.sites.len() {
            return Err(vec![product_error(format!(
                "expected {} product choices, received {}",
                plan.sites.len(),
                choices.len()
            ))]);
        }
        let mut disclosure = options.emission_policy;
        if !plan.sites.is_empty() {
            // Solve refinement issues the compact workspace with this flag.
            // Actual tile choices are recorded separately in definition order.
            disclosure.tile_contractions = true;
        }
        if choices.contains(&ProductChoice::Scalar) {
            disclosure.scalarize = ScalarizePolicy::CostModel;
        }
        let ordered = if choices.is_empty() {
            vec![ProductChoice::Portable; plan.sites.len()]
        } else {
            choices.to_vec()
        };
        let production = production
            .with_emission_policy(disclosure)
            .with_product_choices(ordered);
        let pair = Self::with_reference(input, options, production)?;
        Ok((pair, plan.sites))
    }

    pub fn lower(
        input: &GalecInput<'_>,
        options: &GalecOptions,
    ) -> Result<Self, Vec<GalecTargetError>> {
        let production = lower_to_algorithm_code(input, options)?;
        Self::with_reference(input, options, production)
    }

    fn with_reference(
        input: &GalecInput<'_>,
        options: &GalecOptions,
        production: AlgorithmCodePackage,
    ) -> Result<Self, Vec<GalecTargetError>> {
        let reference = lower_to_algorithm_code(
            input,
            &GalecOptions {
                emission_policy: EmissionPolicy::reviewable(),
                ..options.clone()
            },
        )?;
        Ok(Self {
            production,
            reference,
        })
    }

    #[must_use]
    pub fn production(&self) -> &AlgorithmCodePackage {
        &self.production
    }

    #[must_use]
    pub fn reference(&self) -> &AlgorithmCodePackage {
        &self.reference
    }
    /// Both projections must describe the same ordered interface, including
    /// causality, protected storage, nominal values and clock selection.
    #[must_use]
    pub fn same_interface(&self) -> bool {
        let reference = self.reference.block();
        let emitted = self.production.block();
        reference.name == emitted.name
            && reference.interface == emitted.interface
            && reference.protected == emitted.protected
            && self.reference.variable_nominals() == self.production.variable_nominals()
            && self.reference.clock_variable_ordinal() == self.production.clock_variable_ordinal()
    }

    #[must_use]
    pub fn emitted(&self) -> &AlgorithmCodePackage {
        self.production()
    }
}
