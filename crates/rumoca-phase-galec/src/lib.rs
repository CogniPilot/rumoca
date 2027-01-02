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

use rumoca_ir_galec::package::{AlgorithmCodePackage, EmissionPolicy};

/// Two container projections with one immutable DAE, model name and option
/// set. Only the emission policy differs. Callers can borrow the projections,
/// but cannot assemble unrelated packages into a pair.
#[derive(Debug)]
pub struct AlgorithmCodeProjections {
    reference: AlgorithmCodePackage,
    emitted: AlgorithmCodePackage,
}

impl AlgorithmCodeProjections {
    pub fn lower(
        input: &GalecInput<'_>,
        options: &GalecOptions,
    ) -> Result<Self, Vec<GalecTargetError>> {
        let emitted = lower_to_algorithm_code(input, options)?;
        let reference = lower_to_algorithm_code(
            input,
            &GalecOptions {
                emission_policy: EmissionPolicy::reviewable(),
                ..options.clone()
            },
        )?;
        Ok(Self { reference, emitted })
    }
    /// Both projections must describe the same ordered interface, including
    /// causality, protected storage, nominal values and clock selection.
    pub fn same_interface(&self) -> bool {
        let reference = self.reference.block();
        let emitted = self.emitted.block();
        reference.name == emitted.name
            && reference.interface == emitted.interface
            && reference.protected == emitted.protected
            && self.reference.variable_nominals() == self.emitted.variable_nominals()
            && self.reference.clock_variable_ordinal() == self.emitted.clock_variable_ordinal()
    }

    pub fn reference(&self) -> &AlgorithmCodePackage {
        &self.reference
    }
    pub fn emitted(&self) -> &AlgorithmCodePackage {
        &self.emitted
    }
}
