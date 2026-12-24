//! Projection of the checked Solve IR root register layout.
use rumoca_ir_solve::{LinearOp, Reg, RootRegisterLayout, RootRegisterTarget};

/// Largest component, in cells, requested as local homes: one dense 6x6.
const VALUE_LOCAL_EXTENT: usize = 36;

pub(super) fn exact_refresh_target() -> RootRegisterTarget {
    // Leave room for the exact entry's fixed loop and scratch locals.
    const RESERVED_LOCALS: u32 = 16;
    RootRegisterTarget::value_locals(
        crate::typed_call::cost::ENGINE_LOCAL_LIMIT - RESERVED_LOCALS,
        VALUE_LOCAL_EXTENT,
    )
}

pub(super) fn default_target() -> RootRegisterTarget {
    if cfg!(feature = "diagnostic-root-scalar-locals") {
        exact_refresh_target()
    } else {
        RootRegisterTarget::memory_only()
    }
}

#[derive(Debug)]
pub(in crate::emit) struct RegisterLayout(RootRegisterLayout);

impl RegisterLayout {
    #[cfg(test)]
    pub(in crate::emit) fn derive(program: &[LinearOp]) -> Result<Self, String> {
        Self::for_target(program, default_target())
    }

    pub(super) fn for_target(
        program: &[LinearOp],
        target: RootRegisterTarget,
    ) -> Result<Self, String> {
        // Extra value-local capacity is optional. The ordinary issued memory
        // placement remains available when a root exceeds the local budget.
        RootRegisterLayout::for_target(program, target)
            .or_else(|_| RootRegisterLayout::derive(program))
            .map(Self)
    }

    pub(in crate::emit) fn extent(&self) -> usize {
        self.0.extent()
    }
    pub(in crate::emit) fn virtual_extent(&self) -> usize {
        self.0.virtual_extent()
    }
    pub(in crate::emit) fn physical(&self, register: Reg) -> Result<Reg, String> {
        self.0.physical(register)
    }
    pub(in crate::emit) fn scalar_local_count(&self) -> u32 {
        self.0.scalar_local_count()
    }
    pub(in crate::emit) fn scalar_local_slot(&self, register: Reg) -> Option<u32> {
        self.0.scalar_local_slot(register)
    }
}

#[cfg(test)]
mod tests;

#[cfg(test)]
mod local_projection_tests;
