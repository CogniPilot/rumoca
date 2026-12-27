use super::LinearOp;

impl crate::ScalarProgramBlock {
    /// All programs may share a successful evaluation at identical inputs.
    /// A warning, observation or random draw requires another evaluation.
    #[must_use]
    pub fn success_can_be_reused(&self) -> bool {
        self.programs()
            .iter()
            .all(|program| success_can_be_reused(program))
    }
}

impl LinearOp {
    /// Whether this is a function conditional whose regions belong to an
    /// owner shared with other programs. A program holding one has no entry
    /// of its own in a block compiled for selected-program calls.
    #[must_use]
    pub fn shares_conditional_owner(&self) -> bool {
        matches!(self, Self::FunctionConditional { program, .. } if program.owner.is_some())
    }
}

pub(crate) fn program_is_repeatable(program: &[LinearOp]) -> bool {
    // Inspect executed operations, including discarded values. Output-only
    // dependence cannot certify that an unused random draw has no effect.
    repeatable(program, false)
}

/// A successful earlier execution at identical inputs may stand for this
/// computation only when repeating it could not report another warning.
pub(crate) fn success_can_be_reused(program: &[LinearOp]) -> bool {
    repeatable(program, true)
}

fn repeatable(program: &[LinearOp], silent: bool) -> bool {
    program.iter().all(|op| operation_is_repeatable(op, silent))
}

fn operation_is_repeatable(op: &LinearOp, silent: bool) -> bool {
    match op {
        LinearOp::ImpureRandomInit { .. }
        | LinearOp::ImpureRandom { .. }
        | LinearOp::PureCallObservation { .. }
        | LinearOp::ImpureRandomInteger { .. } => false,
        LinearOp::FunctionFold { program, .. }
        | LinearOp::GuardedFunctionFold { program, .. }
        | LinearOp::StoreOutputFunctionFold { program, .. } => {
            program.regions().all(|region| repeatable(region, silent))
        }
        LinearOp::FunctionConditional { program, .. } => {
            program
                .arms
                .iter()
                .all(|arm| repeatable(&arm.condition, silent) && repeatable(&arm.result, silent))
                && repeatable(&program.fallback, silent)
        }
        LinearOp::PureCall { site, .. } => !silent || silent_outputs(site.outputs()),
        LinearOp::PureCallDirectional { site, .. } => !silent || silent_outputs(site.outputs()),
        LinearOp::Const { .. }
        | LinearOp::LoadTime { .. }
        | LinearOp::LoadY { .. }
        | LinearOp::LoadP { .. }
        | LinearOp::LoadIndexedP { .. }
        | LinearOp::LoadIndexedRegister { .. }
        | LinearOp::LoadIndexedFoldCarried { .. }
        | LinearOp::LoadIndexedFoldCapture { .. }
        | LinearOp::LoadSeed { .. }
        | LinearOp::LoadIndexedSeed { .. }
        | LinearOp::LoadFoldCarried { .. }
        | LinearOp::LoadFoldIndex { .. }
        | LinearOp::LoadFoldCapture { .. }
        | LinearOp::LoadFunctionConditionalCapture { .. }
        | LinearOp::LoadFunctionConditionalCaptureRange { .. }
        | LinearOp::Move { .. }
        | LinearOp::LinearSolveComponent { .. }
        | LinearOp::DotProduct { .. }
        | LinearOp::MatrixMultiply { .. }
        | LinearOp::TensorBinary { .. }
        | LinearOp::TensorIntegerPower { .. }
        | LinearOp::TensorCross { .. }
        | LinearOp::TensorTranspose { .. }
        | LinearOp::TensorConcatenate { .. }
        | LinearOp::TensorUpdate { .. }
        | LinearOp::TensorFill { .. }
        | LinearOp::TensorIdentity { .. }
        | LinearOp::TensorLoad { .. }
        | LinearOp::TableBounds { .. }
        | LinearOp::TableLookup { .. }
        | LinearOp::TableLookupSlope { .. }
        | LinearOp::TableNextEvent { .. }
        | LinearOp::RandomInitialState { .. }
        | LinearOp::RandomResult { .. }
        | LinearOp::RandomState { .. }
        | LinearOp::Unary { .. }
        | LinearOp::Binary { .. }
        | LinearOp::Compare { .. }
        | LinearOp::Select { .. }
        | LinearOp::StoreOutputFoldTensorUpdate { .. }
        | LinearOp::StoreOutputRange { .. }
        | LinearOp::StoreOutput { .. } => true,
    }
}

fn silent_outputs(outputs: &[crate::SolvePureCallOutput]) -> bool {
    outputs
        .iter()
        .all(|output| output.assertion_level() != Some(crate::SolveAssertionLevel::Warning))
}
