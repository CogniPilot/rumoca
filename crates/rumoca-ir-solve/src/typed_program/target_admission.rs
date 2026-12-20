//! Shared finite-domain capability admission before target planning or emission.

#[cfg(test)]
mod tests;

use super::{
    SolveAssertionMessage, SolveOperation, SolveProgramRegion, SolvePureCallTable, TypedProgram,
    conditional_regions,
};
use rumoca_core::Span;

/// Typed-function targets whose finite-domain operation support is checked here.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SolveFunctionTarget {
    CFmi,
    Wasm,
}

/// A finite-domain admission bound to this exact immutable typed program.
/// Other existing target obligations remain with their checked target owners.
#[derive(Debug)]
pub struct SolveAdmittedFunctionDomain<'a> {
    target: SolveFunctionTarget,
    program: &'a TypedProgram,
}

impl<'a> SolveAdmittedFunctionDomain<'a> {
    /// The exact program admitted for this target's finite-domain vocabulary.
    #[must_use]
    pub const fn program(&self) -> &'a TypedProgram {
        self.program
    }

    /// The target whose finite-domain operation capability was checked.
    #[must_use]
    pub const fn target(&self) -> SolveFunctionTarget {
        self.target
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct UnsupportedFiniteCheck {
    operation: usize,
    region_path: Vec<(usize, usize)>,
    provenance: Span,
    kind: UnsupportedKind,
}

/// The operation a function target cannot execute.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum UnsupportedKind {
    CheckFinite,
    RuntimeTensor,
    /// A call that hands assigned record-field states across (#686): these
    /// targets have no state calling convention, so the call is refused
    /// rather than run without its states.
    AssignedStateCall,
}

/// A source-bound unsupported operation, issued before a target can emit it.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
#[error("{target:?} target does not support {:?} at {location:?}", location.kind)]
pub struct SolveFunctionTargetRefusal {
    target: SolveFunctionTarget,
    location: UnsupportedFiniteCheck,
}

impl SolveFunctionTargetRefusal {
    #[must_use]
    pub const fn operation(&self) -> usize {
        self.location.operation
    }

    #[must_use]
    pub fn region_path(&self) -> &[(usize, usize)] {
        &self.location.region_path
    }

    #[must_use]
    pub const fn provenance(&self) -> Span {
        self.location.provenance
    }

    #[must_use]
    pub const fn opcode(&self) -> &'static str {
        match self.location.kind {
            UnsupportedKind::CheckFinite => "check_finite",
            UnsupportedKind::RuntimeTensor => "runtime_tensor",
            UnsupportedKind::AssignedStateCall => "call_assigned_states",
        }
    }

    #[must_use]
    pub const fn message(&self) -> &'static str {
        match (self.location.kind, self.target) {
            (UnsupportedKind::CheckFinite, SolveFunctionTarget::CFmi) => {
                "CheckFinite is not supported by the C FMI execution profile"
            }
            (UnsupportedKind::CheckFinite, SolveFunctionTarget::Wasm) => {
                "CheckFinite is not supported by the Wasm execution profile"
            }
            (UnsupportedKind::RuntimeTensor, SolveFunctionTarget::CFmi) => {
                "Runtime tensor shapes are not supported by the C FMI execution profile"
            }
            (UnsupportedKind::RuntimeTensor, SolveFunctionTarget::Wasm) => {
                "Runtime tensor shapes are not supported by the Wasm execution profile"
            }
            (UnsupportedKind::AssignedStateCall, SolveFunctionTarget::CFmi) => {
                "a record field checked where it is read (#686) is not supported by the C FMI \
                 execution profile"
            }
            (UnsupportedKind::AssignedStateCall, SolveFunctionTarget::Wasm) => {
                "a record field checked where it is read (#686) is not supported by the Wasm \
                 execution profile"
            }
        }
    }
}

impl SolveFunctionTarget {
    /// Admit the finite-domain vocabulary over every original region, without
    /// sampling branch conditions, pruning outputs or changing IEEE arithmetic.
    pub fn admit_finite_domain(
        self,
        program: &TypedProgram,
    ) -> Result<SolveAdmittedFunctionDomain<'_>, SolveFunctionTargetRefusal> {
        if let Some(location) = first_finite_check(program, &mut Vec::new()) {
            return Err(SolveFunctionTargetRefusal {
                target: self,
                location,
            });
        }
        Ok(SolveAdmittedFunctionDomain {
            target: self,
            program,
        })
    }
}

impl SolvePureCallTable {
    /// The first device-arithmetic operation in any owner or nested region.
    #[must_use]
    pub(crate) fn first_ptx_arithmetic(&self) -> Option<Span> {
        self.owners()
            .iter()
            .find_map(|owner| first_ptx_arithmetic(owner.body()))
    }

    /// The first device-arithmetic operation that `device` does not admit
    /// (SPEC_0048 TRP-043): such an operation runs only under the NVIDIA device
    /// arithmetic, with Binary32 calls.
    #[must_use]
    pub fn first_unadmitted_ptx_arithmetic(
        &self,
        device: crate::SolveDeviceArithmetic,
    ) -> Option<Span> {
        if device == crate::SolveDeviceArithmetic::NvptxF32
            && self.arithmetic().real_format() == crate::SolveRealFormat::Binary32
        {
            return None;
        }
        self.first_ptx_arithmetic()
    }

    /// The first runtime tensor that requires frame-local descriptor storage.
    #[must_use]
    pub fn first_runtime_tensor(&self) -> Option<Span> {
        self.owners().iter().find_map(|owner| {
            if owner.body().runtime_tensor_inputs().is_empty() {
                first_runtime_tensor(owner.body())
            } else {
                Some(owner.provenance())
            }
        })
    }

    /// The first call in any owner, its directional body or a nested region
    /// that hands assigned record-field states across (#686). Generated code
    /// has no calling convention for them, so a text target refuses the table.
    #[must_use]
    pub fn first_assigned_state_call(&self) -> Option<Span> {
        self.owners().iter().find_map(|owner| {
            first_state_call(owner.body()).or_else(|| {
                owner
                    .directional()
                    .and_then(|directional| first_state_call(directional.body()))
            })
        })
    }
}

fn first_ptx_arithmetic(program: &TypedProgram) -> Option<Span> {
    program.operations().iter().find_map(|spanned| {
        if matches!(
            spanned.operation(),
            SolveOperation::Native {
                body: rumoca_core::native_body::NativeBody::Ptx(_),
                ..
            }
        ) {
            return Some(spanned.provenance());
        }
        regions(spanned.operation())
            .into_iter()
            .find_map(first_ptx_arithmetic)
    })
}

fn first_runtime_tensor(program: &TypedProgram) -> Option<Span> {
    program.operations().iter().find_map(|spanned| {
        if matches!(spanned.operation(), SolveOperation::RuntimeTensor { .. })
            || matches!(spanned.operation(), SolveOperation::Call { runtime_arguments, runtime_destinations, .. } if !runtime_arguments.is_empty() || !runtime_destinations.is_empty())
        {
            return Some(spanned.provenance());
        }
        regions(spanned.operation())
            .into_iter()
            .find_map(first_runtime_tensor)
    })
}

fn carries_states(operation: &SolveOperation) -> bool {
    matches!(
        operation,
        SolveOperation::Call { state_arguments, state_destinations, .. }
            if !state_arguments.is_empty() || !state_destinations.is_empty()
    )
}

fn first_state_call(program: &TypedProgram) -> Option<Span> {
    program.operations().iter().find_map(|spanned| {
        if carries_states(spanned.operation()) {
            return Some(spanned.provenance());
        }
        regions(spanned.operation())
            .into_iter()
            .find_map(first_state_call)
    })
}

fn first_finite_check(
    program: &TypedProgram,
    path: &mut Vec<(usize, usize)>,
) -> Option<UnsupportedFiniteCheck> {
    for (index, spanned) in program.operations().iter().enumerate() {
        let kind = match spanned.operation() {
            SolveOperation::CheckFinite { .. } => Some(UnsupportedKind::CheckFinite),
            SolveOperation::RuntimeTensor { .. } => Some(UnsupportedKind::RuntimeTensor),
            SolveOperation::Call {
                runtime_arguments,
                runtime_destinations,
                ..
            } if !runtime_arguments.is_empty() || !runtime_destinations.is_empty() => {
                Some(UnsupportedKind::RuntimeTensor)
            }
            operation if carries_states(operation) => Some(UnsupportedKind::AssignedStateCall),
            _ => None,
        };
        if let Some(kind) = kind {
            return Some(UnsupportedFiniteCheck {
                operation: index,
                region_path: path.clone(),
                provenance: spanned.provenance(),
                kind,
            });
        }
        for (arm, child) in regions(spanned.operation()).into_iter().enumerate() {
            path.push((index, arm));
            let found = first_finite_check(child, path);
            path.pop();
            if found.is_some() {
                return found;
            }
        }
    }
    None
}

pub(crate) fn regions(operation: &SolveOperation) -> Vec<&TypedProgram> {
    match operation {
        SolveOperation::AssignedConditional { program } => {
            vec![program.if_true().body(), program.if_false().body()]
        }
        SolveOperation::Conditional {
            if_true,
            else_ifs,
            otherwise,
            ..
        } => conditional_regions(if_true, else_ifs, otherwise)
            .map(SolveProgramRegion::body)
            .collect(),
        SolveOperation::Map { body, .. }
        | SolveOperation::CheckAssertion {
            message: SolveAssertionMessage::Captures { program: body },
            ..
        } => vec![body.body()],
        SolveOperation::Fold {
            transition,
            continuation,
            ..
        } => std::iter::once(transition.body())
            .chain(continuation.iter().map(|region| region.body()))
            .collect(),
        SolveOperation::CheckFinite { .. }
        | SolveOperation::AssignedState { .. }
        | SolveOperation::Constant { .. }
        | SolveOperation::Load { .. }
        | SolveOperation::Store { .. }
        | SolveOperation::Unary { .. }
        | SolveOperation::Binary { .. }
        | SolveOperation::Compare { .. }
        | SolveOperation::Convert { .. }
        | SolveOperation::Select { .. }
        | SolveOperation::Scale { .. }
        | SolveOperation::BroadcastBinary { .. }
        | SolveOperation::Transpose { .. }
        | SolveOperation::MatrixMultiply { .. }
        | SolveOperation::Cross { .. }
        | SolveOperation::Reduce { .. }
        | SolveOperation::Identity { .. }
        | SolveOperation::Diagonal { .. }
        | SolveOperation::Concatenate { .. }
        | SolveOperation::Fill { .. }
        | SolveOperation::ConstructAggregate { .. }
        | SolveOperation::ProjectElement { .. }
        | SolveOperation::ProjectElementDynamic { .. }
        | SolveOperation::ProjectSlice { .. }
        | SolveOperation::ProjectView { .. }
        | SolveOperation::SelectElement { .. }
        | SolveOperation::UpdateElement { .. }
        | SolveOperation::UpdateSlice { .. }
        | SolveOperation::UpdateView { .. }
        | SolveOperation::Call { .. }
        | SolveOperation::LinearSolve { .. }
        | SolveOperation::RuntimeTensor { .. }
        | SolveOperation::Native { .. }
        | SolveOperation::CheckAssertion {
            message: SolveAssertionMessage::NoCaptures,
            ..
        } => Vec::new(),
    }
}
