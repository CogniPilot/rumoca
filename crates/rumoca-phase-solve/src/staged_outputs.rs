//! Source-bound forwarding of a final aggregate from one staged host call.

mod private;

pub use private::{
    BoundUpdates, EarlyFoldOutputs, InPlaceCarry, LocalCallResult, PrivateStagedOutputs,
    PublishedFoldOutputs, UniformZeroStorage,
};

use std::collections::HashSet;

use rumoca_ir_solve::{
    SolveOperation, SolvePureCallTable, SolveRegisterId, SolveStorageClass, TypedProgram,
};
use serde::Serialize;

/// The staged output proofs of the table's exact primal owners.
pub struct PreparedStagedOutputs<'table> {
    entries: Vec<(&'table TypedProgram, Option<StagedCallOutput>)>,
}

impl<'table> PreparedStagedOutputs<'table> {
    /// Issue forwarding plans before host demand linking.
    #[must_use]
    pub fn new(table: &'table SolvePureCallTable) -> Self {
        Self {
            entries: table
                .owners()
                .iter()
                .map(|owner| (owner.body(), StagedCallOutput::prepare(owner.body())))
                .collect(),
        }
    }

    /// Read the plan only for the original body used to issue it.
    #[must_use]
    pub fn get(&self, owner: usize, body: &TypedProgram) -> Option<&StagedCallOutput> {
        let (source, proof) = self.entries.get(owner)?;
        if !std::ptr::eq(*source, body) {
            return None;
        }
        proof.as_ref()
    }
}

/// Forward one caller output to a final staged call or branch result.
#[derive(Debug, Serialize)]
pub struct StagedCallOutput {
    operation: usize,
    caller_output: usize,
    child_output: usize,
}

impl StagedCallOutput {
    /// At an ordinary call boundary, inputs and outputs can alias, so only
    /// the first output may be forwarded and later stores need private data.
    fn prepare(body: &TypedProgram) -> Option<Self> {
        let (store, source) = final_output(body, 0)?;
        let (operation, destinations) = last_producer(body)?;
        if store <= operation
            || !tail_uses_completed_values(body, operation, destinations)
            || !sole_store_reader(body, source)
        {
            return None;
        }
        let child_output = destinations.iter().position(|&result| result == source)?;
        Some(Self {
            operation,
            caller_output: 0,
            child_output,
        })
    }
}

fn final_output(body: &TypedProgram, output: usize) -> Option<(usize, SolveRegisterId)> {
    let store = body.print_plan().staged_tensor_output_store(output)?;
    let SolveOperation::Store { source, .. } = *body.operations().get(store)?.operation() else {
        return None;
    };
    Some((store, source))
}

fn last_producer(body: &TypedProgram) -> Option<(usize, &[SolveRegisterId])> {
    use SolveOperation::{Call, Conditional, Constant, Store};
    let operations = body.operations();
    let operation = operations
        .iter()
        .rposition(|issued| !matches!(issued.operation(), Constant { .. } | Store { .. }))?;
    match operations[operation].operation() {
        Call {
            destinations,
            state_arguments,
            state_destinations,
            runtime_arguments,
            runtime_destinations,
            ..
        } if state_arguments.is_empty()
            && state_destinations.is_empty()
            && runtime_arguments.is_empty()
            && runtime_destinations.is_empty() =>
        {
            Some((operation, destinations))
        }
        Conditional { destinations, .. } => Some((operation, destinations)),
        _ => None,
    }
}

fn sole_store_reader(body: &TypedProgram, source: SolveRegisterId) -> bool {
    let mut definitions = 0;
    let mut reads = 0;
    for issued in body.operations() {
        issued.operation().visit_output_registers(|result| {
            definitions += usize::from(result == source);
        });
        issued.operation().visit_input_registers(|argument| {
            reads += usize::from(argument == source);
        });
    }
    definitions == 1 && reads == 1
}

/// After forwarding, the caller may stage results and literals. Loading an
/// input could instead observe a caller output that aliases it.
fn tail_uses_completed_values(
    body: &TypedProgram,
    operation: usize,
    destinations: &[SolveRegisterId],
) -> bool {
    let mut available: HashSet<_> = destinations.iter().copied().collect();
    body.operations()[operation + 1..]
        .iter()
        .all(|issued| match issued.operation() {
            SolveOperation::Constant { destination, .. } => available.insert(*destination),
            SolveOperation::Store { slot, source } => {
                available.contains(source)
                    && matches!(
                        body.slots()[slot.index()].storage(),
                        SolveStorageClass::Output | SolveStorageClass::MethodLocal
                    )
            }
            _ => false,
        })
}
