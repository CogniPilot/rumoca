//! Source-bound forwarding of a final aggregate from one staged host call.
use rumoca_ir_solve::{SolveOperation, SolvePureCallTable, SolveStorageClass, TypedProgram};
use serde::Serialize;

/// The staged output proofs of the table's exact primal owners.
pub struct PreparedStagedOutputs<'table>(Vec<Option<StagedCallOutput<'table>>>);

impl<'table> PreparedStagedOutputs<'table> {
    /// Issue forwarding plans before host demand linking.
    #[must_use]
    pub fn new(table: &'table SolvePureCallTable) -> Self {
        Self(
            table
                .owners()
                .iter()
                .map(|owner| StagedCallOutput::prepare(owner.body()))
                .collect(),
        )
    }

    /// Read the plan only for the original body used to issue it.
    #[must_use]
    pub fn get(&self, owner: usize, body: &TypedProgram) -> Option<&StagedCallOutput<'table>> {
        let proof = self.0.get(owner)?.as_ref()?;
        std::ptr::eq(proof.body, body).then_some(proof)
    }
}

/// Forward the first caller output to one result of its final staged call.
#[derive(Debug, Serialize)]
pub struct StagedCallOutput<'body> {
    #[serde(skip)]
    body: &'body TypedProgram,
    operation: usize,
    child_output: usize,
}

impl<'body> StagedCallOutput<'body> {
    /// Certify the first output of this exact body for staged host rendering.
    fn prepare(body: &'body TypedProgram) -> Option<Self> {
        use SolveOperation::{Call, Store};

        let store = body.print_plan().staged_tensor_output_store(0)?;
        let operations = body.operations();
        let Store { source, .. } = *operations.get(store)?.operation() else {
            return None;
        };
        let operation = operations
            .iter()
            .rposition(|issued| !matches!(issued.operation(), Store { .. }))?;
        let Call {
            destinations,
            state_arguments,
            state_destinations,
            runtime_arguments,
            runtime_destinations,
            ..
        } = operations[operation].operation()
        else {
            return None;
        };
        if store <= operation
            || !state_arguments.is_empty()
            || !state_destinations.is_empty()
            || !runtime_arguments.is_empty()
            || !runtime_destinations.is_empty()
        {
            return None;
        }
        if operations[operation + 1..].iter().any(|issued| {
            let Store { slot, source } = issued.operation() else {
                return true;
            };
            !destinations.contains(source)
                || !matches!(
                    body.slots()[slot.index()].storage(),
                    SolveStorageClass::Output | SolveStorageClass::MethodLocal
                )
        }) {
            return None;
        }
        let child_output = destinations.iter().position(|&result| result == source)?;
        let mut definitions = 0;
        let mut reads = 0;
        for issued in operations {
            issued.operation().visit_output_registers(|result| {
                definitions += usize::from(result == source);
            });
            issued.operation().visit_input_registers(|argument| {
                reads += usize::from(argument == source);
            });
        }
        (definitions == 1 && reads == 1).then_some(Self {
            body,
            operation,
            child_output,
        })
    }
}
