//! Locality of independent stores in large, straight-line native rows.
//!
//! Cranelift places pure calculations near their first use. Interleaved
//! outputs of many chains can therefore keep every chain live together.
//! Group each intermediate's stores with the last output that needs it.

use cranelift_codegen::ir::{Block, Function, Inst, InstructionData, Opcode, Value, types};

use super::{RowPlan, input_requirements_for_plans, register_allocation};

#[cfg(test)]
mod tests;

/// Residual and Jacobian rows take immutable inputs checked before entry
/// and an exclusive output slice. Assignments and projection applications
/// may write through y or the seed during the call.
pub(super) fn group_stores(
    function: &mut Function,
    entry: Block,
    plans: &[RowPlan],
    y: Value,
    p: Value,
    seed: Option<Value>,
    output: Value,
) {
    if register_allocation::uses_single_pass(function.dfg.num_values())
        || function.layout.entry_block() != Some(entry)
        || function.layout.next_block(entry).is_some()
    {
        return;
    }
    let lengths = input_requirements_for_plans(plans);
    let inputs = [
        (Some(y), lengths.y_len),
        (Some(p), lengths.p_len),
        (seed, lengths.seed_len),
    ];
    let count = plans.iter().map(RowPlan::output_count).sum();
    if let Some(row) = IndependentStores::check(function, entry, &inputs, output, count) {
        row.apply();
    }
}

struct IndependentStores<'a> {
    function: &'a mut Function,
    entry: Block,
    loads: Vec<Inst>,
    stores: Vec<(Inst, Value)>,
}

impl<'a> IndependentStores<'a> {
    /// Refuse the entire transformation before changing even one memory flag
    /// if the block can observe a store, fault, or exit before the last store.
    fn check(
        function: &'a mut Function,
        entry: Block,
        inputs: &[(Option<Value>, usize)],
        output: Value,
        count: usize,
    ) -> Option<Self> {
        if count < 2 || inputs.iter().any(|&(ptr, _)| ptr == Some(output)) {
            return None;
        }
        let mut loads = Vec::new();
        let mut stores = Vec::new();
        for inst in function.layout.block_insts(entry) {
            let data = &function.dfg.insts[inst];
            match *data {
                InstructionData::Load {
                    opcode: Opcode::Load,
                    arg,
                    offset,
                    ..
                } if function.dfg.value_type(function.dfg.first_result(inst)) == types::F64
                    && in_bounds(inputs, arg, cell(offset)?) =>
                {
                    loads.push(inst);
                }
                InstructionData::Store {
                    opcode: Opcode::Store,
                    args: [src, base],
                    offset,
                    ..
                } if base == output
                    && cell(offset)? == stores.len()
                    && function.dfg.value_type(src) == types::F64 =>
                {
                    stores.push((inst, src));
                }
                _ if pure(data.opcode()) => {}
                _ => return None,
            }
        }
        (stores.len() == count).then_some(Self {
            function,
            entry,
            loads,
            stores,
        })
    }

    fn apply(mut self) {
        let function = self.function;
        // Every access is a fixed f64 cell inside an immutable input slice.
        // Its lifetime covers the entire call, including all output writes.
        for inst in self.loads {
            if let InstructionData::Load { flags, .. } = &mut function.dfg.insts[inst] {
                *flags = flags.with_readonly().with_notrap().with_can_move();
            }
        }
        let last = last_output_uses(function, self.entry, &self.stores);
        let rank = |&(_, value): &(Inst, Value)| last[value.as_u32() as usize];
        if self.stores.iter().map(rank).is_sorted() {
            return;
        }
        self.stores.sort_by_key(rank);
        for (inst, _) in self.stores {
            function.layout.remove_inst(inst);
            function.layout.append_inst(inst, self.entry);
        }
    }
}

fn in_bounds(inputs: &[(Option<Value>, usize)], arg: Value, slot: usize) -> bool {
    inputs
        .iter()
        .any(|&(base, len)| base == Some(arg) && slot < len)
}

fn cell(offset: cranelift_codegen::ir::immediates::Offset32) -> Option<usize> {
    let bytes = usize::try_from(i32::from(offset)).ok()?;
    bytes.is_multiple_of(8).then_some(bytes / 8)
}

fn pure(op: Opcode) -> bool {
    !op.can_load()
        && !op.can_store()
        && !op.can_trap()
        && !op.is_call()
        && !op.is_branch()
        && !op.is_terminator()
        && !op.is_return()
        && !op.other_side_effects()
}

/// A reverse walk of the SSA definitions propagates the last dependent
/// output through each edge once. The original stores keep their operands
/// and offsets, including multiple stores of the same value.
fn last_output_uses(function: &Function, entry: Block, stores: &[(Inst, Value)]) -> Vec<usize> {
    let mut last = vec![0; function.dfg.num_values()];
    for (index, &(_, src)) in stores.iter().enumerate() {
        last[src.as_u32() as usize] = index + 1;
    }
    for inst in function.layout.block_insts(entry).rev() {
        if let [result] = function.dfg.inst_results(inst) {
            let rank = last[result.as_u32() as usize];
            for arg in function.dfg.inst_args(inst) {
                let slot = &mut last[arg.as_u32() as usize];
                *slot = (*slot).max(rank);
            }
        }
    }
    last
}
