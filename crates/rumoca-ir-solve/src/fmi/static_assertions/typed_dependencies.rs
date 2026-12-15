//! Conservative dependence on values that can change in Continuous-Time Mode.

use crate::{
    SolveConditionalArm, SolveOperation as Op, SolveProgramRegion, SolvePureCallOwner,
    SolvePureCallTable, SolveRegisterId, SolveStorageClass, TypedProgram,
};

/// The settled state of each output of one owner invocation. A SOLVE-C62
/// recursive group member is read through its least-fixed-point dependency
/// summary, since walking its body would re-enter it without bound.
pub(super) fn owner_outputs(
    table: &SolvePureCallTable,
    owner: &SolvePureCallOwner,
    inputs: &[bool],
) -> Vec<bool> {
    if table.recursive_group(owner.id()).is_none() {
        return outputs(table, owner.body(), inputs);
    }
    owner
        .call_site()
        .output_dependencies()
        .iter()
        .map(|dependencies| reads_only_true(dependencies, inputs))
        .collect()
}

/// Whether every input leaf the summary reads is marked.
fn reads_only_true(dependencies: &[crate::SolveCallDependency], inputs: &[bool]) -> bool {
    dependencies
        .iter()
        .flat_map(crate::SolveCallDependency::inputs)
        .all(|input| inputs.get(input) == Some(&true))
}

pub(super) fn outputs(
    table: &SolvePureCallTable,
    program: &TypedProgram,
    inputs: &[bool],
) -> Vec<bool> {
    if !program.assigned_state_types().is_empty() {
        return table
            .program_output_dependencies(program)
            .map(|outputs| {
                outputs
                    .iter()
                    .map(|dependencies| reads_only_true(dependencies, inputs))
                    .collect()
            })
            .unwrap_or_else(|_| {
                vec![
                    false;
                    program
                        .slots()
                        .iter()
                        .filter(|slot| slot.storage() == SolveStorageClass::Output)
                        .count()
                ]
            });
    }
    let mut slots = vec![false; program.slots().len()];
    for (slot, input) in program
        .slots()
        .iter()
        .filter(|s| s.storage() == SolveStorageClass::Input)
        .zip(inputs)
    {
        slots[slot.id().index()] = *input;
    }
    let mut registers = vec![false; program.register_types().len()];
    for operation in program.operations() {
        transfer(table, operation.operation(), &mut slots, &mut registers);
    }
    program
        .slots()
        .iter()
        .filter(|s| s.storage() == SolveStorageClass::Output)
        .map(|s| slots[s.id().index()])
        .collect()
}

fn read(registers: &[bool], ids: &[SolveRegisterId]) -> Vec<bool> {
    ids.iter().map(|id| registers[id.index()]).collect()
}
fn write(registers: &mut [bool], ids: &[SolveRegisterId], values: &[bool]) {
    for (id, value) in ids.iter().zip(values) {
        registers[id.index()] = *value;
    }
}

fn transfer(table: &SolvePureCallTable, op: &Op, slots: &mut [bool], registers: &mut [bool]) {
    match op {
        Op::Load { destination, slot } => registers[destination.index()] = slots[slot.index()],
        Op::Store { slot, source } => slots[slot.index()] = registers[source.index()],
        Op::Call {
            owner,
            arguments,
            destinations,
            ..
        } => {
            let values = table
                .owner(*owner)
                .map(|owner| owner_outputs(table, owner, &read(registers, arguments)))
                .unwrap_or_else(|| vec![false; destinations.len()]);
            write(registers, destinations, &values);
        }
        Op::Conditional {
            condition,
            captures,
            destinations,
            if_true,
            else_ifs,
            otherwise,
        } => {
            let values = conditional_outputs(
                table,
                if_true,
                else_ifs,
                otherwise,
                read(registers, captures),
                registers[condition.index()],
            );
            write(registers, destinations, &values);
        }
        Op::Fold {
            domain,
            initial,
            captures,
            destinations,
            transition,
            continuation,
            state_captures: _,
        } => {
            let mut carried = read(registers, initial);
            let captures = read(registers, captures);
            // Meet the initial tuple with every possible iteration. A finite
            // Boolean lattice reaches a fixed point without expanding loops.
            loop {
                let mut args = carried.clone();
                args.extend_from_slice(&captures);
                args.extend(std::iter::repeat_n(true, domain.binders.len()));
                let next = outputs(table, transition.body(), &args);
                let next = carried
                    .iter()
                    .zip(next)
                    .map(|(a, b)| *a && b)
                    .collect::<Vec<_>>();
                if next == carried {
                    break;
                }
                carried = next;
            }
            // An early-exit predicate decides how many passes run. When it reads
            // a value that can change, so can every carry the passes update; as
            // in the call dependency summary, its reads join every carry.
            if let Some(continuation) = continuation {
                let mut args = carried.clone();
                args.extend_from_slice(&captures);
                args.extend(std::iter::repeat_n(true, domain.binders.len()));
                if !outputs(table, continuation.body(), &args)
                    .iter()
                    .all(|v| *v)
                {
                    carried.fill(false);
                }
            }
            write(registers, destinations, &carried);
        }
        Op::Map {
            captures,
            destination,
            body,
            ..
        } => {
            // Uniform inputs are necessary but a binder is also constant
            // across time, even though it changes across coordinates.
            let mut args = read(registers, captures);
            args.resize(body.inputs().len(), true);
            registers[destination.index()] = outputs(table, body.body(), &args).iter().all(|v| *v);
        }
        _ => {
            let mut stable = true;
            op.visit_input_registers(|id| stable &= registers[id.index()]);
            op.visit_output_registers(|id| registers[id.index()] = stable);
        }
    }
}

fn conditional_outputs(
    table: &SolvePureCallTable,
    if_true: &SolveProgramRegion,
    else_ifs: &[SolveConditionalArm],
    otherwise: &SolveProgramRegion,
    mut args: Vec<bool>,
    mut selection: bool,
) -> Vec<bool> {
    // Each value a guard rebinds replaces that position for every
    // later region; the result is static only when every selection
    // and every arm is.
    let mut values = outputs(table, if_true.body(), &args);
    for arm in else_ifs {
        let guard = outputs(table, arm.guard().body(), &args);
        let Some((taken, threaded)) = guard.split_first() else {
            values.iter_mut().for_each(|value| *value = false);
            break;
        };
        selection &= *taken;
        for (&position, &value) in arm.rebinds().iter().zip(threaded) {
            if let Some(arg) = args.get_mut(position) {
                *arg = value;
            }
        }
        for (value, body) in values
            .iter_mut()
            .zip(outputs(table, arm.body().body(), &args))
        {
            *value &= body;
        }
    }
    for (value, fallback) in values
        .iter_mut()
        .zip(outputs(table, otherwise.body(), &args))
    {
        *value = *value && fallback && selection;
    }
    values
}
