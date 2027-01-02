//! Print projection of one checked typed program body.
//!
//! A printer spells this projection and nothing else: the frame its storage
//! plan issues, one body item per operation in order, and the output copies.
//! The projection is assembled here from the issued body; a printer cannot
//! mint or amend one, and a program replayed from its wire form projects
//! again. An operation whose printing has not moved here yet is a `Legacy`
//! item naming the audit ledger row that owns its remaining printer decision.

mod consumed;
mod fold_edit;
pub use fold_edit::{FoldEdit, SolvePassCells};
mod fork_carries;
pub use fork_carries::{SolveForkCarries, SolveSerialFold};
mod fold_limit;
pub use fold_limit::fold_rows_through_capture;
mod matrix_rows;
mod region_dispatch;
mod region_link;
pub(super) mod row_updates;
mod scalar;
mod span;
mod tensor;
mod tensor_publication;
pub(super) mod window_products;

use std::{collections::BTreeMap, sync::OnceLock};

use serde::Serialize;

use super::{
    SolveConversionOperator, SolveOperation, SolveRegisterHome, SolveRegisterPlacement, SolveSlot,
    SolveSlotPlacement, SolveSpannedOperation, SolveStorageClass, SolveStoragePlan, SolveValueType,
};
use crate::{SolveRealFormat, SolveScalarType};
pub use scalar::{
    SolveBinaryToken, SolveCheckedToken, SolveConversionToken, SolveDomainCheck,
    SolveElementOperand, SolveIntegerLiteral, SolveKernel, SolveLiteral, SolveUnaryToken,
};
use span::Span;
pub use tensor::{SolveElementAxis, SolveTensorKernel, SolveTensorPart};

/// The element token of an issued value: each printer has one fixed
/// spelling per token.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveElementToken {
    Real64,
    Real32,
    Int64,
    Boolean,
}

impl SolveElementToken {
    pub(in crate::typed_program) fn of(value_type: &SolveValueType) -> Self {
        match value_type.element_type() {
            SolveScalarType::Real {
                format: SolveRealFormat::Binary64,
            } => Self::Real64,
            SolveScalarType::Real {
                format: SolveRealFormat::Binary32,
            } => Self::Real32,
            SolveScalarType::Integer(_) => Self::Int64,
            SolveScalarType::Boolean => Self::Boolean,
        }
    }
}

/// The storage name space a printed name belongs to.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveNameSpace {
    Slot,
    Register,
}

/// One slot or register name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub struct SolveName {
    space: SolveNameSpace,
    id: usize,
}

/// One declaration of the body's frame, in print order.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SolveFrameItem {
    /// Slot `slot` reads the caller's array for input `argument`.
    ArgumentView {
        slot: usize,
        argument: usize,
        element: SolveElementToken,
    },
    /// An owned frame array.
    Frame {
        name: SolveName,
        element: SolveElementToken,
        extent: u32,
    },
    /// An owned frame array for slot `slot`, copied in from input `argument`.
    FrameFromArgument {
        slot: usize,
        argument: usize,
        element: SolveElementToken,
        extent: u32,
    },
}

/// An owned register frame array. Only the print-plan owner issues one;
/// argument views and slot copies cannot appear in the register frame.
///
/// ```compile_fail
/// let _ = rumoca_ir_solve::SolveRegisterFrame {
///     register: 0,
///     element: rumoca_ir_solve::SolveElementToken::Real64,
///     extent: 1,
/// };
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub struct SolveRegisterFrame {
    register: usize,
    element: SolveElementToken,
    extent: u32,
}

impl SolveRegisterFrame {
    #[must_use]
    pub const fn register(&self) -> usize {
        self.register
    }

    #[must_use]
    pub const fn element(&self) -> SolveElementToken {
        self.element
    }

    #[must_use]
    pub const fn extent(&self) -> u32 {
        self.extent
    }
}

/// One issued operation of the body, in order.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SolveBodyItem {
    /// Register `register` is a read-only view of slot `slot`.
    View {
        index: usize,
        register: usize,
        slot: usize,
        element: SolveElementToken,
    },
    /// The whole value of `source` is copied into `destination`.
    Copy {
        index: usize,
        destination: SolveName,
        source: SolveName,
    },
    /// Register `destination` holds the issued literal `value`.
    Constant {
        index: usize,
        destination: usize,
        value: SolveLiteral,
    },
    /// The whole value of `if_true` or `if_false`, chosen by the first
    /// element of `condition`.
    Select {
        index: usize,
        destination: usize,
        condition: usize,
        if_true: usize,
        if_false: usize,
    },
    /// `extent` elements of `destination`, each computed by `kernel`, then
    /// checked against the destination's integer `domain`.
    Elementwise {
        index: usize,
        destination: usize,
        extent: u32,
        kernel: SolveKernel,
        domain: Option<SolveDomainCheck>,
    },
    /// `extent` elements of `operand` converted by `token`, then checked
    /// against the destination's integer `domain`.
    Convert {
        index: usize,
        destination: usize,
        operand: usize,
        extent: u32,
        token: SolveConversionToken,
        domain: Option<SolveDomainCheck>,
    },
    /// Register `destination` computed by the closed tensor `kernel`.
    Tensor {
        index: usize,
        destination: usize,
        kernel: SolveTensorKernel,
    },
    /// Not yet projected: printed from the operation by the printer's
    /// unmigrated macro, under the decision owned by audit row `ledger`, or
    /// by no audited row yet (`None`), which the conformance gate rejects.
    Legacy {
        index: usize,
        ledger: Option<&'static str>,
    },
}

/// The copy of output slot `slot` into the caller's output `output`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub struct SolveOutputCopy {
    slot: usize,
    output: usize,
}

impl SolveName {
    #[must_use]
    pub const fn space(&self) -> SolveNameSpace {
        self.space
    }

    #[must_use]
    pub const fn id(&self) -> usize {
        self.id
    }
}

impl SolveOutputCopy {
    #[must_use]
    pub const fn slot(&self) -> usize {
        self.slot
    }

    #[must_use]
    pub const fn output(&self) -> usize {
        self.output
    }
}

/// The print projection of one program body. Only assembly issues one; a
/// caller reads it from [`TypedProgram::print_plan`](super::TypedProgram::print_plan).
///
/// ```
/// fn issued(program: &rumoca_ir_solve::TypedProgram) -> &rumoca_ir_solve::SolvePrintPlan {
///     program.print_plan()
/// }
/// ```
///
/// ```compile_fail
/// let _: rumoca_ir_solve::SolvePrintPlan = Default::default();
/// ```
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolvePrintPlan {
    slots: Box<[SolveFrameItem]>,
    registers: Box<[SolveRegisterFrame]>,
    body: Box<[SolveBodyItem]>,
    outputs: Box<[SolveOutputCopy]>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    converted_fills: Vec<usize>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    borrowed_projections: BTreeMap<usize, Span>,
    #[serde(skip_serializing_if = "std::collections::BTreeMap::is_empty")]
    fold_edits: std::collections::BTreeMap<usize, Vec<fold_edit::FoldEdit>>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    fold_limits: BTreeMap<usize, fold_limit::FoldLimit>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    static_axis_ends: BTreeMap<usize, Vec<Option<i64>>>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    assigned_dispatches: BTreeMap<usize, region_dispatch::AssignedDispatch>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    matrix_products: BTreeMap<usize, tensor::MatrixProduct>,
    #[serde(skip_serializing_if = "matrix_rows::MatrixRows::is_empty")]
    matrix_rows: matrix_rows::MatrixRows,
    #[serde(skip_serializing_if = "row_updates::RowUpdates::is_empty")]
    row_updates: row_updates::RowUpdates,
    #[serde(skip_serializing_if = "window_products::WindowProducts::is_empty")]
    window_products: window_products::WindowProducts,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    tensor_publications: Vec<tensor_publication::TensorPublication>,
    /// Registers some operation takes as a whole value ([`consumed`]).
    #[serde(skip_serializing_if = "Vec::is_empty")]
    consumed_registers: Vec<usize>,
    /// How each structured operation's nested regions are reached.
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    region_links: BTreeMap<usize, region_link::RegionLink>,
}

/// A program's [`SolvePrintPlan`], built the first time it is read: most
/// programs are executed and never ask for one.
///
/// It is a function of the program's slots, register types, operations and
/// storage plan, which never change after assembly, so it takes no part in
/// equality, and its `Debug` output does not say whether it has been built.
#[derive(Clone, Default)]
pub(super) struct PrintPlanCell(OnceLock<SolvePrintPlan>);

impl std::fmt::Debug for PrintPlanCell {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("PrintPlanCell")
    }
}

impl PartialEq for PrintPlanCell {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl Eq for PrintPlanCell {}

impl super::TypedProgram {
    /// The print projection of this body, built from its storage plan the
    /// first time it is asked for; printers spell it.
    #[must_use]
    pub fn print_plan(&self) -> &SolvePrintPlan {
        self.print.0.get_or_init(|| {
            SolvePrintPlan::of(
                &self.slots,
                &self.register_types,
                &self.operations,
                &self.storage,
            )
        })
    }
}

impl SolvePrintPlan {
    /// The registers some operation of the body takes as a whole value,
    /// ascending: an update's aggregate, a store's source, a select's
    /// arms, a fold's initial carries and a conditional's captures.
    #[must_use]
    pub fn consumed_registers(&self) -> &[usize] {
        &self.consumed_registers
    }

    /// Integer fills whose complete body only reads their Real widening.
    #[must_use]
    pub fn converted_fills(&self) -> &[usize] {
        &self.converted_fills
    }

    /// The checked edit interfaces for every operation with a fold edit.
    pub fn fold_edit_plans(&self) -> impl Iterator<Item = (usize, &[fold_edit::FoldEdit])> {
        self.fold_edits
            .iter()
            .map(|(&operation, edits)| (operation, edits.as_slice()))
    }

    /// The original store of a tensor that can publish from stable backing
    /// storage in the staged output ABI.
    #[must_use]
    pub fn staged_tensor_output_store(&self, output: usize) -> Option<usize> {
        self.tensor_publications
            .iter()
            .find_map(|publication| publication.staged_store(output))
    }

    /// Whether the issued fold plan edits any carry in place.
    #[must_use]
    pub fn has_fold_edit(&self, operation: usize) -> bool {
        self.fold_edits.contains_key(&operation)
    }

    /// Whether the issued fold plan lowers the continuation to a counted limit.
    #[must_use]
    pub fn has_fold_limit(&self, operation: usize) -> bool {
        self.fold_limits.contains_key(&operation)
    }

    /// Whether the counted limit of the fold at `operation` counts a cursor
    /// its transition advances (a span), rather than its binder.
    #[must_use]
    pub fn has_cursor_limit(&self, operation: usize) -> bool {
        self.fold_limits
            .get(&operation)
            .is_some_and(fold_limit::FoldLimit::counts_cursor)
    }

    /// For the fold at `operation`, each whole-carry output this plan edits
    /// in place (a Direct fold edit), with the transition-body registers that
    /// keep that carry's storage. A target that runs a fold's transition on
    /// the carry's own cells places these registers there; an empty result
    /// issues no in-place carry for that fold.
    #[must_use]
    pub fn fold_carry_registers(&self, operation: usize) -> Vec<(usize, Vec<usize>)> {
        self.fold_edits
            .get(&operation)
            .into_iter()
            .flatten()
            .filter_map(fold_edit::FoldEdit::direct_carry)
            .map(|(output, registers)| (output, registers.to_vec()))
            .collect()
    }

    fn of(
        slots: &[SolveSlot],
        register_types: &[SolveValueType],
        operations: &[SolveSpannedOperation],
        storage: &SolveStoragePlan,
    ) -> Self {
        let slot_items = slot_frame_items(slots, storage);
        let register_items = register_types
            .iter()
            .zip(storage.registers())
            .enumerate()
            .filter_map(|(register, (value_type, placement))| match *placement {
                SolveRegisterPlacement::View { .. } => None,
                SolveRegisterPlacement::Frame { extent } => Some(SolveRegisterFrame {
                    register,
                    element: SolveElementToken::of(value_type),
                    extent,
                }),
            })
            .collect();
        let body = operations
            .iter()
            .enumerate()
            .map(|(index, issued)| body_item(index, &issued.operation, register_types, storage))
            .collect();
        let mut output = 0;
        let outputs = slots
            .iter()
            .enumerate()
            .filter(|(_, slot)| slot.storage() == SolveStorageClass::Output)
            .map(|(slot, _)| {
                let copy = SolveOutputCopy { slot, output };
                output += 1;
                copy
            })
            .collect();
        Self {
            slots: slot_items,
            registers: register_items,
            body,
            outputs,
            converted_fills: converted_fills(register_types, operations),
            borrowed_projections: borrowed_projections(register_types, operations, storage),
            fold_edits: operations
                .iter()
                .enumerate()
                .filter_map(|(i, op)| Some((i, fold_edit::plan(op)?)))
                .collect(),
            fold_limits: operations
                .iter()
                .enumerate()
                .filter_map(|(i, op)| Some((i, fold_limit::FoldLimit::of(op.operation())?)))
                .collect(),
            static_axis_ends: operations
                .iter()
                .enumerate()
                .filter_map(|(i, op)| Some((i, fold_limit::static_axis_ends(op.operation())?)))
                .collect(),
            assigned_dispatches: operations
                .iter()
                .enumerate()
                .filter_map(|(i, op)| {
                    Some((i, region_dispatch::AssignedDispatch::of(op.operation())?))
                })
                .collect(),
            matrix_products: operations
                .iter()
                .filter_map(|op| tensor::matrix_product(op.operation(), register_types))
                .collect(),
            matrix_rows: matrix_rows::MatrixRows::of(register_types, operations),
            row_updates: storage.fusion().row_updates().clone(),
            window_products: storage.fusion().window_products().clone(),
            tensor_publications: tensor_publication::plan(slots, operations, storage),
            consumed_registers: consumed::of(operations),
            region_links: operations
                .iter()
                .enumerate()
                .filter_map(|(i, op)| Some((i, region_link::RegionLink::of(op.operation())?)))
                .collect(),
        }
    }

    /// Slot declarations, in slot order.
    #[must_use]
    pub fn slots(&self) -> &[SolveFrameItem] {
        &self.slots
    }

    /// Owned register declarations, in register order.
    #[must_use]
    pub fn registers(&self) -> &[SolveRegisterFrame] {
        &self.registers
    }

    /// One item per issued operation, in order.
    #[must_use]
    pub fn body(&self) -> &[SolveBodyItem] {
        &self.body
    }

    /// Output copies, in output order.
    #[must_use]
    pub fn outputs(&self) -> &[SolveOutputCopy] {
        &self.outputs
    }
}

/// An FMI body can read a contiguous projection of an input in place. The
/// original definition still checks all dynamic coordinates before use.
/// A projection whose cells can be rewritten through a consuming update
/// or fold needs its own storage. A directly edited fold carry also needs
/// the snapshot, since its input is borrowed from a caller-owned buffer.
fn slot_frame_items(slots: &[SolveSlot], storage: &SolveStoragePlan) -> Box<[SolveFrameItem]> {
    slots
        .iter()
        .zip(storage.slots())
        .enumerate()
        .map(|(slot, (declared, placement))| {
            let element = SolveElementToken::of(declared.value_type());
            match *placement {
                SolveSlotPlacement::Argument { argument } => SolveFrameItem::ArgumentView {
                    slot,
                    argument,
                    element,
                },
                SolveSlotPlacement::Frame {
                    extent,
                    argument: Some(argument),
                } => SolveFrameItem::FrameFromArgument {
                    slot,
                    argument,
                    element,
                    extent,
                },
                SolveSlotPlacement::Frame {
                    extent,
                    argument: None,
                } => SolveFrameItem::Frame {
                    name: SolveName {
                        space: SolveNameSpace::Slot,
                        id: slot,
                    },
                    element,
                    extent,
                },
            }
        })
        .collect()
}

fn borrowed_projections(
    types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
    storage: &SolveStoragePlan,
) -> BTreeMap<usize, Span> {
    let mut rewritten = vec![false; types.len()];
    for home in storage.aliases().registers() {
        if let SolveRegisterHome::Register { register } = *home {
            rewritten[register] = true;
        }
    }
    operations
        .iter()
        .filter_map(|issued| {
            let operation = issued.operation();
            let (SolveOperation::ProjectView {
                destination,
                aggregate,
                ..
            }
            | SolveOperation::ProjectSlice {
                destination,
                aggregate,
                ..
            }) = operation
            else {
                return None;
            };
            let destination = destination.index();
            if rewritten[destination]
                || types[destination].scalar_count() <= 1
                || !matches!(
                    storage.registers()[aggregate.index()],
                    SolveRegisterPlacement::View { .. }
                )
            {
                return None;
            }
            let span = Span::of(types, operation)?;
            span.is_contiguous().then_some((destination, span))
        })
        .collect()
}

/// A nonempty Integer fill read only by a Real widening needs just its
/// original scalar. Capture it at the fill and widen at the original
/// conversion, so neither operation depends on later storage reuse.
fn converted_fills(
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
) -> Vec<usize> {
    let mut reads = vec![0_u8; register_types.len()];
    let mut widened = vec![false; register_types.len()];
    for issued in operations {
        issued.operation().visit_input_registers(|register| {
            let count = &mut reads[register.index()];
            *count = count.saturating_add(1);
        });
        if let SolveOperation::Convert {
            operator: SolveConversionOperator::IntegerToReal,
            operand,
            ..
        } = issued.operation()
        {
            widened[operand.index()] = true;
        }
    }
    operations
        .iter()
        .filter_map(|issued| {
            let SolveOperation::Fill { destination, .. } = issued.operation() else {
                return None;
            };
            let register = destination.index();
            (reads[register] == 1
                && widened[register]
                && register_types[register].scalar_count() > 1)
                .then_some(register)
        })
        .collect()
}

fn body_item(
    index: usize,
    operation: &SolveOperation,
    register_types: &[SolveValueType],
    storage: &SolveStoragePlan,
) -> SolveBodyItem {
    let register = |id: usize| SolveName {
        space: SolveNameSpace::Register,
        id,
    };
    let slot = |id: usize| SolveName {
        space: SolveNameSpace::Slot,
        id,
    };
    match operation {
        SolveOperation::Load {
            destination,
            slot: loaded,
        } => match storage.registers().get(destination.index()) {
            Some(SolveRegisterPlacement::View { slot: viewed }) => SolveBodyItem::View {
                index,
                register: destination.index(),
                slot: *viewed,
                element: SolveElementToken::of(&register_types[destination.index()]),
            },
            _ => SolveBodyItem::Copy {
                index,
                destination: register(destination.index()),
                source: slot(loaded.index()),
            },
        },
        SolveOperation::Store {
            slot: stored,
            source,
        } => SolveBodyItem::Copy {
            index,
            destination: slot(stored.index()),
            source: register(source.index()),
        },
        other => scalar::scalar_item(index, other, register_types)
            .or_else(|| tensor::tensor_item(index, other, register_types))
            .unwrap_or(SolveBodyItem::Legacy {
                index,
                ledger: legacy_ledger(other),
            }),
    }
}

/// The audit row (rumoca backend-decision audit 677a378b) that owns the
/// remaining printer decision for an operation not yet projected.
fn legacy_ledger(operation: &SolveOperation) -> Option<&'static str> {
    match operation {
        SolveOperation::Map { .. } | SolveOperation::Fold { .. } => Some("D056"),
        SolveOperation::Concatenate { .. } => Some("D061"),
        SolveOperation::Transpose { .. } => Some("D062"),
        SolveOperation::MatrixMultiply { .. } => Some("D063"),
        SolveOperation::Reduce { .. } => Some("D064"),
        SolveOperation::ProjectElement { .. }
        | SolveOperation::ProjectElementDynamic { .. }
        | SolveOperation::ProjectSlice { .. }
        | SolveOperation::ProjectView { .. }
        | SolveOperation::SelectElement { .. }
        | SolveOperation::UpdateElement { .. }
        | SolveOperation::UpdateSlice { .. }
        | SolveOperation::UpdateView { .. } => Some("D065"),
        SolveOperation::LinearSolve { .. } => Some("D066"),
        SolveOperation::Constant { .. }
        | SolveOperation::Unary { .. }
        | SolveOperation::Binary { .. }
        | SolveOperation::BroadcastBinary { .. }
        | SolveOperation::Compare { .. }
        | SolveOperation::Convert { .. } => Some("D068"),
        _ => None,
    }
}

impl super::TypedProgram {
    /// A transition that edits a caller's carry cannot use ordinary register
    /// aliases. Only the conditional arms reached by those edits inherit them.
    pub(super) fn visit_host_frames(
        &self,
        visit: &mut impl FnMut(&Self, bool) -> Option<()>,
    ) -> Option<()> {
        self.visit_edited_frames(&[], visit)
    }

    fn visit_edited_frames(
        &self,
        edits: &[&fold_edit::FoldEdit],
        visit: &mut impl FnMut(&Self, bool) -> Option<()>,
    ) -> Option<()> {
        visit(self, !edits.is_empty())?;
        for (index, issued) in self.operations().iter().enumerate() {
            let children = crate::visitor::nested_typed_programs(issued.operation());
            let inherited = self.print_plan().child_edits(index, edits, children.len());
            for (child, carries) in children.into_iter().zip(inherited) {
                child.map_or(Some(()), |body| body.visit_edited_frames(&carries, visit))?;
            }
        }
        Some(())
    }
}

impl SolvePrintPlan {
    /// The edits each of an operation's `slots` child slots inherits, in the
    /// structural walk's slot order. A fold has a continuation then a
    /// transition. A conditional's true region is the first slot and its
    /// `otherwise` region the last; between them each `elseif` arm has its
    /// guard, which inherits none, then its body.
    fn child_edits<'a>(
        &'a self,
        operation: usize,
        edits: &[&'a fold_edit::FoldEdit],
        slots: usize,
    ) -> Vec<Vec<&'a fold_edit::FoldEdit>> {
        let mut children = vec![Vec::new(); slots];
        if let Some(transition) = self.fold_edits.get(&operation) {
            if let Some(last) = children.last_mut() {
                last.extend(transition.iter());
            }
            return children;
        }
        for arms in edits.iter().filter_map(|edit| edit.arms(operation)) {
            let Some((no, rest)) = arms.split_last() else {
                continue;
            };
            let last = slots.saturating_sub(1);
            // Arm `k` before `otherwise` sits at slot `0` for the true arm
            // and `2k` for the body of `elseif` arm `k - 1`.
            for (arm, edit) in rest.iter().enumerate().filter(|(arm, _)| 2 * arm < last) {
                children[2 * arm].push(edit);
            }
            if let Some(child) = children.get_mut(last) {
                child.push(no);
            }
        }
        children
    }
}
