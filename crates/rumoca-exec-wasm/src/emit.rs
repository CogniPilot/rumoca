//! WASM emitter for residual linear-op rows.
pub(crate) mod derivative_operation;

mod arena;
mod compute;
mod conditional;
mod gather;
mod linear_solve;
mod seed;
mod tensor;
#[cfg(test)]
mod trial_fault_tests;
pub(super) use compute::{
    AdmissionCache, AdmittedEntry, admit_private_entry, emit_event_program_module,
    emit_exact_assignment_module, emit_issued_assignment_module, emit_private_entries_modules,
};
pub(super) use compute::{emit_compute_module, emit_native_assignment_module};
pub(super) use compute::{emit_derivative_value_module, emit_kinematic_value_module};
pub(super) use compute::{
    emit_native_call_assignment_module, emit_native_call_assignment_module_with_policy,
};
#[cfg(test)]
pub(super) use compute::{emit_private_directional_module, emit_private_program_module};
pub(crate) use seed::{private_seed_reads, seed_read_range};

use rumoca_ir_solve::{BinaryOp, CompareOp, LinearOp, Reg, UnaryOp};
use std::collections::{BTreeMap, BTreeSet};
use wasm_encoder::BlockType;
use wasm_encoder::CodeSection;
use wasm_encoder::EntityType;
use wasm_encoder::ExportKind;
use wasm_encoder::ExportSection;
use wasm_encoder::Function;
use wasm_encoder::FunctionSection;
use wasm_encoder::ImportSection;
use wasm_encoder::Instruction;
use wasm_encoder::MemArg;
use wasm_encoder::MemoryType;
use wasm_encoder::Module;
use wasm_encoder::TypeSection;
use wasm_encoder::ValType;

const Y_PTR_PARAM: u32 = 0;
const P_PTR_PARAM: u32 = 1;
const TIME_PARAM: u32 = 2;
const SEED_PTR_PARAM: u32 = 3;
const OUT_PTR_PARAM: u32 = 4;
const LOCAL_BASE: u32 = 5;
const UNSUPPORTED_TENSOR_OP: &str = "WASM backend does not yet support compact tensor-product ops";

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum MathImport {
    Abs,
    Sin,
    Cos,
    Tan,
    Asin,
    Acos,
    Atan,
    Sinh,
    Cosh,
    Tanh,
    Exp,
    Log,
    Log10,
    Pow,
    Atan2,
}

impl MathImport {
    /// The complete math ABI of every emitted module, in declaration order.
    pub(crate) const ALL: [Self; 15] = [
        Self::Abs,
        Self::Sin,
        Self::Cos,
        Self::Tan,
        Self::Asin,
        Self::Acos,
        Self::Atan,
        Self::Sinh,
        Self::Cosh,
        Self::Tanh,
        Self::Exp,
        Self::Log,
        Self::Log10,
        Self::Pow,
        Self::Atan2,
    ];

    #[cfg(feature = "component-build")]
    pub(crate) fn from_symbol(symbol: &str) -> Option<Self> {
        Self::ALL
            .into_iter()
            .find(|import| import.symbol() == symbol)
    }

    pub(crate) fn symbol(self) -> &'static str {
        match self {
            Self::Abs => "abs",
            Self::Sin => "sin",
            Self::Cos => "cos",
            Self::Tan => "tan",
            Self::Asin => "asin",
            Self::Acos => "acos",
            Self::Atan => "atan",
            Self::Sinh => "sinh",
            Self::Cosh => "cosh",
            Self::Tanh => "tanh",
            Self::Exp => "exp",
            Self::Log => "log",
            Self::Log10 => "log10",
            Self::Pow => "pow",
            Self::Atan2 => "atan2",
        }
    }

    pub(crate) fn is_binary(self) -> bool {
        matches!(self, Self::Pow | Self::Atan2)
    }
}

#[derive(Debug, Clone)]
struct ImportCatalog {
    function_indices: BTreeMap<MathImport, u32>,
    eval_function_index: u32,
    /// Globals the import section declares; a module-defined global
    /// follows them in the global index space.
    imported_globals: u32,
}

pub(super) fn emit_residual_module(rows: &[Vec<LinearOp>]) -> Result<Vec<u8>, String> {
    refuse_wide_tensor_lanes(rows)?;
    let imports = collect_imports(rows)?;
    let max_registers = max_registers(rows)?;

    let mut module = Module::new();
    let type_ids = add_type_section(&mut module);
    let import_catalog = add_import_section(&mut module, &imports, &type_ids);
    add_function_section(&mut module, type_ids.eval_type);
    add_export_section(&mut module, import_catalog.eval_function_index);
    add_code_section(&mut module, rows, max_registers, &import_catalog)?;
    Ok(module.finish())
}

/// Tangent-lane programs carry tensor aggregates wider than the dual layout.
fn refuse_wide_tensor_lanes(rows: &[Vec<LinearOp>]) -> Result<(), String> {
    match rows
        .iter()
        .flatten()
        .find(|op| rumoca_ir_solve::tensor_lanes(op).is_some_and(|lanes| lanes > 2))
    {
        Some(op) => Err(format!(
            "WASM backend supports tensor lanes up to 2; {} carries more",
            op.kind_name()
        )),
        None => Ok(()),
    }
}

#[derive(Debug, Clone, Copy)]
struct TypeIds {
    eval_type: u32,
    unary_type: u32,
    binary_type: u32,
}

fn add_type_section(module: &mut Module) -> TypeIds {
    let mut types = TypeSection::new();
    let eval_type = types.len();
    types.ty().function(
        [
            ValType::I32,
            ValType::I32,
            ValType::F64,
            ValType::I32,
            ValType::I32,
        ],
        [],
    );
    let unary_type = types.len();
    types.ty().function([ValType::F64], [ValType::F64]);
    let binary_type = types.len();
    types
        .ty()
        .function([ValType::F64, ValType::F64], [ValType::F64]);
    module.section(&types);
    TypeIds {
        eval_type,
        unary_type,
        binary_type,
    }
}

fn add_import_section(
    module: &mut Module,
    imports: &[MathImport],
    type_ids: &TypeIds,
) -> ImportCatalog {
    let mut import_section = ImportSection::new();
    import_section.import(
        "env",
        "memory",
        EntityType::Memory(MemoryType {
            minimum: 1,
            maximum: None,
            memory64: false,
            shared: false,
            page_size_log2: None,
        }),
    );
    let mut function_indices = BTreeMap::new();
    for import in imports {
        let type_id = if import.is_binary() {
            type_ids.binary_type
        } else {
            type_ids.unary_type
        };
        let function_index = function_indices.len() as u32;
        import_section.import("env", import.symbol(), EntityType::Function(type_id));
        function_indices.insert(*import, function_index);
    }
    module.section(&import_section);
    ImportCatalog {
        eval_function_index: function_indices.len() as u32,
        function_indices,
        imported_globals: 0,
    }
}

fn add_function_section(module: &mut Module, eval_type: u32) {
    let mut functions = FunctionSection::new();
    functions.function(eval_type);
    module.section(&functions);
}

fn add_export_section(module: &mut Module, eval_function_index: u32) {
    let mut exports = ExportSection::new();
    exports.export("memory", ExportKind::Memory, 0);
    exports.export("eval_residual", ExportKind::Func, eval_function_index);
    module.section(&exports);
}

fn add_code_section(
    module: &mut Module,
    rows: &[Vec<LinearOp>],
    max_registers: usize,
    imports: &ImportCatalog,
) -> Result<(), String> {
    let mut code = CodeSection::new();
    let mut function = Function::new(locals_for_register_count(max_registers)?);
    let mut emitter = BodyEmitter::new(imports, &mut function);
    emitter.emit_rows(rows)?;
    function.instruction(&Instruction::End);
    code.function(&function);
    module.section(&code);
    Ok(())
}

fn locals_for_register_count(max_registers: usize) -> Result<Vec<(u32, ValType)>, String> {
    if max_registers == 0 {
        return Ok(Vec::new());
    }
    let local_count = u32::try_from(max_registers)
        .map_err(|_| "WASM local register count exceeds u32".to_string())?;
    local_count
        .checked_sub(1)
        .and_then(|last_reg| LOCAL_BASE.checked_add(last_reg))
        .ok_or_else(|| "WASM local register index overflow".to_string())?;
    let mut locals = Vec::new();
    locals
        .try_reserve(1)
        .map_err(|_| "WASM local declaration allocation overflow".to_string())?;
    locals.push((local_count, ValType::F64));
    Ok(locals)
}

fn collect_imports(rows: &[Vec<LinearOp>]) -> Result<Vec<MathImport>, String> {
    let mut imports = BTreeSet::new();
    conditional::visit_operations(rows, |op| {
        if let Some(import) = unary_import(op) {
            imports.insert(import);
        }
        if let Some(import) = binary_import(op) {
            imports.insert(import);
        }
        Ok(())
    })?;
    let mut ordered = Vec::new();
    ordered
        .try_reserve(imports.len())
        .map_err(|_| "WASM import list allocation overflow".to_string())?;
    for import in imports {
        ordered.push(import);
    }
    Ok(ordered)
}

fn unary_import(op: &LinearOp) -> Option<MathImport> {
    match op {
        LinearOp::Unary {
            op: UnaryOp::Abs, ..
        } => Some(MathImport::Abs),
        LinearOp::Unary {
            op: UnaryOp::Sin, ..
        } => Some(MathImport::Sin),
        LinearOp::Unary {
            op: UnaryOp::Cos, ..
        } => Some(MathImport::Cos),
        LinearOp::Unary {
            op: UnaryOp::Tan, ..
        } => Some(MathImport::Tan),
        LinearOp::Unary {
            op: UnaryOp::Asin, ..
        } => Some(MathImport::Asin),
        LinearOp::Unary {
            op: UnaryOp::Acos, ..
        } => Some(MathImport::Acos),
        LinearOp::Unary {
            op: UnaryOp::Atan, ..
        } => Some(MathImport::Atan),
        LinearOp::Unary {
            op: UnaryOp::Sinh, ..
        } => Some(MathImport::Sinh),
        LinearOp::Unary {
            op: UnaryOp::Cosh, ..
        } => Some(MathImport::Cosh),
        LinearOp::Unary {
            op: UnaryOp::Tanh, ..
        } => Some(MathImport::Tanh),
        LinearOp::Unary {
            op: UnaryOp::Exp, ..
        } => Some(MathImport::Exp),
        LinearOp::Unary {
            op: UnaryOp::Log, ..
        } => Some(MathImport::Log),
        LinearOp::Unary {
            op: UnaryOp::Log10, ..
        } => Some(MathImport::Log10),
        _ => None,
    }
}

fn binary_import(op: &LinearOp) -> Option<MathImport> {
    match op {
        LinearOp::Binary {
            op: BinaryOp::Pow, ..
        } => Some(MathImport::Pow),
        LinearOp::Binary {
            op: BinaryOp::Atan2,
            ..
        } => Some(MathImport::Atan2),
        _ => None,
    }
}

fn max_registers(rows: &[Vec<LinearOp>]) -> Result<usize, String> {
    tensor::validate_local_tensor_loads(rows)?;
    register_count(rows)
}

fn register_count(rows: &[Vec<LinearOp>]) -> Result<usize, String> {
    rows.iter().try_fold(0usize, |count, row| {
        rumoca_ir_solve::ScalarProgramRegisterFlow::derive(row)
            .map(|flow| count.max(flow.register_count()))
            .map_err(|error| error.to_string())
    })
}

struct BodyEmitter<'a> {
    imports: &'a ImportCatalog,
    function: &'a mut Function,
    next_output_slot: u64,
    arena: Option<arena::ArenaPlan>,
    calls: Option<&'a compute::call_program::layout::CallProgramPlan>,
    register_base: Reg,
    root_program_cursor: usize,
    root_register_layout: Option<std::rc::Rc<arena::register_layout::RegisterLayout>>,
    #[cfg(feature = "diagnostic-root-scalar-locals")]
    diagnostic_scalar_base: Option<u32>,
    region_frame_end: Option<Reg>,
    conditional_region: Option<conditional::Region>,
    gather_faults: Vec<crate::NativeGatherFault>,
    gather_inputs: std::rc::Rc<rumoca_ir_solve::BorrowedParameterGathers>,
    linear_solve_faults: Vec<crate::NativeLinearSolveFault>,
    gather_status_base: Option<u32>,
    kernel_ordinal: usize,
    program_ordinal: usize,
    program_span: Option<rumoca_core::Span>,
    operation_ordinal: usize,
    region_path: Vec<(usize, usize)>,
    /// Copy Integer call cells into their typed output lanes after the call
    /// at this operation of the stage program.
    integer_capture: Vec<IntegerCapture>,
    /// The native stage being emitted, whose issued exact Integer bindings
    /// (SOLVE-C69) its top-level pure calls follow.
    native_stage: Option<&'a rumoca_ir_solve::NativeRefreshAssignmentStage>,
    event_invocations: Option<&'a [crate::typed_call::retained_event::InvocationStorage]>,
    event_stops: &'a [u32],
    private_seed_offset: Option<u32>,
    /// The Y slot holding seed coordinate 0 when the seed is issued in Y.
    seed_slots: Option<usize>,
}

#[derive(Clone, Copy)]
pub(in crate::emit) struct IntegerCapture {
    pub(in crate::emit) operation: usize,
    pub(in crate::emit) cell: u32,
    pub(in crate::emit) lane: u32,
    pub(in crate::emit) count: u32,
}

impl<'a> BodyEmitter<'a> {
    fn new(imports: &'a ImportCatalog, function: &'a mut Function) -> Self {
        Self {
            imports,
            function,
            next_output_slot: 0,
            arena: None,
            calls: None,
            register_base: 0,
            root_program_cursor: 0,
            root_register_layout: None,
            #[cfg(feature = "diagnostic-root-scalar-locals")]
            diagnostic_scalar_base: None,
            region_frame_end: None,
            conditional_region: None,
            gather_faults: Vec::new(),
            gather_inputs: std::rc::Rc::default(),
            linear_solve_faults: Vec::new(),
            gather_status_base: None,
            kernel_ordinal: 0,
            program_ordinal: 0,
            program_span: None,
            operation_ordinal: 0,
            region_path: Vec::new(),
            integer_capture: Vec::new(),
            native_stage: None,
            event_invocations: None,
            event_stops: &[],
            private_seed_offset: None,
            seed_slots: None,
        }
    }

    fn emit_rows(&mut self, rows: &[Vec<LinearOp>]) -> Result<(), String> {
        for row in rows {
            let issued = self.bind_root_program()?;
            let row = issued.as_deref().unwrap_or(row);
            for (index, op) in row.iter().enumerate() {
                self.operation_ordinal = index;
                self.emit_op(op.clone())?;
            }
        }
        Ok(())
    }

    fn emit_op(&mut self, op: LinearOp) -> Result<(), String> {
        if self.gather_inputs.skips(self.operation_ordinal) {
            return Ok(());
        }
        if let Some(result) = self.emit_compact(&op) {
            return result;
        }
        match op {
            LinearOp::Const { dst, value } => self.emit_const(dst, value)?,
            LinearOp::LoadTime { dst } => self.emit_time(dst)?,
            LinearOp::LoadY { dst, index } => self.emit_array_load(dst, index, Y_PTR_PARAM)?,
            LinearOp::LoadP { dst, index } => self.emit_array_load(dst, index, P_PTR_PARAM)?,
            LinearOp::LoadSeed { dst, index } => {
                self.emit_seed_load(dst, index)?;
            }
            LinearOp::LoadIndexedP {
                dst,
                base,
                count,
                index,
            } => self.emit_indexed_load(dst, base, count, index, P_PTR_PARAM)?,
            LinearOp::LoadIndexedSeed {
                dst,
                base,
                count,
                index,
            } => self.emit_indexed_seed_load(dst, base, count, index)?,
            LinearOp::LoadIndexedRegister { .. }
            | LinearOp::LoadIndexedFoldCarried { .. }
            | LinearOp::LoadIndexedFoldCapture { .. }
            | LinearOp::LoadFoldCarried { .. }
            | LinearOp::LoadFoldIndex { .. }
            | LinearOp::LoadFoldCapture { .. }
            | LinearOp::LoadFunctionConditionalCapture { .. }
            | LinearOp::LoadFunctionConditionalCaptureRange { .. }
            | LinearOp::FunctionFold { .. }
            | LinearOp::GuardedFunctionFold { .. }
            | LinearOp::FunctionConditional { .. }
            | LinearOp::StoreOutputFoldTensorUpdate { .. }
            | LinearOp::StoreOutputFunctionFold { .. } => {
                return Err(
                    "WASM backend does not yet support compact function-fold/conditional/tensor ops"
                        .to_string(),
                );
            }
            LinearOp::Move { dst, src } => self.emit_move(dst, src)?,
            LinearOp::LinearSolveComponent { .. } => {
                return Err("WASM backend does not yet support dense linear solve ops".to_string());
            }
            op @ LinearOp::TensorLoad { .. } => self.emit_tensor_load(op)?,
            LinearOp::DotProduct { .. }
            | LinearOp::MatrixMultiply { .. }
            | LinearOp::TensorBinary { .. }
            | LinearOp::TensorIntegerPower { .. }
            | LinearOp::TensorCross { .. }
            | LinearOp::TensorTranspose { .. }
            | LinearOp::TensorConcatenate { .. }
            | LinearOp::TensorUpdate { .. }
            | LinearOp::TensorFill { .. }
            | LinearOp::TensorIdentity { .. } => return Err(UNSUPPORTED_TENSOR_OP.to_string()),
            LinearOp::TableBounds { .. }
            | LinearOp::TableLookup { .. }
            | LinearOp::TableLookupSlope { .. }
            | LinearOp::TableNextEvent { .. } => {
                return Err("WASM backend does not yet support host-backed table ops".to_string());
            }
            LinearOp::RandomInitialState { .. }
            | LinearOp::RandomResult { .. }
            | LinearOp::RandomState { .. }
            | LinearOp::ImpureRandomInit { .. }
            | LinearOp::ImpureRandom { .. }
            | LinearOp::ImpureRandomInteger { .. } => {
                return Err(
                    "WASM backend does not yet support discrete random solve-IR ops".to_string(),
                );
            }
            LinearOp::PureCall { .. }
            | LinearOp::PureCallDirectional { .. }
            | LinearOp::PureCallObservation { .. } => {
                return Err("WASM backend does not yet support typed pure-call ops".to_string());
            }
            LinearOp::Unary { dst, op, arg } => self.emit_unary(dst, op, arg)?,
            LinearOp::Binary { dst, op, lhs, rhs } => self.emit_binary(dst, op, lhs, rhs)?,
            LinearOp::Compare { dst, op, lhs, rhs } => self.emit_compare(dst, op, lhs, rhs)?,
            LinearOp::Select {
                dst,
                cond,
                if_true,
                if_false,
            } => self.emit_select(dst, cond, if_true, if_false)?,
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => self.emit_store_output_range(start, count, stride)?,
            LinearOp::StoreOutput { src } => self.emit_store_output(src)?,
        }
        Ok(())
    }

    fn emit_compact(&mut self, op: &LinearOp) -> Option<Result<(), String>> {
        if self.event_invocations.is_some() && matches!(op, LinearOp::PureCallObservation { .. }) {
            return Some(self.emit_event_observation(op));
        }
        if matches!(op, LinearOp::PureCallObservation { .. }) {
            return Some(Err(
                "WASM backend requires a checked event-action assertion adapter".to_string(),
            ));
        }
        if let LinearOp::LoadIndexedRegister {
            dst,
            base,
            stride,
            dimensions,
            indices,
        } = op
        {
            return Some(self.emit_checked_gather(*dst, *base, *stride, dimensions, indices));
        }
        if self.calls.is_some() && matches!(op, LinearOp::LinearSolveComponent { .. }) {
            return Some(self.emit_dense_linear_solve(op));
        }
        if self.calls.is_some() && matches!(op, LinearOp::PureCallDirectional { .. }) {
            return Some(self.emit_native_directional_call(op));
        }
        if self.calls.is_some() && matches!(op, LinearOp::PureCall { .. }) {
            return Some(self.emit_native_pure_call(op.clone(), None, None));
        }
        if let Some(result) = self.emit_conditional_operation(op) {
            return Some(result);
        }
        if self.arena.is_some() && arena::is_tensor(op) {
            return Some(self.emit_arena_tensor(op.clone()));
        }
        None
    }

    fn emit_const(&mut self, dst: Reg, value: f64) -> Result<(), String> {
        self.push(Instruction::F64Const(value.into()));
        self.set_reg(dst)
    }

    fn emit_move(&mut self, dst: Reg, src: Reg) -> Result<(), String> {
        self.push_reg(src)?;
        self.set_reg(dst)
    }

    fn emit_time(&mut self, dst: Reg) -> Result<(), String> {
        self.push(Instruction::LocalGet(TIME_PARAM));
        self.set_reg(dst)
    }

    fn emit_array_load(&mut self, dst: Reg, index: usize, ptr_param: u32) -> Result<(), String> {
        self.push(Instruction::LocalGet(ptr_param));
        self.push(Instruction::F64Load(memarg_for_index(index)?));
        self.set_reg(dst)
    }

    /// Emit `mem[ptr + 8*(base + clamp(round(index), 0, count-1))]` as an f64
    /// load, matching [`rumoca_ir_solve::resolve_indexed_slot`]: round the
    /// Resolve a synthetic slot coordinate, then read its checked input range.
    fn emit_indexed_load(
        &mut self,
        dst: Reg,
        base: usize,
        count: usize,
        index: Reg,
        ptr_param: u32,
    ) -> Result<(), String> {
        self.emit_synthetic_index_slot(index, count)?;
        self.push(Instruction::I32Const(8));
        self.push(Instruction::I32Mul);
        self.push(Instruction::LocalGet(ptr_param));
        self.push(Instruction::I32Add);
        self.push(Instruction::F64Load(memarg_for_index(base)?));
        self.set_reg(dst)?;
        Ok(())
    }

    fn emit_unary(&mut self, dst: Reg, op: UnaryOp, arg: Reg) -> Result<(), String> {
        match op {
            UnaryOp::Not => {
                self.push_reg(arg)?;
                self.push(Instruction::F64Const(0.0f64.into()));
                self.push(Instruction::F64Eq);
                self.push(Instruction::F64ConvertI32S);
            }
            UnaryOp::Neg => {
                self.push_reg(arg)?;
                self.push(Instruction::F64Neg);
            }
            UnaryOp::Sqrt => {
                self.push_reg(arg)?;
                self.push(Instruction::F64Sqrt);
            }
            UnaryOp::Floor => {
                self.push_reg(arg)?;
                self.push(Instruction::F64Floor);
            }
            UnaryOp::Ceil => {
                self.push_reg(arg)?;
                self.push(Instruction::F64Ceil);
            }
            UnaryOp::Trunc => {
                self.push_reg(arg)?;
                self.push(Instruction::F64Trunc);
            }
            UnaryOp::Sign => self.emit_sign(arg)?,
            UnaryOp::Abs
            | UnaryOp::Sin
            | UnaryOp::Cos
            | UnaryOp::Tan
            | UnaryOp::Asin
            | UnaryOp::Acos
            | UnaryOp::Atan
            | UnaryOp::Sinh
            | UnaryOp::Cosh
            | UnaryOp::Tanh
            | UnaryOp::Exp
            | UnaryOp::Log
            | UnaryOp::Log10 => {
                let import = unary_import(&LinearOp::Unary { dst, op, arg })
                    .ok_or_else(|| format!("unsupported unary op import mapping: {op:?}"))?;
                self.push_reg(arg)?;
                self.call_import(import)?;
            }
        }
        self.set_reg(dst)?;
        Ok(())
    }

    fn emit_sign(&mut self, arg: Reg) -> Result<(), String> {
        // Match rumoca_core::modelica_sign: both signed zeros and NaN yield +0.
        self.push(Instruction::F64Const(1.0f64.into()));
        self.push(Instruction::F64Const((-1.0f64).into()));
        self.push(Instruction::F64Const(0.0f64.into()));
        self.push_reg(arg)?;
        self.push(Instruction::F64Const(0.0f64.into()));
        self.push(Instruction::F64Lt);
        self.push(Instruction::Select);
        self.push_reg(arg)?;
        self.push(Instruction::F64Const(0.0f64.into()));
        self.push(Instruction::F64Gt);
        self.push(Instruction::Select);
        Ok(())
    }

    fn emit_binary(&mut self, dst: Reg, op: BinaryOp, lhs: Reg, rhs: Reg) -> Result<(), String> {
        match op {
            BinaryOp::Add => self.emit_arith2(lhs, rhs, Instruction::F64Add)?,
            BinaryOp::Sub => self.emit_arith2(lhs, rhs, Instruction::F64Sub)?,
            BinaryOp::Mul => self.emit_arith2(lhs, rhs, Instruction::F64Mul)?,
            BinaryOp::Div => self.emit_arith2(lhs, rhs, Instruction::F64Div)?,
            BinaryOp::Min => self.emit_extremum(lhs, rhs, true)?,
            BinaryOp::Max => self.emit_extremum(lhs, rhs, false)?,
            BinaryOp::And => self.emit_logic2(lhs, rhs, true)?,
            BinaryOp::Or => self.emit_logic2(lhs, rhs, false)?,
            BinaryOp::Pow | BinaryOp::Atan2 => {
                let import = binary_import(&LinearOp::Binary { dst, op, lhs, rhs })
                    .ok_or_else(|| format!("unsupported binary op import mapping: {op:?}"))?;
                self.push_reg(lhs)?;
                self.push_reg(rhs)?;
                self.call_import(import)?;
            }
        }
        self.set_reg(dst)?;
        Ok(())
    }

    fn emit_arith2(&mut self, lhs: Reg, rhs: Reg, op: Instruction<'static>) -> Result<(), String> {
        self.push_reg(lhs)?;
        self.push_reg(rhs)?;
        self.push(op);
        Ok(())
    }

    fn emit_extremum(&mut self, lhs: Reg, rhs: Reg, is_min: bool) -> Result<(), String> {
        // `rumoca_ir_solve::real_extremum`: suppress a single NaN.
        // Read through push_reg so scalar locals and private arenas agree.
        self.emit_is_nan(lhs)?;
        self.emit_is_nan(rhs)?;
        self.push(Instruction::I32And);
        self.push(Instruction::If(BlockType::Result(ValType::F64)));
        self.emit_arith2(lhs, rhs, Instruction::F64Add)?;
        self.push(Instruction::Else);
        self.push_reg(lhs)?;
        self.push_reg(rhs)?;
        self.emit_arith2(
            lhs,
            rhs,
            if is_min {
                Instruction::F64Lt
            } else {
                Instruction::F64Gt
            },
        )?;
        self.emit_is_nan(rhs)?;
        self.push(Instruction::I32Or);
        // Equal operands select rhs, within the canonical signed-zero tie contract.
        self.push(Instruction::Select);
        self.push(Instruction::End);
        Ok(())
    }

    fn emit_is_nan(&mut self, arg: Reg) -> Result<(), String> {
        self.emit_arith2(arg, arg, Instruction::F64Ne)
    }

    fn emit_logic2(&mut self, lhs: Reg, rhs: Reg, is_and: bool) -> Result<(), String> {
        self.push_reg(lhs)?;
        self.push(Instruction::F64Const(0.0f64.into()));
        self.push(Instruction::F64Ne);
        self.push_reg(rhs)?;
        self.push(Instruction::F64Const(0.0f64.into()));
        self.push(Instruction::F64Ne);
        if is_and {
            self.push(Instruction::I32And);
        } else {
            self.push(Instruction::I32Or);
        }
        self.push(Instruction::F64ConvertI32S);
        Ok(())
    }

    fn emit_compare(&mut self, dst: Reg, op: CompareOp, lhs: Reg, rhs: Reg) -> Result<(), String> {
        self.push_reg(lhs)?;
        self.push_reg(rhs)?;
        self.push(match op {
            CompareOp::Lt => Instruction::F64Lt,
            CompareOp::Le => Instruction::F64Le,
            CompareOp::Gt => Instruction::F64Gt,
            CompareOp::Ge => Instruction::F64Ge,
            CompareOp::Eq => Instruction::F64Eq,
            CompareOp::Ne => Instruction::F64Ne,
        });
        self.push(Instruction::F64ConvertI32S);
        self.set_reg(dst)?;
        Ok(())
    }

    fn emit_select(
        &mut self,
        dst: Reg,
        cond: Reg,
        if_true: Reg,
        if_false: Reg,
    ) -> Result<(), String> {
        self.push_reg(cond)?;
        self.push(Instruction::F64Const(0.0f64.into()));
        self.push(Instruction::F64Ne);
        self.push(Instruction::If(BlockType::Result(ValType::F64)));
        self.push_reg(if_true)?;
        self.push(Instruction::Else);
        self.push_reg(if_false)?;
        self.push(Instruction::End);
        self.set_reg(dst)?;
        Ok(())
    }

    fn emit_store_output(&mut self, src: Reg) -> Result<(), String> {
        if self.conditional_region.is_some() {
            return self.emit_conditional_output(src);
        }
        let offset = self
            .next_output_slot
            .checked_mul(8)
            .ok_or_else(|| "output slot byte offset overflow".to_string())?;
        self.push(Instruction::LocalGet(OUT_PTR_PARAM));
        self.push_reg(src)?;
        self.push(Instruction::F64Store(MemArg {
            offset,
            align: 3,
            memory_index: 0,
        }));
        self.next_output_slot = self
            .next_output_slot
            .checked_add(1)
            .ok_or_else(|| "output slot overflow".to_string())?;
        Ok(())
    }

    fn emit_store_output_range(
        &mut self,
        start: Reg,
        count: usize,
        stride: usize,
    ) -> Result<(), String> {
        for ordinal in 0..count {
            let offset = ordinal
                .checked_mul(stride)
                .ok_or_else(|| "output register range overflow".to_string())?;
            let offset =
                Reg::try_from(offset).map_err(|_| "output register range overflow".to_string())?;
            let src = start
                .checked_add(offset)
                .ok_or_else(|| "output register range overflow".to_string())?;
            self.emit_store_output(src)?;
        }
        Ok(())
    }

    fn call_import(&mut self, import: MathImport) -> Result<(), String> {
        let index = self
            .imports
            .function_indices
            .get(&import)
            .copied()
            .ok_or_else(|| format!("missing imported function index: {}", import.symbol()))?;
        self.push(Instruction::Call(index));
        Ok(())
    }

    fn push(&mut self, instruction: Instruction<'_>) {
        self.function.instruction(&instruction);
    }

    fn push_reg(&mut self, reg: Reg) -> Result<(), String> {
        #[cfg(feature = "diagnostic-root-scalar-locals")]
        if let Some(local) = self.diagnostic_scalar_local(reg)? {
            self.push(Instruction::LocalGet(local));
            return Ok(());
        }
        if self.arena.is_some() {
            self.push_arena_address(reg, None, 0)?;
            self.push(Instruction::F64Load(arena::memarg()));
        } else {
            self.push(Instruction::LocalGet(local_for_reg(reg)?));
        }
        Ok(())
    }

    fn set_reg(&mut self, reg: Reg) -> Result<(), String> {
        #[cfg(feature = "diagnostic-root-scalar-locals")]
        if let Some(local) = self.diagnostic_scalar_local(reg)? {
            self.push(Instruction::LocalSet(local));
            return Ok(());
        }
        if self.arena.is_some() {
            self.push(Instruction::LocalSet(LOCAL_BASE));
            self.push_arena_address(reg, None, 0)?;
            self.push(Instruction::LocalGet(LOCAL_BASE));
            self.push(Instruction::F64Store(arena::memarg()));
        } else {
            self.push(Instruction::LocalSet(local_for_reg(reg)?));
        }
        Ok(())
    }

    #[cfg(feature = "diagnostic-root-scalar-locals")]
    fn diagnostic_scalar_local(&self, register: Reg) -> Result<Option<u32>, String> {
        if self.conditional_region.is_some() || self.register_base != 0 {
            return Ok(None);
        }
        let Some(base) = self.diagnostic_scalar_base else {
            return Ok(None);
        };
        self.root_register_layout
            .as_ref()
            .and_then(|layout| layout.scalar_local_slot(register))
            .map(|slot| {
                base.checked_add(slot)
                    .ok_or_else(|| "diagnostic scalar local index overflow".into())
            })
            .transpose()
    }
}

fn memarg_for_index(index: usize) -> Result<MemArg, String> {
    let offset = (index as u64)
        .checked_mul(8)
        .ok_or_else(|| "memory offset overflow".to_string())?;
    Ok(MemArg {
        offset,
        align: 3,
        memory_index: 0,
    })
}

fn local_for_reg(reg: Reg) -> Result<u32, String> {
    LOCAL_BASE
        .checked_add(reg)
        .ok_or_else(|| format!("WASM local register index overflow for r{reg}"))
}

/// Declare and export the trial-fault global a value-form helper's failed
/// check writes, when `records`, and return its index: the first global the
/// module defines, after the ones `imports` declares. The helper bodies are
/// compiled before the import section is written, against
/// [`TRIAL_FAULT_GLOBAL`](crate::typed_call::TRIAL_FAULT_GLOBAL), so a module
/// whose imports would move the global is refused here rather than emitted
/// with bodies writing a different global than the one exported.
fn add_trial_fault_global(
    module: &mut Module,
    exports: &mut ExportSection,
    imports: &ImportCatalog,
    records: bool,
) -> Result<Option<u32>, String> {
    if !records {
        return Ok(None);
    }
    let index = imports.imported_globals;
    if index != crate::typed_call::TRIAL_FAULT_GLOBAL {
        return Err(format!(
            "WASM trial-fault global would be global {index}, but the helper bodies write global {}",
            crate::typed_call::TRIAL_FAULT_GLOBAL
        ));
    }
    let mut globals = wasm_encoder::GlobalSection::new();
    globals.global(
        wasm_encoder::GlobalType {
            val_type: ValType::I64,
            mutable: true,
            shared: false,
        },
        &wasm_encoder::ConstExpr::i64_const(0),
    );
    module.section(&globals);
    exports.export(
        crate::typed_call::TRIAL_FAULT_EXPORT,
        ExportKind::Global,
        index,
    );
    Ok(Some(index))
}
