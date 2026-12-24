//! Core linkage for the emitted continuous-state derivative and its helpers.

use super::{CompiledFmiDerivativeOperationWasm, WasmCompileError};
use crate::typed_call::TRIAL_FAULT_EXPORT;
use wasm_encoder::{
    EntityType, ExportKind, ExportSection, ImportSection, MemoryType, Module, RawSection,
};
use wasmparser::{ExternalKind, Parser, Payload, TypeRef, Validator};

#[cfg(test)]
mod tests;

const STATIC: &str = "rumoca_fmi_derivative_static_refresh";
const DYNAMIC: &str = "rumoca_fmi_derivative_dynamic_refresh";
const VALUES: &str = "rumoca_fmi_derivative_values";
const KINEMATIC: &str = "rumoca_fmi_derivative_kinematic_values";

/// The original checked derivative emission and its core-library linkage view.
/// The linked parts still require a shared memory owner and an FMI resource.
pub struct LinkableFmiDerivativeOperationWasm {
    original: CompiledFmiDerivativeOperationWasm,
    control: Vec<u8>,
    helpers: Vec<(&'static str, Vec<u8>)>,
}

impl LinkableFmiDerivativeOperationWasm {
    pub fn original(&self) -> &CompiledFmiDerivativeOperationWasm {
        &self.original
    }

    pub fn control(&self) -> &[u8] {
        &self.control
    }

    pub fn helpers(&self) -> impl Iterator<Item = (&'static str, &[u8])> {
        self.helpers
            .iter()
            .map(|(name, bytes)| (*name, bytes.as_slice()))
    }
}

impl CompiledFmiDerivativeOperationWasm {
    /// Give each helper its own `env` symbol for static linkage. Only the
    /// import/export boundaries change. The code, memory and fault globals
    /// remain the original emission.
    pub fn into_linkable(self) -> Result<LinkableFmiDerivativeOperationWasm, WasmCompileError> {
        let helpers = [
            (STATIC, self.static_program(), "eval_assignments"),
            (DYNAMIC, self.dynamic_program(), "eval_assignments"),
            (VALUES, Some(self.values()), "eval_values"),
            (KINEMATIC, self.kinematic(), "eval_values"),
        ]
        .into_iter()
        .filter_map(|(name, program, entry)| program.map(|program| (name, program, entry)))
        .map(|(name, program, entry)| {
            refine(program.module_bytes(), Library::Helper { name, entry })
                .map(|bytes| (name, bytes))
        })
        .collect::<Result<_, _>>()?;
        let control = refine(self.module_bytes(), Library::Control)?;
        Ok(LinkableFmiDerivativeOperationWasm {
            original: self,
            control,
            helpers,
        })
    }
}

#[derive(Clone, Copy)]
enum Library {
    Control,
    Helper {
        name: &'static str,
        entry: &'static str,
    },
}

fn refine(bytes: &[u8], library: Library) -> Result<Vec<u8>, WasmCompileError> {
    let mut module = Module::new();
    for payload in Parser::new(0).parse_all(bytes) {
        let payload = payload.map_err(linkage_error)?;
        match payload {
            Payload::ImportSection(imports) if matches!(library, Library::Control) => {
                module.section(&control_imports(imports)?);
            }
            Payload::ExportSection(exports) => {
                module.section(&linkage_exports(exports, library)?);
            }
            other => {
                if let Some((id, range)) = other.as_section() {
                    module.section(&RawSection {
                        id,
                        data: &bytes[range],
                    });
                }
            }
        }
    }
    let bytes = module.finish();
    Validator::new()
        .validate_all(&bytes)
        .map_err(linkage_error)?;
    Ok(bytes)
}

fn control_imports(
    reader: wasmparser::ImportSectionReader<'_>,
) -> Result<ImportSection, WasmCompileError> {
    let mut imports = ImportSection::new();
    for import in reader {
        let import = import.map_err(linkage_error)?;
        let (name, kind) = match (import.module, import.name, import.ty) {
            ("env", "memory", TypeRef::Memory(memory)) if !memory.shared && !memory.memory64 => (
                "memory",
                EntityType::Memory(MemoryType {
                    minimum: memory.initial,
                    maximum: memory.maximum,
                    memory64: false,
                    shared: false,
                    page_size_log2: memory.page_size_log2,
                }),
            ),
            ("operation", "static_refresh", TypeRef::Func(index)) => {
                (STATIC, EntityType::Function(index))
            }
            ("operation", "dynamic_refresh", TypeRef::Func(index)) => {
                (DYNAMIC, EntityType::Function(index))
            }
            ("operation", "values", TypeRef::Func(index)) => (VALUES, EntityType::Function(index)),
            ("operation", "kinematic_values", TypeRef::Func(index)) => {
                (KINEMATIC, EntityType::Function(index))
            }
            _ => return Err(linkage_error("unexpected control import")),
        };
        imports.import("env", name, kind);
    }
    Ok(imports)
}

fn linkage_exports(
    reader: wasmparser::ExportSectionReader<'_>,
    library: Library,
) -> Result<ExportSection, WasmCompileError> {
    let mut exports = ExportSection::new();
    for export in reader {
        let export = export.map_err(linkage_error)?;
        let kind = match (export.name, export.kind, export.index) {
            ("memory", ExternalKind::Memory, 0) => continue,
            _ => export.kind,
        };
        match (library, export.name, kind) {
            (Library::Control, "eval_derivatives" | "eval_kinematic", ExternalKind::Func) => {
                exports.export(export.name, ExportKind::Func, export.index);
            }
            (Library::Helper { name, entry }, original, ExternalKind::Func)
                if entry == original =>
            {
                exports.export(name, ExportKind::Func, export.index);
            }
            (Library::Helper { name, .. }, TRIAL_FAULT_EXPORT, ExternalKind::Global) => {
                exports.export(
                    &format!("{name}_trial_fault"),
                    ExportKind::Global,
                    export.index,
                );
            }
            _ => return Err(linkage_error("unexpected derivative library export")),
        }
    }
    Ok(exports)
}

fn linkage_error(error: impl std::fmt::Display) -> WasmCompileError {
    WasmCompileError::Backend(format!("link continuous-state derivative: {error}"))
}
