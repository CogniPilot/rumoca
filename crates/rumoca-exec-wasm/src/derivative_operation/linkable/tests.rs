use super::*;
use crate::compile_fmi_derivative_operation_wasm;
use wasm_encoder::{
    CodeSection, EntityType, Function, FunctionSection, Instruction, TypeSection, ValType,
};

#[test]
fn component_linker_resolves_the_complete_derivative_and_requires_its_value_provider() {
    let mut session = rumoca_compile::Session::default();
    session
        .add_document(
            "LinkRate.mo",
            "model LinkRate Real x(start=1,fixed=true); equation der(x)=-x+time; end LinkRate;",
        )
        .unwrap();
    let compiled = session.compile_model("LinkRate").unwrap();
    let component =
        rumoca_phase_solve::fmi::lower_to_fmi_component(&compiled.dae, &Default::default())
            .unwrap();
    let root = component.runtime_view().retain_assertion_root();
    let operation = root
        .try_derivative_operation()
        .unwrap()
        .try_causal_operation()
        .unwrap();
    let emitted = compile_fmi_derivative_operation_wasm(&operation)
        .unwrap()
        .into_linkable()
        .unwrap();
    assert_eq!(
        emitted.helpers().map(|(name, _)| name).collect::<Vec<_>>(),
        [VALUES]
    );

    let link = |with_values| {
        let mut linker = wit_component::Linker::default()
            .validate(true)
            .stub_missing_functions(false)
            .use_built_in_libdl(false)
            .library("control", emitted.control(), false)?;
        if with_values {
            for (name, bytes) in emitted.helpers() {
                linker = linker.library(name, bytes, false)?;
            }
        }
        linker.library("test-runtime", &runtime(), false)?.encode()
    };
    link(true).unwrap();
    let error = format!("{:#}", link(false).unwrap_err());
    assert!(error.contains(VALUES), "{error}");
}

fn runtime() -> Vec<u8> {
    let mut core = Module::new();
    let mut types = TypeSection::new();
    let arg = ValType::I32;
    types.ty().function(
        [arg, arg, ValType::F64, arg, arg, arg, arg, arg, arg],
        [arg],
    );
    types.ty().function([], [arg]);
    core.section(&types);
    let mut imports = ImportSection::new();
    imports.import("env", "eval_derivatives", EntityType::Function(0));
    core.section(&imports);
    let mut functions = FunctionSection::new();
    functions.function(1);
    core.section(&functions);
    let mut exports = ExportSection::new();
    exports.export("call-entry", ExportKind::Func, 1);
    core.section(&exports);
    let mut invoke = Function::new([]);
    for instruction in [
        Instruction::I32Const(64),
        Instruction::I32Const(80),
        Instruction::F64Const(0.5.into()),
        Instruction::I32Const(96),
        Instruction::I32Const(112),
        Instruction::I32Const(0),
        Instruction::I32Const(0),
        Instruction::I32Const(0),
        Instruction::I32Const(0),
        Instruction::Call(0),
        Instruction::End,
    ] {
        invoke.instruction(&instruction);
    }
    let mut code = CodeSection::new();
    code.function(&invoke);
    core.section(&code);

    let mut bytes = core.finish();
    let mut resolve = wit_parser::Resolve::default();
    let package = resolve
        .push_str(
            "link.wit",
            "package rumoca:link-rate; world probe { export call-entry: func() -> u32; }",
        )
        .unwrap();
    let world = resolve.select_world(&[package], Some("probe")).unwrap();
    wit_component::embed_component_metadata(
        &mut bytes,
        &resolve,
        world,
        wit_component::StringEncoding::UTF8,
    )
    .unwrap();
    bytes
}
