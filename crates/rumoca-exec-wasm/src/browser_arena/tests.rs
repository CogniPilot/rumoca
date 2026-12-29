use super::*;
use wasm_encoder::{
    CodeSection, DataSection, ExportKind, ExportSection, Function, FunctionSection, ImportSection,
    Instruction, MemArg, MemorySection, Section, StartSection, TypeSection, ValType,
};
use wasmi::{Engine, Linker, Memory, MemoryType as HostMemoryType, Store, TypedFunc};

fn fixture(start: bool, export_arena: bool, pages: u64) -> Vec<u8> {
    let memory = |minimum| MemoryType {
        minimum,
        maximum: Some(minimum),
        memory64: false,
        shared: false,
        page_size_log2: None,
    };
    let mut module = Module::new();
    let mut types = TypeSection::new();
    types.ty().function([], [ValType::I64]);
    types.ty().function([], []);
    module.section(&types);
    let mut imports = ImportSection::new();
    imports.import("env", "memory", EntityType::Memory(memory(1)));
    module.section(&imports);
    let mut functions = FunctionSection::new();
    functions.function(0);
    functions.function(1);
    module.section(&functions);
    let mut memories = MemorySection::new();
    memories.memory(memory(pages));
    module.section(&memories);
    let mut exports = ExportSection::new();
    exports.export("run", ExportKind::Func, 0);
    if export_arena {
        exports.export("scratch", ExportKind::Memory, 1);
    }
    module.section(&exports);
    if start {
        module.section(&StartSection { function_index: 1 });
    }
    let mut code = CodeSection::new();
    let mut run = Function::new([]);
    let lane = MemArg {
        align: 3,
        offset: 0,
        memory_index: 1,
    };
    run.instruction(&Instruction::I32Const(0));
    run.instruction(&Instruction::I64Const(101));
    run.instruction(&Instruction::I64Store(lane));
    run.instruction(&Instruction::I32Const(0));
    run.instruction(&Instruction::I64Load(lane));
    run.instruction(&Instruction::End);
    code.function(&run);
    let mut initializer = Function::new([]);
    initializer.instruction(&Instruction::End);
    code.function(&initializer);
    module.section(&code);
    module.finish()
}

fn code(bytes: &[u8]) -> &[u8] {
    Parser::new(0)
        .parse_all(bytes)
        .find_map(|payload| match payload.unwrap() {
            Payload::CodeSectionStart { range, .. } => Some(&bytes[range]),
            _ => None,
        })
        .unwrap()
}

#[test]
fn issued_code_runs_with_the_same_register_indices_and_capacity() {
    let original = fixture(false, false, 2);
    let linked = link_arena(&original).unwrap().unwrap();
    assert_eq!(linked.pages, 2);
    assert_eq!(code(&original), code(&linked.bytes));
    let engine = Engine::default();
    let mut store = Store::new(&engine, ());
    let public = Memory::new(&mut store, HostMemoryType::new(1, Some(1))).unwrap();
    let private = Memory::new(&mut store, HostMemoryType::new(2, Some(2))).unwrap();
    let mut linker = Linker::new(&engine);
    linker.define("env", "memory", public).unwrap();
    linker.define("env", ARENA_IMPORT, private).unwrap();
    let load = |bytes: &[u8], store: &mut Store<()>| -> TypedFunc<(), i64> {
        let module = wasmi::Module::new(&engine, bytes).unwrap();
        linker
            .instantiate(&mut *store, &module)
            .unwrap()
            .start(&mut *store)
            .unwrap()
            .get_typed_func(&*store, "run")
            .unwrap()
    };
    let portable = load(&original, &mut store);
    let first = load(&linked.bytes, &mut store);
    let second = load(&linked.bytes, &mut store);
    assert_eq!(portable.call(&mut store, ()).unwrap(), 101);
    for entry in [first, second, first] {
        private.write(&mut store, 0, &[0xff; 8]).unwrap();
        assert_eq!(entry.call(&mut store, ()).unwrap(), 101);
        let mut observed = [0; 8];
        private.read(&store, 0, &mut observed).unwrap();
        assert_eq!(i64::from_le_bytes(observed), 101);
        public.read(&store, 0, &mut observed).unwrap();
        assert_eq!(observed, [0; 8]);
    }
}

#[test]
fn instance_lifetime_memory_does_not_qualify_as_scratch() {
    assert!(link_arena(&fixture(true, false, 1)).unwrap().is_none());
    assert!(link_arena(&fixture(false, true, 1)).unwrap().is_none());
    assert!(link_arena(&fixture(false, false, 0)).unwrap().is_none());

    let mut initialized = fixture(false, false, 1);
    let mut data = DataSection::new();
    data.active(1, &wasm_encoder::ConstExpr::i32_const(0), [1]);
    initialized.push(data.id());
    data.encode(&mut initialized);
    assert!(link_arena(&initialized).unwrap().is_none());
}

#[test]
fn passive_literal_tables_keep_their_bytes_and_share_scratch() {
    let mut module = fixture(false, false, 1);
    let mut data = DataSection::new();
    data.passive([9, 1, 4]);
    module.push(data.id());
    data.encode(&mut module);
    let linked = link_arena(&module).unwrap().unwrap();
    wasmparser::Validator::new()
        .validate_all(&linked.bytes)
        .unwrap();
    assert_eq!(linked.pages, 1);
    assert_eq!(code(&linked.bytes), code(&module));
    assert!(linked.bytes.ends_with(&[9, 1, 4]));
}
