//! An exact schedule can link several independent owners into one segment.
use super::*;
use wasm_encoder as enc;
use wasmi::{Engine, Linker, Module, Store};

fn owners(repeated: bool) -> (solve::SolvePureCallTable, Vec<solve::SolvePureCallSite>) {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::Integer(
        solve::SolveIntegerDomain::FULL,
    ));
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
    let span = Span::from_offsets(SourceId::from_source_name("literals.mo"), 0, 1);
    let mut table = solve::SolvePureCallTable::builder(arithmetic);
    let mut sites = Vec::new();
    for (id, number) in [(1, -0.0), (2, 3.25)] {
        let owner = table
            .add_owner(
                solve::SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap()),
                vec![integer.clone()],
                vec![solve::SolvePureCallOutput::result(real.clone())],
                span,
                |b, inputs, outputs| {
                    let index = b.load(inputs[0], span)?;
                    let value = b.constant(solve::SolveValue::real(arithmetic, number), span)?;
                    let other = b.constant(solve::SolveValue::real(arithmetic, -7.0), span)?;
                    let first =
                        b.constant(solve::SolveValue::integer(arithmetic, 1).unwrap(), span)?;
                    let mut row = [value; 32];
                    row[11] = other;
                    let mut rows = [b.concatenate(1, &row, span)?; 32];
                    let distinct_rows = if repeated { 1 } else { rows.len() };
                    for i in 1..distinct_rows {
                        row[i] = other;
                        rows[i] = b.concatenate(1, &row, span)?;
                    }
                    let array = b.concatenate(0, &rows, span)?;
                    let y = b.select_element(array, &[first, index], other, span)?;
                    b.store(outputs[0], y, span)
                },
            )
            .unwrap();
        sites.push(table.call_site(owner).unwrap());
    }
    (table.finish(), sites)
}

fn module(
    helpers: &ProgramHelpers,
    sites: &[solve::SolvePureCallSite],
    bodies: &[enc::Function],
    bytes: &[u8],
) -> Vec<u8> {
    let mut module = enc::Module::new();
    let mut types = enc::TypeSection::new();
    types
        .ty()
        .function([enc::ValType::I32; 3], [enc::ValType::I32]);
    let mut functions = enc::FunctionSection::new();
    let mut code = enc::CodeSection::new();
    for body in bodies {
        functions.function(0);
        code.function(body);
    }
    let mut memory = enc::MemorySection::new();
    memory.memory(enc::MemoryType {
        minimum: 1,
        maximum: None,
        memory64: false,
        shared: false,
        page_size_log2: None,
    });
    let mut exports = enc::ExportSection::new();
    exports.export("memory", enc::ExportKind::Memory, 0);
    for (i, site) in sites.iter().enumerate() {
        exports.export(
            &i.to_string(),
            enc::ExportKind::Func,
            helpers.layout(site).unwrap().function,
        );
    }
    module.section(&types);
    module.section(&functions);
    module.section(&memory);
    module.section(&exports);
    crate::typed_call::literals::add_code(&mut module, &code, bytes);
    module.finish()
}

#[test]
fn helpers_restore_their_own_literal_bytes_on_every_call() {
    check_owners(false, 2 * 32 * 32 * 8);
}

#[test]
fn compact_repetition_initializes_only_the_row() {
    check_owners(true, 2 * 32 * 8);
}

fn check_owners(repeated: bool, size: usize) {
    let (table, sites) = owners(repeated);
    let mut helpers = ProgramHelpers::new(&table, &sites).unwrap();
    helpers.relocate(&[]).unwrap();
    let mut bytes = Vec::new();
    let (bodies, _) = helpers
        .compile_bodies(&table, 1 << 20, Some(&mut bytes))
        .unwrap();
    assert_eq!(bytes.len(), size);
    let engine = Engine::default();
    let wasm = module(&helpers, &sites, &bodies, &bytes);
    let module = Module::new(&engine, &wasm[..]).unwrap();
    let mut store = Store::new(&engine, ());
    let instance = Linker::new(&engine)
        .instantiate(&mut store, &module)
        .unwrap()
        .start(&mut store)
        .unwrap();
    let memory = instance.get_memory(&store, "memory").unwrap();
    for (i, index, expected) in [
        (0, 1_i64, -0.0_f64),
        (1, 4, 3.25),
        (0, 12, -7.0),
        (1, 8, 3.25),
    ] {
        let layout = helpers.layout(&sites[i]).unwrap();
        let function = instance
            .get_typed_func::<(i32, i32, i32), i32>(&store, &i.to_string())
            .unwrap();
        memory.data_mut(&mut store).fill(0x55);
        memory.write(&mut store, 0, &index.to_le_bytes()).unwrap();
        assert_eq!(function.call(&mut store, (0, 16, 32)).unwrap(), 0);
        let output = if layout.abi.outputs_in_scratch {
            32 + layout.abi.outputs[0].offset
        } else {
            16
        };
        let mut result = [0; 8];
        memory.read(&store, output as usize, &mut result).unwrap();
        assert_eq!(result, expected.to_le_bytes());
    }
}
