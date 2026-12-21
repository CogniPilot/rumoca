use super::{
    QUEUE_ROUND, SINGLE_PASS_VALUE_LIMIT, compile_bytes, define_function, single_pass_for,
    uses_single_pass,
};
use crate::compiler_cache::{NativeCompilationCache, current, reuse_within_build};
use crate::emit::host_runtime::host_jit_builder;
use crate::emit::owned_jit_module::OwnedJitModule;
use cranelift_codegen::ir::{AbiParam, InstBuilder, MemFlags, StackSlotData, StackSlotKind, types};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_jit::JITModule;
use cranelift_module::{FuncId, Linkage, Module};
use std::num::NonZeroUsize;

fn host_module() -> OwnedJitModule {
    OwnedJitModule::new(JITModule::new(
        host_jit_builder().expect("host JIT configuration"),
    ))
}

#[test]
fn the_allocator_switches_at_the_value_limit() {
    assert!(uses_single_pass(SINGLE_PASS_VALUE_LIMIT));
    assert!(!uses_single_pass(SINGLE_PASS_VALUE_LIMIT + 1));
}

#[test]
fn every_host_frame_beyond_the_guard_page_is_probed_inline() {
    let module = host_module();
    let flags = module.isa().flags();
    assert!(flags.enable_probestack());
    assert_eq!(
        flags.probestack_strategy(),
        cranelift_codegen::settings::ProbestackStrategy::Inline
    );
    assert_eq!(flags.probestack_size_log2(), 12);
}

/// `() -> f64` summing `count` distinct constants in reverse definition
/// order, so every constant stays live until the sum reaches it; declared in
/// `module` as `name` and built in the returned context.
fn live_values_function(
    module: &mut OwnedJitModule,
    name: &str,
    count: u32,
) -> (FuncId, cranelift_codegen::Context) {
    let mut context = module.make_context();
    context
        .func
        .signature
        .returns
        .push(AbiParam::new(types::F64));
    let function = module
        .declare_function(name, Linkage::Local, &context.func.signature)
        .expect("declare live-value function");
    let mut frontend = FunctionBuilderContext::new();
    {
        let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
        let entry = builder.create_block();
        builder.switch_to_block(entry);
        builder.seal_block(entry);
        let values = (1..=count)
            .map(|index| builder.ins().f64const(f64::from(index) * 0.5))
            .collect::<Vec<_>>();
        let sum = values
            .iter()
            .rev()
            .copied()
            .reduce(|sum, value| builder.ins().fadd(sum, value))
            .expect("at least one value");
        builder.ins().return_(&[sum]);
        builder.finalize();
    }
    (function, context)
}

/// The sum `live_values_function` computes, in its order.
fn expected_live_values_sum(count: u32) -> f64 {
    (1..=count)
        .rev()
        .map(|index| f64::from(index) * 0.5)
        .reduce(|sum, value| sum + value)
        .unwrap()
}

/// Call a finalized `() -> f64` function of `module`.
fn call_f64(module: &OwnedJitModule, function: FuncId) -> f64 {
    // SAFETY: the function takes no arguments and returns one f64; the module
    // owns its code until after the call.
    let call: extern "C" fn() -> f64 =
        unsafe { std::mem::transmute(module.get_finalized_function(function)) };
    call()
}

fn live_values_sum(count: u32) -> (f64, usize) {
    let mut module = host_module();
    let (function, mut context) = live_values_function(&mut module, "live_values", count);
    let values = context.func.dfg.num_values();
    define_function(&mut *module, function, &mut context).expect("define live-value function");
    module.finalize_definitions().expect("finalize");
    (call_f64(&module, function), values)
}

#[test]
fn single_pass_and_backtracking_functions_compute_the_same_sums() {
    for count in [8, 200, 256, 400] {
        let (sum, values) = live_values_sum(count);
        let expected = expected_live_values_sum(count);
        assert_eq!(sum.to_bits(), expected.to_bits(), "{count} values");
        assert_eq!(uses_single_pass(values), values <= SINGLE_PASS_VALUE_LIMIT);
    }
}

#[test]
fn queued_functions_compile_together_and_each_computes_its_own_sum() {
    // More than two rounds: two compile while still queuing, the rest when
    // the module is finalized. Every third function is past the single-pass
    // limit, so both allocators compile in the same rounds.
    let mut module = host_module();
    let count = 2 * QUEUE_ROUND + 7;
    let functions = (0..count)
        .map(|index| {
            let values = if index % 3 == 2 {
                400
            } else {
                8 + index as u32 % 50
            };
            let (function, mut context) =
                live_values_function(&mut module, &format!("queued_{index}"), values);
            module
                .queue_function(function, &mut context)
                .expect("queue live-value function");
            (function, values)
        })
        .collect::<Vec<_>>();
    crate::emit::finalize_jit_module(&mut module).expect("finalize queued functions");
    for (index, (function, values)) in functions.into_iter().enumerate() {
        assert_eq!(
            call_f64(&module, function).to_bits(),
            expected_live_values_sum(values).to_bits(),
            "function {index} of {values} values"
        );
    }
}

#[test]
fn a_frame_far_beyond_the_guard_page_runs_under_probes() {
    const CELLS: u32 = 8192;
    let mut module = host_module();
    let mut context = module.make_context();
    context
        .func
        .signature
        .returns
        .push(AbiParam::new(types::F64));
    let function = module
        .declare_function("large_frame", Linkage::Local, &context.func.signature)
        .expect("declare large-frame function");
    let mut frontend = FunctionBuilderContext::new();
    {
        let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
        let slot = builder.create_sized_stack_slot(StackSlotData::new(
            StackSlotKind::ExplicitSlot,
            CELLS * 8,
            3,
        ));
        let entry = builder.create_block();
        builder.switch_to_block(entry);
        builder.seal_block(entry);
        let first = builder.ins().f64const(1.5);
        builder.ins().stack_store(first, slot, 0);
        let last = builder.ins().f64const(2.25);
        builder
            .ins()
            .stack_store(last, slot, ((CELLS - 1) * 8) as i32);
        let read_first = builder.ins().stack_load(types::F64, slot, 0);
        let read_last = builder
            .ins()
            .stack_load(types::F64, slot, ((CELLS - 1) * 8) as i32);
        let sum = builder.ins().fadd(read_first, read_last);
        builder.ins().return_(&[sum]);
        builder.finalize();
    }
    define_function(&mut *module, function, &mut context).expect("define large-frame function");
    let frame = context
        .compiled_code()
        .expect("compiled large-frame function")
        .frame_size;
    assert!(
        frame > 1 << 14,
        "the frame spans several pages: {frame} bytes"
    );
    module.finalize_definitions().expect("finalize");
    // SAFETY: the function takes no arguments and returns one f64; the module
    // owns its code until after the call.
    let call: extern "C" fn() -> f64 =
        unsafe { std::mem::transmute(module.get_finalized_function(function)) };
    assert_eq!(call(), 3.75);
    let _ = MemFlags::trusted();
}

#[test]
fn the_single_pass_target_keeps_every_module_flag_but_the_allocator() {
    let module = host_module();
    let target = module.isa();
    let single_pass = single_pass_for(target).expect("single-pass target");
    assert_eq!(single_pass.triple(), target.triple());
    let isa_flags = |isa: &dyn cranelift_codegen::isa::TargetIsa| {
        isa.isa_flags()
            .iter()
            .map(|value| (value.name, value.value_string()))
            .collect::<Vec<_>>()
    };
    assert_eq!(isa_flags(&*single_pass), isa_flags(target));
    let shared = |isa: &dyn cranelift_codegen::isa::TargetIsa| {
        isa.flags()
            .iter()
            .filter(|value| value.name != "regalloc_algorithm")
            .map(|value| (value.name, value.value_string()))
            .collect::<Vec<_>>()
    };
    assert_eq!(shared(&*single_pass), shared(target));
    assert_eq!(
        single_pass.flags().regalloc_algorithm(),
        cranelift_codegen::settings::RegallocAlgorithm::SinglePass
    );
    assert_eq!(
        target.flags().regalloc_algorithm(),
        cranelift_codegen::settings::RegallocAlgorithm::Backtracking
    );
    assert!(single_pass.flags().enable_probestack());
}

/// `target` with one boolean ISA flag inverted and every shared flag kept.
fn with_isa_flag_inverted(
    target: &dyn cranelift_codegen::isa::TargetIsa,
    name: &str,
) -> cranelift_codegen::isa::OwnedTargetIsa {
    use cranelift_codegen::settings::{self, Configurable};
    let mut shared = settings::builder();
    for value in target.flags().iter() {
        shared.set(value.name, &value.value_string()).unwrap();
    }
    let mut isa = cranelift_codegen::isa::lookup(target.triple().clone()).unwrap();
    for value in target.isa_flags() {
        let text = value.value_string();
        let text = if value.name == name {
            if text == "true" {
                "false".to_string()
            } else {
                "true".to_string()
            }
        } else {
            text
        };
        isa.set(value.name, &text).unwrap();
    }
    isa.finish(settings::Flags::new(shared)).unwrap()
}

fn isa_flag_values(target: &dyn cranelift_codegen::isa::TargetIsa) -> Vec<(&'static str, String)> {
    target
        .isa_flags()
        .iter()
        .map(|value| (value.name, value.value_string()))
        .collect()
}

#[test]
fn targets_sharing_shared_flags_get_their_own_single_pass_counterparts() {
    let module = host_module();
    let first = module.isa();
    let flag = first
        .isa_flags()
        .into_iter()
        .find(|value| value.as_bool().is_some())
        .expect("a native target has a boolean ISA flag")
        .name;
    let second = with_isa_flag_inverted(first, flag);
    assert_eq!(first.flags().to_string(), second.flags().to_string());
    assert_ne!(isa_flag_values(first), isa_flag_values(&*second));
    for target in [first, &*second, first] {
        let single_pass = single_pass_for(target).expect("single-pass target");
        assert_eq!(isa_flag_values(&*single_pass), isa_flag_values(target));
    }
}

#[test]
fn shared_flag_changes_replace_the_cached_target_and_equal_flags_reuse_it() {
    let targets = ["speed", "none", "speed"].map(|level| {
        let builder = cranelift_jit::JITBuilder::with_flags(
            &[("opt_level", level)],
            cranelift_module::default_libcall_names(),
        )
        .unwrap();
        OwnedJitModule::new(JITModule::new(builder))
    });
    for module in targets {
        let first = single_pass_for(module.isa()).unwrap();
        let second = single_pass_for(module.isa()).unwrap();
        assert!(std::sync::Arc::ptr_eq(&first, &second));
        assert_eq!(first.flags().opt_level(), module.isa().flags().opt_level());
    }
}

/// A checked conversion opens the block (its trap is a conditional branch
/// whose stub waits for the next island), then about 1.2 MiB of straight-line
/// AArch64 code follow: beyond `b.cond`'s ±1 MiB, so the stub is reachable
/// only if an island can be placed inside the block (#699). Compiled for
/// AArch64 on any host.
#[test]
fn an_aarch64_block_beyond_the_conditional_branch_range_compiles() {
    use cranelift_codegen::settings::{self, Configurable};
    const ADDS: usize = 300_000;
    let mut shared = settings::builder();
    shared.set("opt_level", "speed").unwrap();
    let target = cranelift_codegen::isa::lookup_by_name("aarch64-unknown-linux-gnu")
        .expect("the AArch64 backend is built for tests")
        .finish(settings::Flags::new(shared))
        .unwrap();
    let mut context = cranelift_codegen::Context::new();
    context.func.signature.call_conv = target.default_call_conv();
    context
        .func
        .signature
        .params
        .push(AbiParam::new(types::F64));
    context
        .func
        .signature
        .returns
        .push(AbiParam::new(types::F64));
    let mut frontend = FunctionBuilderContext::new();
    {
        let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
        let entry = builder.create_block();
        builder.append_block_params_for_function_params(entry);
        builder.switch_to_block(entry);
        builder.seal_block(entry);
        let x = builder.block_params(entry)[0];
        let whole = builder.ins().fcvt_to_sint(types::I64, x);
        let mut sum = x;
        for _ in 0..ADDS {
            sum = builder.ins().fadd(sum, x);
        }
        let back = builder.ins().fcvt_from_sint(types::F64, whole);
        let result = builder.ins().fadd(sum, back);
        builder.ins().return_(&[result]);
        builder.finalize();
    }
    let compiled = super::compile_bytes(None, &*target, FuncId::from_u32(0), &mut context)
        .expect("a long AArch64 block compiles");
    assert!(
        compiled.bytes.len() > 1 << 20,
        "{} bytes",
        compiled.bytes.len()
    );
}

/// The cut keeps every computed value: a host function holding one long block
/// returns what the uncut block computes.
#[test]
fn a_cut_long_block_computes_the_values_of_the_whole_block() {
    const ADDS: u32 = 20_000;
    let mut module = host_module();
    let mut context = module.make_context();
    context
        .func
        .signature
        .params
        .push(AbiParam::new(types::F64));
    context
        .func
        .signature
        .returns
        .push(AbiParam::new(types::F64));
    let function = module
        .declare_function("long_block", Linkage::Local, &context.func.signature)
        .expect("declare long-block function");
    let mut frontend = FunctionBuilderContext::new();
    {
        let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
        let entry = builder.create_block();
        builder.append_block_params_for_function_params(entry);
        builder.switch_to_block(entry);
        builder.seal_block(entry);
        let x = builder.block_params(entry)[0];
        let whole = builder.ins().fcvt_to_sint(types::I64, x);
        let mut sum = x;
        for _ in 0..ADDS {
            sum = builder.ins().fadd(sum, x);
        }
        let back = builder.ins().fcvt_from_sint(types::F64, whole);
        let result = builder.ins().fadd(sum, back);
        builder.ins().return_(&[result]);
        builder.finalize();
    }
    assert!(super::has_long_block(&context.func));
    module
        .queue_function(function, &mut context)
        .expect("queue long-block function");
    crate::emit::finalize_jit_module(&mut module).expect("finalize long-block function");
    // SAFETY: the function takes one f64 and returns one f64; the module owns
    // its code until after the call.
    let call: extern "C" fn(f64) -> f64 =
        unsafe { std::mem::transmute(module.get_finalized_function(function)) };
    assert_eq!(call(0.5), f64::from(ADDS + 1) * 0.5);
    assert_eq!(call(2.0), f64::from(ADDS + 1) * 2.0 + 2.0);
}

#[test]
fn startup_reuse_separate_modules_reuse_matching_stencils_and_bind_their_own_functions() {
    let cache = crate::compiler_cache::NativeCompilationCache::new(
        std::num::NonZeroUsize::new(1024 * 1024).unwrap(),
    );
    let construct = |count| {
        let mut module = host_module();
        let (function, mut context) = live_values_function(&mut module, "sum", count);
        module.queue_function(function, &mut context).unwrap();
        crate::emit::finalize_jit_module(&mut module).unwrap();
        call_f64(&module, function).to_bits()
    };
    let (original, first) = cache.during(|| construct(11));
    let (replay, second) = cache.during(|| construct(11));
    let (changed, third) = cache.during(|| construct(15));
    assert_eq!(first.compiled, 1);
    assert_eq!(second.hits, 1);
    assert_eq!(third.compiled, 1);
    assert_eq!(original, replay);
    assert_eq!(replay, expected_live_values_sum(11).to_bits());
    assert_eq!(changed, expected_live_values_sum(15).to_bits());
}

extern "C" fn first_cached_import() -> f64 {
    1.25
}

extern "C" fn second_cached_import() -> f64 {
    -2.5
}

fn cached_import_value(shift: bool) -> u64 {
    let mut builder = host_jit_builder().unwrap();
    builder.symbol(
        "cached_import",
        if shift {
            second_cached_import as *const u8
        } else {
            first_cached_import as *const u8
        },
    );
    let mut module = OwnedJitModule::new(JITModule::new(builder));
    let mut context = module.make_context();
    context
        .func
        .signature
        .returns
        .push(AbiParam::new(types::F64));
    if shift {
        module
            .declare_function("unused_import", Linkage::Import, &context.func.signature)
            .unwrap();
    }
    let imported = module
        .declare_function("cached_import", Linkage::Import, &context.func.signature)
        .unwrap();
    let function = module
        .declare_function("entry", Linkage::Local, &context.func.signature)
        .unwrap();
    let callee = crate::emit::owned_jit_module::declare_far_call_in_func(
        &mut module,
        imported,
        &mut context.func,
    );
    let mut frontend = FunctionBuilderContext::new();
    let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
    let entry = builder.create_block();
    builder.switch_to_block(entry);
    builder.seal_block(entry);
    let call = builder.ins().call(callee, &[]);
    let value = builder.inst_results(call)[0];
    builder.ins().return_(&[value]);
    builder.finalize();
    module.queue_function(function, &mut context).unwrap();
    crate::emit::finalize_jit_module(&mut module).unwrap();
    call_f64(&module, function).to_bits()
}

#[test]
fn cache_reuse_resolves_imports_in_each_fresh_module() {
    let cache = crate::compiler_cache::NativeCompilationCache::new(
        std::num::NonZeroUsize::new(1024 * 1024).unwrap(),
    );
    let (first, cold) = cache.during(|| cached_import_value(false));
    let (second, warm) = cache.during(|| cached_import_value(true));
    assert_eq!(cold.compiled, 1);
    assert_eq!(warm.hits, 1);
    assert_eq!(first, first_cached_import().to_bits());
    assert_eq!(second, second_cached_import().to_bits());
}

/// `function`'s body, as built in `context`, in a context of its own.
fn same_body(context: &cranelift_codegen::Context) -> cranelift_codegen::Context {
    cranelift_codegen::Context::for_function(context.func.clone())
}

/// Each relocation of `compiled`: offset, kind, target and addend.
fn relocations(compiled: &super::CompiledFunction) -> Vec<String> {
    compiled
        .relocations
        .iter()
        .map(|relocation| {
            format!(
                "{} {:?} {:?} {}",
                relocation.offset, relocation.kind, relocation.name, relocation.addend
            )
        })
        .collect()
}

#[test]
fn a_stencil_hit_is_the_fresh_compilation_byte_for_byte() {
    let mut module = host_module();
    let (function, context) = live_values_function(&mut module, "sum", 600);
    let target = module.isa();
    let fresh = compile_bytes(None, target, function, &mut same_body(&context)).unwrap();
    let cache = NativeCompilationCache::new(NonZeroUsize::new(1 << 20).unwrap());
    let (compiled, usage) = cache.during(|| {
        let scope = current();
        [0, 1].map(|_| {
            compile_bytes(scope.as_ref(), target, function, &mut same_body(&context)).unwrap()
        })
    });
    assert_eq!((usage.hits, usage.compiled), (1, 1));
    for compiled in compiled {
        assert_eq!(compiled.bytes, fresh.bytes);
        assert_eq!(compiled.alignment, fresh.alignment);
        assert_eq!(relocations(&compiled), relocations(&fresh));
    }
}

#[test]
fn a_build_reuses_only_its_own_stencils_and_keeps_a_hosts_cache() {
    let budget = NonZeroUsize::new(1 << 20).unwrap();
    // One body compiled twice in a build: (hits, compiled) of the build's cache.
    let compile_twice = || {
        let scope = current().expect("a build compiles inside a cache");
        let mut module = host_module();
        let (function, context) = live_values_function(&mut module, "sum", 11);
        for _ in 0..2 {
            compile_bytes(
                Some(&scope),
                module.isa(),
                function,
                &mut same_body(&context),
            )
            .unwrap();
        }
        scope.counts()
    };
    assert!(current().is_none());
    assert_eq!(reuse_within_build(budget, compile_twice), (1, 1));
    // The next build starts empty: nothing carries over from the last one.
    assert_eq!(reuse_within_build(budget, compile_twice), (1, 1));
    assert!(current().is_none());
    // Inside a host's cache the builds share the host's.
    let host = NativeCompilationCache::new(budget);
    let (counts, usage) = host.during(|| {
        reuse_within_build(budget, compile_twice);
        reuse_within_build(budget, compile_twice)
    });
    assert_eq!(counts, (3, 1));
    assert_eq!((usage.hits, usage.compiled), (3, 1));
}
