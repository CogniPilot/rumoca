//! Template context for embedded C rendered from a refined Solve algorithm
//! block (#483: DAE → GALEC → Solve IR → C).
//!
//! The Algorithm Code view still supplies the header ABI and the C symbol
//! policy, so the block struct, its field names and the method signatures are
//! the ones the GALEC-derived export already ships. The Solve view supplies
//! what the method bodies execute: the block slot table, the three method
//! programs and the function owners.

#[cfg(test)]
mod call_level_tests;
#[cfg(test)]
mod nan_payload_tests;
mod pass_through;

use std::collections::BTreeMap;

use minijinja::Value;
use rumoca_ir_galec::package::AlgorithmCodePackage;
use rumoca_ir_solve::{
    SolveAlgorithmBlock, SolveAlgorithmBlockDigest, SolveArithmeticProfile, SolvePureCallTable,
    SolveStorageClass, SolveValueType, TypedProgram,
};
use serde::Serialize;

use super::{CodegenError, create_environment};

/// One block slot: its checked name, storage and type, and for a signal
/// status slot its bit in the eFMI `ErrorSignalStatus` word.
#[derive(Serialize)]
struct SlotView<'a> {
    id: usize,
    name: &'a str,
    storage: SolveStorageClass,
    value_type: &'a SolveValueType,
    status_bit: Option<usize>,
}

#[derive(Serialize)]
struct SolveBlockView<'a> {
    arithmetic: SolveArithmeticProfile,
    slots: Vec<SlotView<'a>>,
    /// The checked function each pure-call owner refines, in owner order:
    /// C keeps the model's function names.
    function_names: Vec<&'a str>,
    /// Each function owner's status slots in its body, in signal order
    /// (#483 EL007): a fault stores them to its status outputs.
    status_slots: Vec<Vec<usize>>,
    startup: &'a TypedProgram,
    recalibrate: &'a TypedProgram,
    do_step: &'a TypedProgram,
    functions: &'a SolvePureCallTable,
    /// Same-root issued levels, indexed by dense function owner id.
    call_levels: &'a [usize],
    function_levels: usize,
}

/// One immutable context per target invocation, as for
/// [`super::AlgorithmCodeTemplateRenderer`].
#[derive(Debug)]
pub struct SolveBlockTemplateRenderer {
    context: Value,
}

impl SolveBlockTemplateRenderer {
    /// `block` must be the refinement of `package`.
    pub fn new(
        package: &AlgorithmCodePackage,
        block: &SolveAlgorithmBlock,
        sources: &rumoca_core::SourceMap,
    ) -> Result<Self, CodegenError> {
        let algorithm_code = crate::views::algorithm_code::AlgorithmCodeView::new(package, sources)
            .map_err(CodegenError::template)?;
        Ok(Self {
            context: minijinja::context! {
                algorithm_code => Value::from_serialize(algorithm_code),
                solve_block => solve_block_value(block, sources)?,
                ir_kind => "solve_algorithm_block",
            },
        })
    }

    /// Render one template source for `model_name`.
    pub fn render_with_name(
        &self,
        template: &str,
        model_name: &str,
    ) -> Result<String, CodegenError> {
        let mut env = create_environment();
        env.add_template("inline", template)?;
        let tmpl = env.get_template("inline")?;
        Ok(drop_needless_void_uses(&tmpl.render(
            minijinja::context! {
                model_name => model_name,
                ..self.context.clone()
            },
        )?))
    }
}

/// The template view of a refined Solve block, with the Modelica trace of
/// every operation's provenance (SPEC_0034 GAL-032) keyed `source:start:end`.
pub(super) fn solve_block_value(
    block: &SolveAlgorithmBlock,
    sources: &rumoca_core::SourceMap,
) -> Result<Value, CodegenError> {
    let mut status_bits = 0..;
    let slots = block
        .slots()
        .iter()
        .enumerate()
        .map(|(id, slot)| SlotView {
            id,
            name: slot.source().qualified_name(),
            storage: slot.storage(),
            value_type: slot.value_type(),
            status_bit: (slot.storage() == SolveStorageClass::SignalStatus)
                .then(|| status_bits.next())
                .flatten(),
        })
        .collect();
    let call_levels = block.call_levels();
    let view = SolveBlockView {
        arithmetic: block.arithmetic(),
        slots,
        startup: block.startup().program(),
        recalibrate: block.recalibrate().program(),
        do_step: block.do_step().program(),
        functions: block.functions(),
        call_levels: call_levels.levels(),
        function_levels: call_levels.deepest(),
        status_slots: block
            .functions()
            .owners()
            .iter()
            .map(|owner| {
                // An owner the block does not bind has no status channels.
                block
                    .status_binding(owner.id())
                    .map_or_else(Vec::new, |binding| {
                        binding.slots().iter().map(|slot| slot.index()).collect()
                    })
            })
            .collect(),
        function_names: block
            .function_sources()
            .iter()
            .map(|source| source.qualified_name())
            .collect(),
    };
    let resolver = crate::views::source_trace::SourceTraceResolver::new(sources);
    let mut traces = BTreeMap::new();
    let mut literals = BTreeMap::new();
    let mut json = serde_json::to_value(&view)
        .map_err(|error| CodegenError::template(format!("Solve block view: {error}")))?;
    collect_traces(&json, &resolver, &mut traces);
    collect_literals(&json, &mut literals);
    mark_aliased_loads(&mut json);
    pass_through::mark_pass_through(&mut json);
    for owner in ["/startup", "/recalibrate", "/do_step"] {
        if let Some(program) = json.pointer_mut(owner) {
            allocate_pools(program);
        }
    }
    if let Some(owners) = json
        .pointer_mut("/functions/owners")
        .and_then(serde_json::Value::as_array_mut)
    {
        for owner in owners {
            if let Some(body) = owner.get_mut("body") {
                allocate_pools(body);
            }
        }
    }
    mark_else_chains(&mut json);
    let digest = block
        .digest()
        .map_err(|error| CodegenError::template(format!("Solve block digest: {error}")))?;
    Ok(Value::from_serialize(TracedView {
        view: json,
        traces,
        literals,
        digest: digest.to_string(),
        digest_algorithm: SolveAlgorithmBlockDigest::ALGORITHM,
    }))
}

#[derive(Serialize)]
struct TracedView {
    #[serde(flatten)]
    view: serde_json::Value,
    traces: BTreeMap<String, crate::views::source_trace::SourceTrace>,
    /// C literal of every finite or infinite Real constant, keyed
    /// `<kind>:<bits>`: the shortest decimal that reads back to the same bits.
    literals: BTreeMap<String, String>,
    /// [`SolveAlgorithmBlock::digest`] of the block this view prints, in hex:
    /// every C model unit records it, so a reader can recompute it from the
    /// checked package and prove which Solve program the C came from (#483).
    digest: String,
    digest_algorithm: &'static str,
}

/// Copy each conditional's issued else-if chain (Solve IR's
/// `print_layout::else_chains`) onto that operation as `else_link` and
/// `else_depth`, where the template reads them to print the chain iteratively
/// (#483). A conditional that starts no chain gets a null link and depth 0, as
/// before. Nothing is decided here.
fn mark_else_chains(json: &mut serde_json::Value) {
    match json {
        serde_json::Value::Object(fields) => {
            for value in fields.values_mut() {
                mark_else_chains(value);
            }
            let Some(chains) = fields
                .get("else_chains")
                .and_then(serde_json::Value::as_array)
                .cloned()
            else {
                return;
            };
            let Some(operations) = fields
                .get_mut("operations")
                .and_then(serde_json::Value::as_array_mut)
            else {
                return;
            };
            for (issued, chain) in operations.iter_mut().zip(chains) {
                let operation = &mut issued["operation"];
                if operation["operation"] != "conditional" {
                    continue;
                }
                operation["else_link"] = chain["link"].clone();
                operation["else_depth"] = chain["depth"].as_u64().unwrap_or(0).into();
            }
        }
        serde_json::Value::Array(items) => items.iter_mut().for_each(mark_else_chains),
        _ => {}
    }
}

/// Lift every program's issued storage table onto the program and copy its
/// issued static offsets onto its operations. The
/// storage decisions (`alias_of`, `forward_to`, `same_as`, `unread`,
/// `loaded_slots`, `inline_of`) are issued by Solve IR with the program
/// (`rumoca_ir_solve` `print_layout`) and serialize with it.
fn mark_aliased_loads(json: &mut serde_json::Value) {
    match json {
        serde_json::Value::Object(fields) => {
            // Solve IR issues the storage decisions as one table; the templates
            // read its entries on the program itself.
            if let Some(serde_json::Value::Object(layout)) = fields.remove("storage_layout") {
                fields.extend(layout);
            }
            mark_static_offsets(fields);
            for value in fields.values_mut() {
                mark_aliased_loads(value);
            }
        }
        serde_json::Value::Array(items) => items.iter_mut().for_each(mark_aliased_loads),
        _ => {}
    }
}

/// Copy each operation's issued `static_offset` (Solve IR's
/// `SolveStoragePlan::element_offsets`: a constant-index element access whose bounds
/// check cannot fail, so the C indexes directly) onto that operation, where the
/// templates read it. Nothing is decided here.
fn mark_static_offsets(program: &mut serde_json::Map<String, serde_json::Value>) {
    let Some(offsets) = program
        .get("static_offsets")
        .and_then(serde_json::Value::as_array)
        .cloned()
    else {
        return;
    };
    let Some(operations) = program
        .get_mut("operations")
        .and_then(serde_json::Value::as_array_mut)
    else {
        return;
    };
    for (issued, offset) in operations.iter_mut().zip(offsets) {
        if !offset.is_null() {
            issued["operation"]["static_offset"] = offset;
        }
    }
}

/// One array register's storage demand within an owner: the program it
/// belongs to (a JSON pointer below the owner), its id, its live interval in
/// the owner's depth-first operation order, and its storage key.
struct Demand {
    program: String,
    register: usize,
    first: usize,
    last: usize,
    key: serde_json::Value,
}

/// Share instance-scratch storage between array registers of one owner
/// whose live intervals do not overlap, as `pool_of[register] = k` on each
/// (nested) program and a `pools` list on the owner. Every operation is
/// numbered depth-first; a register's interval spans its definition to its
/// last reference, and every register an operation with nested programs
/// references (captures, carried values, destinations) counts as referenced
/// for that operation's whole span, so a value a region or loop reads stays
/// live throughout it. Intervals are inclusive and only strictly disjoint
/// ones share, so no operation ever reads and writes one storage.
/// Registers already served elsewhere (read in place, forwarded, updated in
/// place, unread constants) get no storage, and scalars are C locals.
fn allocate_pools(owner: &mut serde_json::Value) {
    let mut demands = Vec::new();
    let mut clock = 0usize;
    collect_demands(owner, String::new(), &mut clock, &mut demands);
    demands.sort_by_key(|demand| (demand.first, demand.last));
    let mut pools: Vec<(serde_json::Value, usize)> = Vec::new();
    let mut placed = Vec::new();
    for demand in &demands {
        let pool = pools
            .iter()
            .position(|(key, end)| *key == demand.key && *end < demand.first)
            .unwrap_or_else(|| {
                pools.push((demand.key.clone(), 0));
                pools.len() - 1
            });
        pools[pool].1 = demand.last;
        placed.push((demand.program.clone(), demand.register, pool));
    }
    for (program, register, pool) in placed {
        if let Some(entry) = owner
            .pointer_mut(&format!("{program}/pool_of"))
            .and_then(serde_json::Value::as_array_mut)
            .and_then(|table| table.get_mut(register))
        {
            *entry = serde_json::Value::from(pool);
        }
    }
    if let Some(fields) = owner.as_object_mut() {
        fields.insert(
            "pools".to_owned(),
            serde_json::Value::Array(pools.into_iter().map(|(key, _)| key).collect()),
        );
    }
}

fn collect_demands(
    program: &mut serde_json::Value,
    path: String,
    clock: &mut usize,
    demands: &mut Vec<Demand>,
) {
    let Some(register_types) = program
        .get("register_types")
        .and_then(serde_json::Value::as_array)
        .cloned()
    else {
        return;
    };
    let served = |table: &str, register: usize| {
        program
            .get(table)
            .and_then(|table| table.get(register))
            .is_some_and(|entry| !entry.is_null() && *entry != false)
    };
    let pooled: Vec<bool> = register_types
        .iter()
        .enumerate()
        .map(|(register, value_type)| {
            value_type["scalar_count"].as_u64().unwrap_or(0) > 1
                && !["alias_of", "forward_to", "same_as"]
                    .iter()
                    .any(|table| served(table, register))
                && program["unread"].get(register) != Some(&serde_json::Value::from("dead"))
        })
        .collect();
    // Reference intervals, with each in-place update's destination folded into
    // the aggregate whose storage it names.
    let mut root: Vec<usize> = (0..register_types.len()).collect();
    if let Some(shared) = program.get("same_as").and_then(serde_json::Value::as_array) {
        for (register, aggregate) in shared.iter().enumerate() {
            if let Some(aggregate) = aggregate.as_u64().and_then(|id| usize::try_from(id).ok()) {
                root[register] = aggregate;
            }
        }
    }
    let resolve = |mut register: usize| {
        while root[register] != register {
            register = root[register];
        }
        register
    };
    let mut interval: Vec<Option<(usize, usize)>> = vec![None; register_types.len()];
    if let Some(operations) = program
        .get_mut("operations")
        .and_then(serde_json::Value::as_array_mut)
    {
        for (index, issued) in operations.iter_mut().enumerate() {
            let start = *clock;
            *clock += 1;
            let operation = &mut issued["operation"];
            let mut programs = Vec::new();
            find_programs(
                operation,
                format!("{path}/operations/{index}/operation"),
                &mut programs,
            );
            for (pointer, child) in programs {
                collect_demands(child, pointer, clock, demands);
            }
            let end = (*clock).max(start + 1) - 1;
            let mut referenced = Vec::new();
            op_registers(operation, &mut referenced);
            for register in referenced.into_iter().filter(|id| *id < root.len()) {
                let register = resolve(register);
                let slot = &mut interval[register];
                *slot = Some(match *slot {
                    None => (start, end),
                    Some((first, last)) => (first.min(start), last.max(end)),
                });
            }
        }
    }
    for (register, span) in interval.iter().enumerate() {
        if let (true, Some((first, last))) = (pooled[register], span) {
            demands.push(Demand {
                program: path.clone(),
                register,
                first: *first,
                last: *last,
                key: serde_json::json!({
                    "scalar": register_types[register]["scalar"],
                    "scalar_count": register_types[register]["scalar_count"],
                }),
            });
        }
    }
    if let Some(fields) = program.as_object_mut() {
        fields.insert(
            "pool_of".to_owned(),
            serde_json::Value::Array(vec![serde_json::Value::Null; register_types.len()]),
        );
    }
}

/// The nested programs of an operation, with their JSON pointers.
fn find_programs<'v>(
    value: &'v mut serde_json::Value,
    path: String,
    found: &mut Vec<(String, &'v mut serde_json::Value)>,
) {
    if value.get("operations").is_some() {
        found.push((path, value));
        return;
    }
    match value {
        serde_json::Value::Object(fields) => {
            for (key, field) in fields.iter_mut() {
                let pointer = format!("{path}/{}", key.replace('~', "~0").replace('/', "~1"));
                find_programs(field, pointer, found);
            }
        }
        serde_json::Value::Array(items) => {
            for (index, item) in items.iter_mut().enumerate() {
                find_programs(item, format!("{path}/{index}"), found);
            }
        }
        _ => {}
    }
}

/// Every number an operation names outside its slot, owner and placement,
/// nested programs excluded: its registers, read or written (over-reporting
/// only lengthens intervals).
fn op_registers(value: &serde_json::Value, registers: &mut Vec<usize>) {
    match value {
        serde_json::Value::Number(number) => {
            registers.extend(number.as_u64().and_then(|id| usize::try_from(id).ok()));
        }
        serde_json::Value::Array(items) => {
            items.iter().for_each(|item| op_registers(item, registers))
        }
        serde_json::Value::Object(fields) => {
            if fields.contains_key("operations") {
                return;
            }
            for (key, field) in fields {
                if !matches!(key.as_str(), "slot" | "owner" | "static_offset") {
                    op_registers(field, registers);
                }
            }
        }
        _ => {}
    }
}

/// Every `real32`/`real64` constant kind in the serialized programs.
fn collect_literals(json: &serde_json::Value, literals: &mut BTreeMap<String, String>) {
    match json {
        serde_json::Value::Object(fields) => {
            if let (Some(kind), Some(bits)) = (
                fields.get("kind").and_then(serde_json::Value::as_str),
                fields.get("bits").and_then(serde_json::Value::as_u64),
            ) && let Some(literal) = real_literal(kind, bits)
            {
                literals.insert(format!("{kind}:{bits}"), literal);
            }
            for value in fields.values() {
                collect_literals(value, literals);
            }
        }
        serde_json::Value::Array(items) => {
            for item in items {
                collect_literals(item, literals);
            }
        }
        _ => {}
    }
}

/// A C literal with exactly the constant's bits; NaN keeps its exact-bits
/// form (no literal carries a payload).
fn real_literal(kind: &str, bits: u64) -> Option<String> {
    let (value, suffix) = match kind {
        "real32" => (f64::from(f32::from_bits(u32::try_from(bits).ok()?)), "f"),
        "real64" => (f64::from_bits(bits), ""),
        _ => return None,
    };
    if value.is_nan() {
        return None;
    }
    if value.is_infinite() {
        let sign = if value < 0.0 { "-" } else { "" };
        return Some(format!("({sign}HUGE_VAL{})", suffix.to_uppercase()));
    }
    let text = if kind == "real32" {
        format!("{:?}", f32::from_bits(u32::try_from(bits).ok()?))
    } else {
        format!("{value:?}")
    };
    Some(format!("{text}{suffix}"))
}

/// Every `provenance` span in the serialized programs, resolved once.
fn collect_traces(
    json: &serde_json::Value,
    resolver: &crate::views::source_trace::SourceTraceResolver<'_>,
    traces: &mut BTreeMap<String, crate::views::source_trace::SourceTrace>,
) {
    match json {
        serde_json::Value::Object(fields) => {
            for (key, value) in fields {
                if key == "provenance"
                    && let Ok(span) = serde_json::from_value::<rumoca_core::Span>(value.clone())
                    && let Some(trace) = resolver.trace(&span)
                {
                    traces.insert(trace_key(&span), trace);
                }
                collect_traces(value, resolver, traces);
            }
        }
        serde_json::Value::Array(items) => {
            for item in items {
                collect_traces(item, resolver, traces);
            }
        }
        _ => {}
    }
}

/// `source:start:end`, as a template spells it from the serialized
/// provenance: the source is its decimal text there, with no quotes.
fn trace_key(span: &rumoca_core::Span) -> String {
    format!("{}:{}:{}", span.source.0, span.start.0, span.end.0)
}

/// The sentinel the Solve C template appends to each standalone
/// `(void)name;` use that may be needless.
pub(super) const VOID_CANDIDATE: &str = " /*rumoca_galec_void_candidate*/";

/// Resolve the template's unused-marker candidates in a Solve-printed C unit:
/// keep a scalar local's `(void)` use only where the local is never read.
///
/// The Solve template follows every scalar declaration with a `(void)` use and
/// [`VOID_CANDIDATE`], because whether a local is read depends on how its
/// operations print. Every `(void)` is a statement a structural-coverage
/// obligation has to account for, so a candidate the emitted function itself
/// reads loses it: a read is any occurrence in code, outside comments and
/// literals, other than the left-hand side of a plain `=` (passing it to a
/// call counts, as it does for the C compiler). Names are scoped per
/// top-level C function. Every candidate loses its sentinel, and lines
/// without one are copied unchanged, so output with no candidates (any
/// render that is not a Solve C unit) is returned byte-exact.
pub(super) fn drop_needless_void_uses(text: &str) -> String {
    if !text.contains(VOID_CANDIDATE) {
        return text.to_string();
    }
    let mut out = String::with_capacity(text.len());
    let mut function = Vec::new();
    for line in text.split_inclusive('\n') {
        function.push(line);
        if line.trim_end() == "}" && !line.starts_with(char::is_whitespace) {
            flush_function(&mut function, &mut out);
        }
    }
    flush_function(&mut function, &mut out);
    out
}

fn flush_function(lines: &mut Vec<&str>, out: &mut String) {
    let body = without_comments_or_literals(&lines.concat());
    for line in lines.drain(..) {
        match void_candidate(line) {
            Some((name, unread, read)) => {
                out.push_str(if is_read(&body, name) { &read } else { &unread });
            }
            None => out.push_str(line),
        }
    }
}

/// For a tagged standalone `(void)name;` line, the local's name and the
/// line as printed when the local is unread, or an empty line when it is read.
/// The template owns the declaration and whitespace; only the use is removed.
fn void_candidate(line: &str) -> Option<(&str, String, String)> {
    let trimmed = line.trim_end_matches('\n');
    let untagged = trimmed.strip_suffix(VOID_CANDIDATE)?;
    let name = untagged
        .trim_start()
        .strip_prefix("(void)")?
        .strip_suffix(';')?;
    if !name.starts_with("rumoca_galec_") {
        return None;
    }
    let ending = &line[trimmed.len()..];
    Some((name, format!("{untagged}{ending}"), String::new()))
}

/// `text` with every comment and string or character literal blanked to
/// spaces (newlines kept), so only code can count as a read.
fn without_comments_or_literals(text: &str) -> String {
    let bytes = text.as_bytes();
    let mut out = bytes.to_vec();
    let mut i = 0;
    while i < bytes.len() {
        let end = match (bytes[i], bytes.get(i + 1)) {
            (b'/', Some(b'*')) => text[i + 2..]
                .find("*/")
                .map_or(bytes.len(), |n| i + 2 + n + 2),
            (b'/', Some(b'/')) => text[i..].find('\n').map_or(bytes.len(), |n| i + n),
            (quote @ (b'"' | b'\''), _) => literal_end(bytes, i, quote),
            _ => {
                i += 1;
                continue;
            }
        };
        for byte in &mut out[i..end] {
            if *byte != b'\n' {
                *byte = b' ';
            }
        }
        i = end;
    }
    // Only whole multi-byte characters inside blanked spans were replaced, so
    // the result is still UTF-8 and the lossy conversion replaces nothing.
    String::from_utf8_lossy(&out).into_owned()
}

/// The end of the string or character literal opening at `start`: past its
/// closing quote, or at the line end of an unterminated one.
fn literal_end(bytes: &[u8], start: usize, quote: u8) -> usize {
    let mut j = start + 1;
    while j < bytes.len() && bytes[j] != quote && bytes[j] != b'\n' {
        j += if bytes[j] == b'\\' { 2 } else { 1 };
    }
    (j + 1).min(bytes.len())
}

/// Whether `name` occurs anywhere in `body` except its declaration, its
/// `(void)` use and the target of a plain assignment.
fn is_read(body: &str, name: &str) -> bool {
    let mut rest = body;
    let mut offset = 0;
    while let Some(found) = rest.find(name) {
        let start = offset + found;
        let end = start + name.len();
        offset = end;
        rest = &body[end..];
        let before = body[..start].chars().next_back();
        let after = body[end..].chars().next();
        let identifier = |c: Option<char>| c.is_some_and(|c| c.is_ascii_alphanumeric() || c == '_');
        if identifier(before) || identifier(after) || body[..start].ends_with("(void)") {
            continue;
        }
        let tail = &body[end..];
        if tail.starts_with("[1] = {0};") {
            continue;
        }
        let assigned = tail
            .strip_prefix('[')
            .and_then(|index| index.split_once(']'))
            .map(|(_, after)| after.trim_start())
            .is_some_and(|after| after.starts_with('=') && !after.starts_with("=="));
        if !assigned {
            return true;
        }
    }
    false
}

#[cfg(test)]
mod void_use_tests {
    use super::{VOID_CANDIDATE, drop_needless_void_uses};

    fn candidate(name: &str) -> String {
        format!("    float {name}[1] = {{0}};\n    (void){name};{VOID_CANDIDATE}\n")
    }

    #[test]
    fn public_solve_renderer_resolves_standalone_void_candidates() {
        let template = format!(
            "void f(void) {{\n{}    g(rumoca_galec_r0);\n}}\n",
            candidate("rumoca_galec_r0")
        );
        let renderer = super::SolveBlockTemplateRenderer {
            context: minijinja::context! {},
        };
        assert_eq!(
            renderer
                .render_with_name(&template, "Probe")
                .expect("renders"),
            "void f(void) {\n    float rumoca_galec_r0[1] = {0};\n    g(rumoca_galec_r0);\n}\n"
        );
    }

    #[test]
    fn a_self_read_on_the_right_hand_side_drops_the_marker() {
        let text = format!(
            "void f(void) {{\n{}    rumoca_galec_r0[0] = rumoca_galec_r0[0] + 1.0f;\n}}\n",
            candidate("rumoca_galec_r0")
        );
        assert_eq!(
            drop_needless_void_uses(&text),
            "void f(void) {\n    float rumoca_galec_r0[1] = {0};\n    rumoca_galec_r0[0] = rumoca_galec_r0[0] + 1.0f;\n}\n"
        );
    }

    #[test]
    fn comments_and_literals_are_not_reads() {
        let text = format!(
            "void f(void) {{\n{}    /* rumoca_galec_s0.mo:3:1 */\n    // rumoca_galec_s0\n    \
             const char *p = \"rumoca_galec_s0\";\n    rumoca_galec_s0[0] = 2.0f;\n}}\n",
            candidate("rumoca_galec_s0")
        );
        let out = drop_needless_void_uses(&text);
        assert!(
            out.contains("float rumoca_galec_s0[1] = {0};\n    (void)rumoca_galec_s0;\n"),
            "{out}"
        );
        assert!(!out.contains(VOID_CANDIDATE), "{out}");
    }

    #[test]
    fn reads_are_scoped_to_their_function() {
        let text = format!(
            "void f(void) {{\n{}    rumoca_galec_r0[0] = 1.0f;\n}}\nvoid g(float *rumoca_galec_r0) {{\n    \
             (void)rumoca_galec_r0[0];\n}}\n",
            candidate("rumoca_galec_r0")
        );
        assert!(
            drop_needless_void_uses(&text).contains("(void)rumoca_galec_r0;\n"),
            "a read in another function must not drop the marker"
        );
    }

    #[test]
    fn untagged_text_is_returned_byte_exact() {
        let text = "void f(void) {\n    float rumoca_galec_r0[1] = {0}; (void)rumoca_galec_r0;\n    \
                    g(rumoca_galec_r0);\n}\n";
        assert_eq!(drop_needless_void_uses(text), text);
    }
}
