//! Template context for embedded C rendered from a refined Solve algorithm
//! block (#483: DAE → GALEC → Solve IR → C).
//!
//! The Algorithm Code view still supplies the header ABI and the C symbol
//! policy, so the block struct, its field names and the method signatures are
//! the ones the GALEC-derived export already ships. The Solve view supplies
//! what the method bodies execute: the block slot table, the six method
//! programs and the function owners.

#[cfg(test)]
mod call_level_tests;
mod frame;
#[cfg(test)]
mod frame_member_tests;
#[cfg(test)]
mod nan_payload_tests;
#[cfg(test)]
mod nested_carry_tests;
mod pass_through;
use frame::place_frame;

use std::collections::{BTreeMap, HashSet};

use minijinja::Value;
use rumoca_ir_galec::package::AlgorithmCodePackage;
use rumoca_ir_solve::{
    SolveAlgorithmBlock, SolveAlgorithmBlockDigest, SolveArithmeticProfile, SolveBlockMethodKind,
    SolveBlockWorkspace, SolvePureCallTable, SolveStorageClass, SolveValueType, TypedProgram,
};
use rumoca_phase_solve::{RefinedAlgorithmBlock, TerminalPlan};
use serde::Serialize;

use super::{CodegenError, render_inline};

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
    initialize_constants: &'a TypedProgram,
    initialize_tunable_parameters: &'a TypedProgram,
    initialize_dependent_parameters: &'a TypedProgram,
    initialize_inputs: &'a TypedProgram,
    initialize_states_and_outputs: &'a TypedProgram,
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

/// Only the issuing Solve phase can certify a source/executable pair.
pub(super) fn require_refinement(
    source: &rumoca_ir_galec::package::CheckedAlgorithmBlock,
    issued: &rumoca_phase_solve::RefinedAlgorithmBlock,
) -> Result<(), CodegenError> {
    if !issued.refines(source) {
        return Err(CodegenError::template(
            "Solve refinement does not match checked Algorithm Code",
        ));
    }
    Ok(())
}

pub(super) fn require_deployment(
    package: &AlgorithmCodePackage,
    issued: &RefinedAlgorithmBlock,
) -> Result<(), CodegenError> {
    require_refinement(package.checked_block(), issued)?;
    if !issued.refines_package(package) {
        return Err(CodegenError::template(
            "Solve refinement does not match the issued deployment policy or product choices",
        ));
    }
    Ok(())
}

impl SolveBlockTemplateRenderer {
    /// `block` must be the refinement of `package`.
    pub fn new(
        package: &AlgorithmCodePackage,
        block: &rumoca_phase_solve::RefinedAlgorithmBlock,
        sources: &rumoca_core::SourceMap,
    ) -> Result<Self, CodegenError> {
        require_deployment(package, block)?;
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
        render_inline(template, |tmpl| {
            Ok(drop_needless_void_uses(&tmpl.render(
                minijinja::context! {
                    model_name => model_name,
                    ..self.context.clone()
                },
            )?))
        })
    }
}

#[cfg(test)]
fn render_direct_fixture(context: &Value, name: &str) -> String {
    let template = crate::templates::builtin_template_source("embedded-c-galec", name)
        .expect("built-in template");
    let text = super::TEMPLATE_ENVIRONMENT
        .template_from_str(template)
        .expect("valid template")
        .render(context.clone())
        .expect("render direct Solve fixture");
    drop_needless_void_uses(&text)
}

/// The template view of a refined Solve block, with the Modelica trace of
/// every operation's provenance (SPEC_0034 GAL-032) keyed `source:start:end`.
pub(super) fn solve_block_value(
    block: &RefinedAlgorithmBlock,
    sources: &rumoca_core::SourceMap,
) -> Result<Value, CodegenError> {
    let sharing = if block.shared_calls().is_empty() {
        None
    } else {
        let logical = block.logical_program().digest().map_err(|error| {
            CodegenError::template(format!("logical Solve block digest: {error}"))
        })?;
        Some(Sharing {
            logical_digest: logical.to_string(),
            representatives: block.shared_calls().iter().map(|entry| entry.2).collect(),
        })
    };
    project_block(
        block,
        sources,
        block.workspace(),
        sharing,
        block.terminal_initialization_plan(),
        block.terminal_plan(),
    )
}

#[cfg(test)]
fn fixture_block_value(
    block: &SolveAlgorithmBlock,
    sources: &rumoca_core::SourceMap,
) -> Result<Value, CodegenError> {
    let plan = block
        .workspace_layout(false)
        .map_err(CodegenError::template)?;
    project_block(block, sources, &plan, None, None, None)
}

#[derive(Serialize)]
struct Sharing {
    logical_digest: String,
    representatives: Vec<usize>,
}

fn project_block(
    block: &SolveAlgorithmBlock,
    sources: &rumoca_core::SourceMap,
    workspace: &SolveBlockWorkspace,
    sharing: Option<Sharing>,
    initialization: Option<TerminalPlan>,
    step: Option<TerminalPlan>,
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
    let call_levels = workspace.levels();
    let view = SolveBlockView {
        arithmetic: block.arithmetic(),
        slots,
        initialize_constants: block
            .method(SolveBlockMethodKind::InitializeConstants)
            .program(),
        initialize_tunable_parameters: block
            .method(SolveBlockMethodKind::InitializeTunableParameters)
            .program(),
        initialize_dependent_parameters: block
            .method(SolveBlockMethodKind::InitializeDependentParameters)
            .program(),
        initialize_inputs: block
            .method(SolveBlockMethodKind::InitializeInputs)
            .program(),
        initialize_states_and_outputs: block
            .method(SolveBlockMethodKind::InitializeStatesAndOutputs)
            .program(),
        do_step: block.method(SolveBlockMethodKind::DoStep).program(),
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
    place_block_frames(&mut json, block, workspace)?;
    mark_region_links(&mut json);
    for (method, issued) in [
        ("initialize_states_and_outputs", initialization),
        ("do_step", step),
    ] {
        if let Some(plan) = issued {
            json[method]["terminal"] = serde_json::to_value(plan)
                .map_err(|error| CodegenError::template(format!("Solve terminal plan: {error}")))?;
        }
    }
    let digest = block
        .digest()
        .map_err(|error| CodegenError::template(format!("Solve block digest: {error}")))?;
    Ok(Value::from_serialize(TracedView {
        view: json,
        sharing,
        traces,
        literals,
        digest: digest.to_string(),
        digest_algorithm: SolveAlgorithmBlockDigest::ALGORITHM,
    }))
}

/// Place only the frames and lifecycle boundaries issued by Solve.
fn place_block_frames(
    json: &mut serde_json::Value,
    block: &SolveAlgorithmBlock,
    workspace: &SolveBlockWorkspace,
) -> Result<(), CodegenError> {
    for ((path, method), frame) in [
        "/initialize_constants",
        "/initialize_tunable_parameters",
        "/initialize_dependent_parameters",
        "/initialize_inputs",
        "/initialize_states_and_outputs",
        "/do_step",
    ]
    .into_iter()
    .zip(block.methods())
    .zip(workspace.methods())
    {
        let owner = json
            .pointer_mut(path)
            .ok_or_else(|| CodegenError::template(format!("missing Solve method at {path}")))?;
        owner["boundary"] = serde_json::to_value(method.boundary())
            .map_err(|error| CodegenError::template(error.to_string()))?;
        place_frame(owner, frame, workspace.compact())?;
    }
    let owners = json
        .pointer_mut("/functions/owners")
        .and_then(serde_json::Value::as_array_mut)
        .ok_or_else(|| CodegenError::template("missing Solve function owners"))?;
    if owners.len() != workspace.functions().len() {
        return Err(CodegenError::template(
            "Solve function frame count mismatch",
        ));
    }
    for (owner, frame) in owners.iter_mut().zip(workspace.functions()) {
        let body = owner
            .get_mut("body")
            .ok_or_else(|| CodegenError::template("missing Solve function body"))?;
        place_frame(body, frame, workspace.compact())?;
    }
    Ok(())
}

#[derive(Serialize)]
struct TracedView {
    sharing: Option<Sharing>,
    #[serde(flatten)]
    view: serde_json::Value,
    traces: BTreeMap<String, crate::views::source_trace::SourceTrace>,
    /// The checked Real constant presentation facts, keyed by original bits.
    /// Templates own every C literal token, including suffixes and NaN helpers.
    literals: BTreeMap<String, rumoca_ir_solve::SolveRealLiteralFacts>,
    /// [`SolveAlgorithmBlock::digest`] of the block this view prints, in hex:
    /// every C model unit records it, so a reader can recompute it from the
    /// checked package and prove which Solve program the C came from (#483).
    digest: String,
    digest_algorithm: &'static str,
}

/// Copy each conditional's issued region link (Solve IR's
/// `print_layout::region_links`) onto that operation as `region_link` and
/// `link_depth`, where the template reads them to print the chain of nested
/// conditionals iteratively (#483, #1011). A conditional that starts no chain
/// gets a null link and depth 0. Nothing is decided here.
fn mark_region_links(json: &mut serde_json::Value) {
    match json {
        serde_json::Value::Object(fields) => {
            for value in fields.values_mut() {
                mark_region_links(value);
            }
            let Some(links) = fields
                .get("region_links")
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
            for (issued, link) in operations.iter_mut().zip(links) {
                let operation = &mut issued["operation"];
                if operation["operation"] != "conditional" {
                    continue;
                }
                operation["link_depth"] = link["depth"].as_u64().unwrap_or(0).into();
                operation["region_link"] = link;
            }
        }
        serde_json::Value::Array(items) => items.iter_mut().for_each(mark_region_links),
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
            apply_prepared_same_as(fields);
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
    mark_fold_in_place(program);
    mark_prepared_same_as(program);
    mark_fold_seeded(program);
    mark_fold_arms(program);
    mark_fold_binder_local(program);
}

/// Copy each fold's issued `fold_transition_seeded` (Solve IR's storage
/// layout: the inner folds of a transition kept in a carry's own storage
/// whose seed is that carry) onto each such inner fold as `seeded`, one flag
/// per carry, where the templates skip the seed copy. Nothing is decided
/// here.
fn mark_fold_seeded(program: &mut serde_json::Map<String, serde_json::Value>) {
    let Some(tables) = program
        .get("fold_transition_seeded")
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
    for (issued, table) in operations.iter_mut().zip(tables) {
        let Some(table) = table.as_array() else {
            continue;
        };
        let Some(inner) = issued["operation"]["transition"]["body"]["operations"].as_array_mut()
        else {
            continue;
        };
        mark_seeded(inner, table);
    }
}

/// Flag each (operation, carry) pair of `pairs` on that inner fold of
/// `inner` as `seeded`, one flag per carry.
fn mark_seeded(inner: &mut [serde_json::Value], pairs: &[serde_json::Value]) {
    for pair in pairs {
        let (Some(index), Some(carry)) = (as_index(&pair[0]), as_index(&pair[1])) else {
            continue;
        };
        let Some(fold) = inner.get_mut(index) else {
            continue;
        };
        let carries = fold["operation"]["destinations"]
            .as_array()
            .map_or(0, Vec::len);
        let seeded = &mut fold["operation"]["seeded"];
        if !seeded.is_array() {
            *seeded = serde_json::Value::Array(vec![false.into(); carries]);
        }
        if let Some(flag) = seeded.get_mut(carry) {
            *flag = true.into();
        }
    }
}

fn as_index(value: &serde_json::Value) -> Option<usize> {
    value.as_u64().and_then(|value| usize::try_from(value).ok())
}

/// Copy each fold's issued `fold_transition_arms` (Solve IR's storage
/// layout: the conditional links of a transition that keeps a carry in its
/// own storage, and how each arm prints there) onto those arms: each arm's
/// final `same_as` as `prepared_same_as`, `redundant` on its stores that
/// only write the carry back to itself, and `seeded` on its inner folds
/// seeded from the carry, then the same for the arms of its own links.
/// Nothing is decided here.
fn mark_fold_arms(program: &mut serde_json::Map<String, serde_json::Value>) {
    let Some(tables) = program
        .get("fold_transition_arms")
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
    for (issued, table) in operations.iter_mut().zip(tables) {
        if let Some(links) = table.as_array() {
            mark_arms(&mut issued["operation"]["transition"]["body"], links);
        }
    }
}

/// Apply the issued arm prints `links` to the conditionals of `body`.
fn mark_arms(body: &mut serde_json::Value, links: &[serde_json::Value]) {
    for link in links {
        let Some(operation) = as_index(&link["operation"]) else {
            continue;
        };
        for (side, field) in ["if_true", "otherwise"].into_iter().enumerate() {
            let arm = &mut body["operations"][operation]["operation"][field]["body"];
            if arm.is_object() {
                mark_arm(arm, &link["arms"][side]);
            }
        }
    }
}

/// Apply one arm's issued print to that arm's body.
fn mark_arm(arm: &mut serde_json::Value, print: &serde_json::Value) {
    if !print["same_as"].is_null() {
        arm["prepared_same_as"] = print["same_as"].clone();
    }
    let stores = print["redundant"].as_array().into_iter().flatten();
    for store in stores.filter_map(as_index) {
        if let Some(issued) = arm["operations"].get_mut(store) {
            issued["operation"]["redundant"] = true.into();
        }
    }
    if let (Some(pairs), Some(inner)) =
        (print["seeded"].as_array(), arm["operations"].as_array_mut())
    {
        mark_seeded(inner, pairs);
    }
    if let Some(nested) = print["arms"].as_array() {
        mark_arms(arm, nested);
    }
}

/// Copy each fold's issued `fold_transition_same_as` (Solve IR's storage
/// layout: the final `same_as` table of a transition that keeps an update
/// chain in a carry's own storage) onto that transition as
/// `prepared_same_as`; [`apply_prepared_same_as`] puts it in place of the
/// transition's own table once that table is lifted. Nothing is decided here.
fn mark_prepared_same_as(program: &mut serde_json::Map<String, serde_json::Value>) {
    let Some(tables) = program
        .get("fold_transition_same_as")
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
    for (issued, table) in operations.iter_mut().zip(tables) {
        if let (false, Some(body)) = (
            table.is_null(),
            issued["operation"]["transition"]["body"].as_object_mut(),
        ) {
            body.insert("prepared_same_as".to_owned(), table);
        }
    }
}

/// The issued final `same_as` of a transition (`prepared_same_as`, from
/// [`mark_prepared_same_as`]) replaces the transition's own, unchanged.
fn apply_prepared_same_as(program: &mut serde_json::Map<String, serde_json::Value>) {
    if let Some(table) = program.remove("prepared_same_as") {
        program.insert("same_as".to_owned(), table);
    }
}

/// Copy each fold's issued `fold_in_place` (Solve IR's storage layout: the
/// carried outputs its transition writes straight into the carried register)
/// onto that fold as `in_place`, where the templates read it, and its issued
/// `fold_unchanged` onto each named transition store as `redundant` (written
/// in place, that store only writes the carry back to itself). Nothing is
/// decided here.
fn mark_fold_in_place(program: &mut serde_json::Map<String, serde_json::Value>) {
    let Some(placed) = program
        .get("fold_in_place")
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
    for (issued, in_place) in operations.iter_mut().zip(placed) {
        if !in_place.is_null() {
            issued["operation"]["in_place"] = in_place;
        }
    }
    let Some(unchanged) = program
        .get("fold_unchanged")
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
    for (issued, stores) in operations.iter_mut().zip(unchanged) {
        let Some(stores) = stores.as_array() else {
            continue;
        };
        let body = &mut issued["operation"]["transition"]["body"]["operations"];
        for store in stores.iter().filter_map(serde_json::Value::as_u64) {
            if let Some(store) = usize::try_from(store)
                .ok()
                .and_then(|store| body.get_mut(store))
                .and_then(|store| store["operation"].as_object_mut())
            {
                store.insert("redundant".to_owned(), serde_json::Value::Bool(true));
            }
        }
    }
}

/// Borrow checked typed Real bit patterns from the serialized value view.
fn collect_literals(
    json: &serde_json::Value,
    literals: &mut BTreeMap<String, rumoca_ir_solve::SolveRealLiteralFacts>,
) {
    match json {
        serde_json::Value::Object(fields) => {
            if let (Some(kind), Some(bits)) = (
                fields.get("kind").and_then(serde_json::Value::as_str),
                fields.get("bits").and_then(serde_json::Value::as_u64),
            ) && let Ok(value) =
                serde_json::from_value::<rumoca_ir_solve::SolveValueKind>(json.clone())
                && let Some(facts) = value.real_literal_facts()
            {
                literals.insert(format!("{kind}:{bits}"), facts);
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
    let read = read_locals(&body);
    for line in lines.drain(..) {
        match void_candidate(line) {
            Some((name, unread, used)) => {
                out.push_str(if read.contains(name) { &used } else { &unread });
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
/// The generated locals `body` reads, in one pass over its identifiers: an
/// identifier is a maximal run of ASCII letters, digits and `_`, and an
/// occurrence is a read unless it is the `(void)` use itself, the
/// declaration `name[1] = {0};`, or the left-hand side of a plain `=`.
fn read_locals(body: &str) -> HashSet<&str> {
    let bytes = body.as_bytes();
    let identifier = |byte: u8| byte.is_ascii_alphanumeric() || byte == b'_';
    let mut read = HashSet::new();
    let mut start = 0;
    while start < bytes.len() {
        if !identifier(bytes[start]) {
            start += 1;
            continue;
        }
        let end = bytes[start..]
            .iter()
            .position(|&byte| !identifier(byte))
            .map_or(bytes.len(), |length| start + length);
        let name = &body[start..end];
        if name.starts_with("rumoca_galec_") && reads_occurrence(body, start, end) {
            read.insert(name);
        }
        start = end;
    }
    read
}

/// Whether the identifier at `start..end` of `body` is read there.
fn reads_occurrence(body: &str, start: usize, end: usize) -> bool {
    if body[..start].ends_with("(void)") {
        return false;
    }
    let tail = &body[end..];
    if tail.starts_with("[1] = {0};") {
        return false;
    }
    let assigned = tail
        .strip_prefix('[')
        .and_then(|index| index.split_once(']'))
        .map(|(_, after)| after.trim_start())
        .is_some_and(|after| after.starts_with('=') && !after.starts_with("=="));
    !assigned
}

/// Copy each fold's issued `fold_binder_local` (Solve IR's storage layout:
/// the binder axes that are C locals of the fold's own scope) onto that fold
/// as `binder_local`, where the templates read it. Nothing is decided here.
fn mark_fold_binder_local(program: &mut serde_json::Map<String, serde_json::Value>) {
    let Some(placed) = program
        .get("fold_binder_local")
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
    for (issued, local) in operations.iter_mut().zip(placed) {
        if !local.is_null() {
            issued["operation"]["binder_local"] = local;
        }
    }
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

    /// A local whose name prefixes a read local is not read by that read.
    #[test]
    fn a_longer_name_is_not_a_read_of_its_prefix() {
        let text = format!(
            "void f(void) {{\n{}{}    rumoca_galec_r1[0] = 1.0f;\n    g(rumoca_galec_r10);\n}}\n",
            candidate("rumoca_galec_r1"),
            candidate("rumoca_galec_r10")
        );
        let out = drop_needless_void_uses(&text);
        assert!(out.contains("(void)rumoca_galec_r1;\n"), "{out}");
        assert!(!out.contains("(void)rumoca_galec_r10;"), "{out}");
    }

    /// One function with thousands of candidates resolves in one pass over
    /// its body: every even local is read, every odd one only assigned.
    #[test]
    fn a_long_function_resolves_every_candidate() {
        let count = 20_000;
        let mut text = String::from("void f(void) {\n");
        for k in 0..count {
            text.push_str(&candidate(&format!("rumoca_galec_r{k}")));
        }
        for k in 0..count {
            if k % 2 == 0 {
                text.push_str(&format!("    g(rumoca_galec_r{k});\n"));
            } else {
                text.push_str(&format!("    rumoca_galec_r{k}[0] = 1.0f;\n"));
            }
        }
        text.push_str("}\n");
        let out = drop_needless_void_uses(&text);
        assert!(!out.contains(VOID_CANDIDATE));
        for k in [0, 1, 2, 9_999, 19_998, 19_999] {
            let kept = out.contains(&format!("(void)rumoca_galec_r{k};\n"));
            assert_eq!(kept, k % 2 == 1, "rumoca_galec_r{k}");
        }
    }

    #[test]
    fn untagged_text_is_returned_byte_exact() {
        let text = "void f(void) {\n    float rumoca_galec_r0[1] = {0}; (void)rumoca_galec_r0;\n    \
                    g(rumoca_galec_r0);\n}\n";
        assert_eq!(drop_needless_void_uses(text), text);
    }
}
