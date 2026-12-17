//! A fold whose transition is an inner fold seeded from the carry, built
//! directly in Solve IR and rendered through the embedded C template twice:
//! with the carry homes issued (the inner fold writes the outer carry, with
//! no seed copy and no store back) and with none (both carries staged).
//!
//! The inner pass writes `w[j + o * (i - 1)]`. With `o = 2` the write at
//! inner pass 3 of outer pass 2 leaves `1:4`, after inner passes 1 and 2
//! have already written cells 3 and 4 of the homed outer carry. Both
//! renderings must raise the same fault, keep the published output and the
//! committed state of the last good step, and recover on the next legal
//! step with the same bits.

use std::fs;
use std::process::Command;

use minijinja::Value;
use rumoca_core::{IndexBinderProvenance, SourceId, SourceMap, Span};
use rumoca_core::{StructuredIndexBinder, StructuredIndexDomain};
use rumoca_ir_galec::ast as galec;
use rumoca_ir_galec::package::CheckedAlgorithmBlock;
use rumoca_ir_solve::{
    SolveAlgorithmBlock, SolveAlgorithmCodeEntityKind, SolveAlgorithmCodeRef,
    SolveArithmeticProfile, SolveBinaryOperator, SolveBlockSlotDeclaration, SolveFoldHome,
    SolveIntegerDomain, SolveOperation, SolveRealFormat, SolveRegisterId, SolveScalarType,
    SolveSlotAccess, SolveStorageClass, SolveValue, SolveValueType, TypedProgram,
};

use super::{create_environment, drop_needless_void_uses, solve_block_value};

const MODEL: &str = "NestProbe";

fn profile() -> SolveArithmeticProfile {
    SolveArithmeticProfile::construct(
        SolveRealFormat::Binary32,
        SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into()).expect("signed32"),
    )
}

fn span(offset: usize) -> Span {
    Span::from_offsets(
        SourceId::from_source_name("nest_probe.solve"),
        offset,
        offset + 1,
    )
}

fn slot(
    value_type: SolveValueType,
    storage: SolveStorageClass,
    access: SolveSlotAccess,
    kind: SolveAlgorithmCodeEntityKind,
    name: &str,
) -> SolveBlockSlotDeclaration {
    SolveBlockSlotDeclaration::construct(
        value_type,
        storage,
        access,
        SolveAlgorithmCodeRef::construct(kind, name, span(1)),
    )
}

fn domain(id: usize, name: &str, upper: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id,
            display_name: name.into(),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

/// The carry home a transition offers for its one carried vector: rooted
/// at its first load, through every operation of `kind`'s first result.
/// Solve checks it when the fold keeps it.
fn offered(
    transition: &TypedProgram,
    kind: fn(&SolveOperation) -> Option<SolveRegisterId>,
) -> Vec<Option<SolveFoldHome>> {
    let root = transition
        .operations()
        .iter()
        .find_map(|op| match op.operation() {
            SolveOperation::Load { destination, .. } => Some(*destination),
            _ => None,
        });
    let links: Vec<_> = transition
        .operations()
        .iter()
        .filter_map(|op| kind(op.operation()))
        .collect();
    vec![root.map(|root| SolveFoldHome::new(root, links))]
}

fn update_link(operation: &SolveOperation) -> Option<SolveRegisterId> {
    match operation {
        SolveOperation::UpdateElement { destination, .. } => Some(*destination),
        _ => None,
    }
}

fn fold_link(operation: &SolveOperation) -> Option<SolveRegisterId> {
    match operation {
        SolveOperation::Fold { destinations, .. } => destinations.first().copied(),
        _ => None,
    }
}

/// `w := v; for i in 1:3 loop for j in 1:4 loop w[j + o * (i - 1)] :=
/// 0.5 * w[j] + 1 end for end for; y := w; n := n + 1`, with both folds'
/// carry homes offered when `homed`.
fn nest_block(homed: bool) -> SolveAlgorithmBlock {
    let profile = profile();
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile));
    let vector = SolveValueType::tensor(SolveScalarType::real(profile), vec![4]).expect("v[4]");
    let slots = vec![
        slot(
            integer.clone(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            SolveAlgorithmCodeEntityKind::Interface,
            "o",
        ),
        slot(
            vector.clone(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            SolveAlgorithmCodeEntityKind::Interface,
            "v",
        ),
        slot(
            vector,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Interface,
            "y",
        ),
        slot(
            integer,
            SolveStorageClass::PersistentState,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Protected,
            "n",
        ),
    ];
    SolveAlgorithmBlock::construct(
        profile,
        slots,
        |builder, slots| {
            let start = builder.load(slots[1], span(2))?;
            builder.store(slots[2], start, span(2))?;
            let none = builder.constant(SolveValue::integer(profile, 0).expect("0"), span(2))?;
            builder.store(slots[3], none, span(2))?;
            Ok(Vec::new())
        },
        |_, _| Ok(Vec::new()),
        |builder, slots| {
            let offset = builder.load(slots[0], span(3))?;
            let seed = builder.load(slots[1], span(3))?;
            let carried = builder.fold(
                domain(0, "i", 3),
                &[seed],
                &[offset],
                span(4),
                |region, carried, captures, binders, outputs| {
                    let old = region.load(carried[0], span(5))?;
                    let offset = region.load(captures[0], span(5))?;
                    let i = region.load(binders[0], span(5))?;
                    let next = region.fold(
                        domain(1, "j", 4),
                        &[old],
                        &[offset, i],
                        span(6),
                        |body, carried, captures, binders, outputs| {
                            let cell = body.load(carried[0], span(7))?;
                            let offset = body.load(captures[0], span(7))?;
                            let i = body.load(captures[1], span(7))?;
                            let j = body.load(binders[0], span(7))?;
                            let one = body
                                .constant(SolveValue::integer(profile, 1).expect("1"), span(8))?;
                            let earlier =
                                body.binary(SolveBinaryOperator::Subtract, i, one, span(8))?;
                            let shift = body.binary(
                                SolveBinaryOperator::Multiply,
                                offset,
                                earlier,
                                span(8),
                            )?;
                            let at = body.binary(SolveBinaryOperator::Add, j, shift, span(8))?;
                            let here = body.project_element_dynamic(cell, &[j], span(9))?;
                            let half = body.constant(SolveValue::real(profile, 0.5), span(9))?;
                            let unit = body.constant(SolveValue::real(profile, 1.0), span(9))?;
                            let scaled =
                                body.binary(SolveBinaryOperator::Multiply, half, here, span(9))?;
                            let value =
                                body.binary(SolveBinaryOperator::Add, scaled, unit, span(9))?;
                            let updated = body.update_element(cell, value, &[at], span(10))?;
                            body.store(outputs[0], updated, span(10))
                        },
                    )?;
                    if homed {
                        region.retain_fold_homes(|body| offered(body, update_link));
                    }
                    region.store(outputs[0], next[0], span(11))
                },
            )?;
            if homed {
                builder.retain_fold_homes(|body| offered(body, fold_link));
            }
            builder.store(slots[2], carried[0], span(12))?;
            let count = builder.load(slots[3], span(13))?;
            let one = builder.constant(SolveValue::integer(profile, 1).expect("1"), span(13))?;
            let next = builder.binary(SolveBinaryOperator::Add, count, one, span(13))?;
            builder.store(slots[3], next, span(13))?;
            Ok(Vec::new())
        },
    )
    .expect("checked Solve block")
}

fn context(block: &SolveAlgorithmBlock) -> (Value, serde_json::Value) {
    let vector = |kind, name: &str| {
        let mut decl =
            galec::VariableDeclaration::scalar(galec::ScalarType::Real, galec::Name::ident(name));
        decl.dimensions = vec![galec::Dimension::Expr(galec::Expression::Integer(4))];
        galec::InterfaceVariable {
            kind,
            decl,
            start: Some(galec::Expression::Array(vec![
                galec::Expression::Real(0.0);
                4
            ])),
        }
    };
    let mut abi = galec::Block::new(galec::Name::ident(MODEL));
    abi.interface.push(galec::InterfaceVariable {
        kind: galec::InterfaceKind::Input,
        decl: galec::VariableDeclaration::scalar(
            galec::ScalarType::Integer,
            galec::Name::ident("o"),
        ),
        start: Some(galec::Expression::Integer(0)),
    });
    abi.interface.push(vector(galec::InterfaceKind::Input, "v"));
    abi.interface
        .push(vector(galec::InterfaceKind::Output, "y"));
    abi.protected.push(galec::ProtectedEntity {
        kind: galec::ProtectedKind::State,
        decl: galec::VariableDeclaration::scalar(
            galec::ScalarType::Integer,
            galec::Name::ident("n"),
        ),
        start: Some(galec::Expression::Integer(0)),
    });
    let checked = CheckedAlgorithmBlock::construct(abi).expect("probe header");
    let package = crate::codegen::solve_render_fixture_tests::package(&checked)
        .expect("checked header package");
    let sources = SourceMap::new();
    let view = crate::views::algorithm_code::AlgorithmCodeView::new(&package, &sources)
        .expect("header ABI view");
    let solve = serde_json::to_value(solve_block_value(block, &sources).expect("Solve view"))
        .expect("Solve view as JSON");
    (
        minijinja::context! {
            algorithm_code => Value::from_serialize(view),
            solve_block => Value::from_serialize(&solve),
            model_name => MODEL,
        },
        solve,
    )
}

/// Whether any issued fold in the view carries a `seeded` flag.
fn seeds_elided(json: &serde_json::Value) -> bool {
    match json {
        serde_json::Value::Object(fields) => {
            fields
                .get("seeded")
                .and_then(serde_json::Value::as_array)
                .is_some_and(|flags| flags.contains(&serde_json::Value::Bool(true)))
                || fields.values().any(seeds_elided)
        }
        serde_json::Value::Array(items) => items.iter().any(seeds_elided),
        _ => false,
    }
}

fn render(context: &Value, name: &str) -> String {
    let template = crate::templates::builtin_template_source("embedded-c-galec", name)
        .expect("built-in template");
    let text = create_environment()
        .template_from_str(template)
        .expect("valid template")
        .render(context.clone())
        .expect("render direct Solve fixture");
    drop_needless_void_uses(&text)
}

fn run(context: &Value) -> (String, String) {
    let source = render(context, "model.c.jinja");
    let directory = tempfile::tempdir().expect("C fixture directory");
    fs::write(directory.path().join(format!("{MODEL}.c")), &source).expect("C source");
    fs::write(
        directory.path().join(format!("{MODEL}.h")),
        render(context, "model.h.jinja"),
    )
    .expect("C header");
    fs::write(directory.path().join("main.c"), DRIVER).expect("driver");
    let executable = directory.path().join("nest-probe");
    let compile = Command::new("cc")
        .current_dir(directory.path())
        .args(["-O2", "-std=c99", "-ffp-contract=off", "-Wall", "-Werror"])
        .arg(format!("{MODEL}.c"))
        .arg("main.c")
        .arg("-o")
        .arg(&executable)
        .output()
        .expect("C99 compiler is required");
    assert!(
        compile.status.success(),
        "{}\n{source}",
        String::from_utf8_lossy(&compile.stderr)
    );
    let output = Command::new(&executable).output().expect("run C driver");
    assert!(output.status.success(), "{output:?}");
    (source, String::from_utf8_lossy(&output.stdout).into_owned())
}

/// Copy loops of a whole carry: `for (size_t k = 0; k < 4; ++k)`.
fn carry_copies(source: &str) -> usize {
    source.matches("for (size_t k = 0; k < 4; ++k)").count()
}

#[test]
fn a_homed_nested_carry_shares_the_staged_result_the_first_fault_and_recovery() {
    let homed = nest_block(true);
    let staged = nest_block(false);
    let (homed_context, homed_view) = context(&homed);
    let (staged_context, staged_view) = context(&staged);
    assert!(seeds_elided(&homed_view), "Solve issues the elided seed");
    assert!(!seeds_elided(&staged_view), "the control stages");
    let (homed_source, homed_run) = run(&homed_context);
    let (staged_source, staged_run) = run(&staged_context);
    // Staged: the outer seed and store back, the inner seed and store back,
    // and the inner update's copy of its aggregate. Homed: none of them
    // (both keep the startup and publication copies).
    assert_eq!(
        carry_copies(&staged_source),
        carry_copies(&homed_source) + 5,
        "{homed_source}"
    );
    assert_eq!(homed_run, staged_run);
    let rows: Vec<&str> = homed_run.lines().collect();
    assert_eq!(rows.len(), 3, "{homed_run}");
    // `y bits x4, n, status` after each step: a good step, then o = 2 faults
    // at inner pass 3 of outer pass 2 and keeps y and n, then o = 0 recovers.
    let fields = |row: &str| row.split(',').map(str::to_owned).collect::<Vec<_>>();
    let (good, faulted, recovered) = (fields(rows[0]), fields(rows[1]), fields(rows[2]));
    assert_eq!(good[4], "1");
    assert_eq!(good[5], "00000000");
    assert_eq!(
        faulted[..4],
        good[..4],
        "a fault keeps the published output"
    );
    assert_eq!(faulted[4], good[4], "a fault keeps the committed state");
    assert_eq!(faulted[5], "80000000", "the fault is raised");
    assert_eq!(recovered[..4], good[..4], "the next legal step recovers");
    assert_eq!(recovered[4], "2");
    assert_eq!(recovered[5], "00000000");
}

const DRIVER: &str = r#"
#include "NestProbe.h"
#include <inttypes.h>
#include <stdio.h>
#include <string.h>

static void row(const NestProbeState *s) {
    for (int k = 0; k < 4; ++k) {
        uint32_t bits = 0;
        memcpy(&bits, &s->y[k], sizeof bits);
        printf("%08" PRIx32 ",", bits);
    }
    printf("%d,%08" PRIx32 "\n", (int)s->n, (uint32_t)s->rumoca_galec_error_signal_status);
}

int main(void) {
    NestProbeState s;
    memset(&s, 0, sizeof s);
    NestProbe_startup(&s);
    for (int k = 0; k < 4; ++k) {
        s.v[k] = 1.0f + 0.25f * (float)k;
    }
    const int offsets[3] = {0, 2, 0};
    for (int step = 0; step < 3; ++step) {
        s.o = offsets[step];
        NestProbe_dostep(&s);
        row(&s);
    }
    return 0;
}
"#;
