use super::*;
use crate::{SolveIntegerDomain, SolveRealFormat, SolveScalarType};
use rumoca_core::SourceId;

type LocalSources = Result<Vec<SolveAlgorithmCodeRef>, SolveProgramConstructionError>;

fn span(start: usize) -> Span {
    Span::from_offsets(
        SourceId::from_source_name("algorithm_block.alg"),
        start,
        start + 1,
    )
}

fn profile() -> SolveArithmeticProfile {
    SolveArithmeticProfile::construct(
        SolveRealFormat::Binary32,
        SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into()).unwrap(),
    )
}

fn real() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(profile()))
}

fn source(kind: SolveAlgorithmCodeEntityKind, name: &str, start: usize) -> SolveAlgorithmCodeRef {
    SolveAlgorithmCodeRef::construct(kind, name, span(start))
}

fn slot(
    storage: SolveStorageClass,
    access: SolveSlotAccess,
    kind: SolveAlgorithmCodeEntityKind,
    name: &str,
    start: usize,
) -> SolveBlockSlotDeclaration {
    SolveBlockSlotDeclaration::construct(real(), storage, access, source(kind, name, start))
}

fn block_slots() -> Vec<SolveBlockSlotDeclaration> {
    vec![
        slot(
            SolveStorageClass::Input,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Interface,
            "u",
            1,
        ),
        slot(
            SolveStorageClass::PersistentState,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Protected,
            "x",
            2,
        ),
    ]
}

fn no_locals(_: &mut TypedProgramBuilder<'_>, _: &[ProgramSlot<'_>]) -> LocalSources {
    Ok(Vec::new())
}

fn one_local(builder: &mut TypedProgramBuilder<'_>, _: &[ProgramSlot<'_>]) -> LocalSources {
    builder.declare_slot(
        real(),
        SolveStorageClass::MethodLocal,
        SolveSlotAccess::ReadWrite,
        span(10),
    )?;
    Ok(vec![source(
        SolveAlgorithmCodeEntityKind::MethodLocal,
        "DoStep.tmp",
        10,
    )])
}

fn defaults<'p>(
    kind: SolveBlockMethodKind,
    builder: &mut TypedProgramBuilder<'p>,
    slots: &[ProgramSlot<'p>],
) -> LocalSources {
    let index = match kind {
        SolveBlockMethodKind::InitializeInputs => 0,
        SolveBlockMethodKind::InitializeStatesAndOutputs if slots.len() > 1 => 1,
        _ => return Ok(Vec::new()),
    };
    let zero = builder.constant(crate::SolveValue::real(profile(), 0.0), span(15))?;
    builder.store(slots[index], zero, span(15))?;
    Ok(Vec::new())
}

#[test]
fn future_reads_missing_writes_and_false_constant_bindings_are_rejected() {
    use SolveBlockMethodKind as Method;
    let future =
        SolveAlgorithmBlock::construct(profile(), block_slots(), |kind, builder, slots| {
            if kind == Method::InitializeConstants {
                builder.load(slots[1], span(7))?;
            }
            defaults(kind, builder, slots)
        });
    assert_eq!(future.unwrap_err().source_span(), Some(span(7)));
    let missing =
        SolveAlgorithmBlock::construct(profile(), block_slots(), |kind, builder, slots| {
            if kind == Method::InitializeStatesAndOutputs {
                return Ok(Vec::new());
            }
            defaults(kind, builder, slots)
        });
    assert_eq!(missing.unwrap_err().source_span(), Some(span(2)));
    let mut slots = block_slots();
    slots[1].storage = SolveStorageClass::Output;
    slots[1].source.kind = SolveAlgorithmCodeEntityKind::BlockConstant;
    assert!(matches!(
        SolveAlgorithmBlock::construct(profile(), slots, defaults),
        Err(SolveAlgorithmBlockConstructionError::SourceKindMismatch { .. })
    ));
}

#[test]
fn six_methods_share_the_block_slot_prefix() {
    let block =
        SolveAlgorithmBlock::construct(
            profile(),
            block_slots(),
            |kind, builder, slots| match kind {
                SolveBlockMethodKind::DoStep => one_local(builder, slots),
                _ => defaults(kind, builder, slots),
            },
        )
        .expect("checked block");
    assert_eq!(block.slots().len(), 2);
    let kinds = block.methods().map(SolveBlockMethod::kind);
    assert_eq!(kinds, SolveBlockMethodKind::ALL);
    for method in block.methods() {
        let declared = method.program().slots();
        for (index, expected) in block.slots().iter().enumerate() {
            assert_eq!(declared[index].id().index(), index);
            assert_eq!(declared[index].storage(), expected.storage());
            assert_eq!(declared[index].provenance(), expected.source().span());
        }
    }
    assert!(
        block
            .method(SolveBlockMethodKind::InitializeConstants)
            .local_sources()
            .is_empty()
    );
    assert_eq!(block.do_step().local_sources().len(), 1);
    assert_eq!(block.do_step().program().slots().len(), 3);
}

#[test]
fn block_table_rejects_method_local_and_previous_state() {
    for storage in [
        SolveStorageClass::MethodLocal,
        SolveStorageClass::PreviousState,
    ] {
        let mut slots = block_slots();
        slots.push(slot(
            storage,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Protected,
            "bad",
            3,
        ));
        let error = SolveAlgorithmBlock::construct(profile(), slots, |_, builder, slots| {
            no_locals(builder, slots)
        })
        .expect_err("block storage is refused at its declaration");
        assert_eq!(error.source_span(), Some(span(3)));
        assert_eq!(
            error,
            SolveAlgorithmBlockConstructionError::UnsupportedBlockStorage {
                provenance: span(3)
            }
        );
    }
}

#[test]
fn method_cannot_declare_block_storage() {
    let persistent_in_method =
        |builder: &mut TypedProgramBuilder<'_>, _: &[ProgramSlot<'_>]| -> LocalSources {
            builder.declare_slot(
                real(),
                SolveStorageClass::PersistentState,
                SolveSlotAccess::ReadWrite,
                span(20),
            )?;
            Ok(Vec::new())
        };
    assert_eq!(
        SolveAlgorithmBlock::construct(
            profile(),
            block_slots(),
            |kind, builder, slots| match kind {
                SolveBlockMethodKind::InitializeDependentParameters =>
                    persistent_in_method(builder, slots),
                _ => no_locals(builder, slots),
            }
        ),
        Err(
            SolveAlgorithmBlockConstructionError::MethodOwnedBlockStorage {
                method: SolveBlockMethodKind::InitializeDependentParameters,
                provenance: span(20),
            }
        )
    );
}

#[test]
fn local_sources_pair_one_to_one_with_locals() {
    let unsourced_local =
        |builder: &mut TypedProgramBuilder<'_>, _: &[ProgramSlot<'_>]| -> LocalSources {
            builder.declare_slot(
                real(),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                span(30),
            )?;
            Ok(Vec::new())
        };
    assert_eq!(
        SolveAlgorithmBlock::construct(
            profile(),
            block_slots(),
            |kind, builder, slots| match kind {
                SolveBlockMethodKind::InitializeConstants => unsourced_local(builder, slots),
                _ => no_locals(builder, slots),
            }
        ),
        Err(SolveAlgorithmBlockConstructionError::LocalSourceCount {
            method: SolveBlockMethodKind::InitializeConstants,
        })
    );
}

#[test]
fn source_kinds_match_storage() {
    let local_named_as_block =
        |builder: &mut TypedProgramBuilder<'_>, _: &[ProgramSlot<'_>]| -> LocalSources {
            builder.declare_slot(
                real(),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                span(40),
            )?;
            Ok(vec![source(
                SolveAlgorithmCodeEntityKind::Protected,
                "x2",
                40,
            )])
        };
    assert_eq!(
        SolveAlgorithmBlock::construct(
            profile(),
            block_slots(),
            |kind, builder, slots| match kind {
                SolveBlockMethodKind::DoStep => local_named_as_block(builder, slots),
                _ => no_locals(builder, slots),
            }
        ),
        Err(SolveAlgorithmBlockConstructionError::SourceKindMismatch {
            provenance: span(40)
        })
    );

    let mut slots = block_slots();
    slots.push(slot(
        SolveStorageClass::Output,
        SolveSlotAccess::ReadWrite,
        SolveAlgorithmCodeEntityKind::MethodLocal,
        "y",
        41,
    ));
    assert_eq!(
        SolveAlgorithmBlock::construct(profile(), slots, |_, builder, slots| no_locals(
            builder, slots
        )),
        Err(SolveAlgorithmBlockConstructionError::SourceKindMismatch {
            provenance: span(41)
        })
    );
}

#[test]
fn sources_are_injective_across_methods() {
    assert_eq!(
        SolveAlgorithmBlock::construct(
            profile(),
            block_slots(),
            |kind, builder, slots| match kind {
                SolveBlockMethodKind::InitializeConstants => one_local(builder, slots),
                SolveBlockMethodKind::DoStep => one_local(builder, slots),
                _ => no_locals(builder, slots),
            }
        ),
        Err(SolveAlgorithmBlockConstructionError::DuplicateSource {
            provenance: span(10)
        })
    );
}

#[test]
fn missing_provenance_is_reported_against_its_method() {
    let mut slots = block_slots();
    slots.push(SolveBlockSlotDeclaration::construct(
        real(),
        SolveStorageClass::Output,
        SolveSlotAccess::ReadWrite,
        SolveAlgorithmCodeRef::construct(SolveAlgorithmCodeEntityKind::Interface, "y", Span::DUMMY),
    ));
    assert_eq!(
        SolveAlgorithmBlock::construct(profile(), slots, |_, builder, slots| no_locals(
            builder, slots
        )),
        Err(SolveAlgorithmBlockConstructionError::Program {
            method: SolveBlockMethodKind::InitializeConstants,
            error: SolveProgramConstructionError::MissingProvenance,
        })
    );
}

#[test]
fn method_local_source_requires_the_declared_provenance() {
    for source_span in [Span::DUMMY, span(11)] {
        let mismatched =
            |builder: &mut TypedProgramBuilder<'_>, _: &[ProgramSlot<'_>]| -> LocalSources {
                builder.declare_slot(
                    real(),
                    SolveStorageClass::MethodLocal,
                    SolveSlotAccess::ReadWrite,
                    span(10),
                )?;
                Ok(vec![SolveAlgorithmCodeRef::construct(
                    SolveAlgorithmCodeEntityKind::MethodLocal,
                    "DoStep.tmp",
                    source_span,
                )])
            };
        assert_eq!(
            SolveAlgorithmBlock::construct(profile(), block_slots(), |kind, builder, slots| {
                match kind {
                    SolveBlockMethodKind::DoStep => mismatched(builder, slots),
                    _ => no_locals(builder, slots),
                }
            }),
            Err(
                SolveAlgorithmBlockConstructionError::LocalSourceProvenance {
                    method: SolveBlockMethodKind::DoStep,
                    provenance: span(10),
                }
            )
        );
    }
}

#[test]
fn block_storage_cannot_refine_a_function_or_statement() {
    for kind in [
        SolveAlgorithmCodeEntityKind::Function,
        SolveAlgorithmCodeEntityKind::Statement,
    ] {
        let slots = vec![slot(
            SolveStorageClass::Input,
            SolveSlotAccess::ReadWrite,
            kind,
            "u",
            50,
        )];
        assert_eq!(
            SolveAlgorithmBlock::construct(profile(), slots, |_, builder, slots| no_locals(
                builder, slots
            )),
            Err(SolveAlgorithmBlockConstructionError::SourceKindMismatch {
                provenance: span(50)
            })
        );
    }
}

#[test]
fn changing_provenance_cannot_duplicate_one_qualified_entity() {
    let slots = vec![
        slot(
            SolveStorageClass::Input,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Interface,
            "u",
            1,
        ),
        slot(
            SolveStorageClass::Input,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Interface,
            "u",
            2,
        ),
    ];
    assert_eq!(
        SolveAlgorithmBlock::construct(profile(), slots, |_, builder, slots| no_locals(
            builder, slots
        )),
        Err(SolveAlgorithmBlockConstructionError::DuplicateSource {
            provenance: span(2)
        })
    );
}

#[test]
fn distinct_declarations_and_locals_are_accepted() {
    let slots = vec![
        slot(
            SolveStorageClass::Input,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Interface,
            "u",
            1,
        ),
        slot(
            SolveStorageClass::PersistentState,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::CompartmentMember,
            "filter.state",
            2,
        ),
        slot(
            SolveStorageClass::TunableParameter,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeEntityKind::Protected,
            "gain",
            3,
        ),
    ];
    let startup_local =
        |builder: &mut TypedProgramBuilder<'_>, _: &[ProgramSlot<'_>]| -> LocalSources {
            builder.declare_slot(
                real(),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                span(60),
            )?;
            Ok(vec![source(
                SolveAlgorithmCodeEntityKind::MethodLocal,
                "InitializeConstants.tmp",
                60,
            )])
        };
    let block =
        SolveAlgorithmBlock::construct(profile(), slots, |kind, builder, slots| match kind {
            SolveBlockMethodKind::InitializeConstants => startup_local(builder, slots),
            SolveBlockMethodKind::InitializeTunableParameters => {
                let gain = builder.constant(crate::SolveValue::real(profile(), 1.0), span(8))?;
                builder.store(slots[2], gain, span(8))?;
                Ok(Vec::new())
            }
            SolveBlockMethodKind::DoStep => one_local(builder, slots),
            _ => defaults(kind, builder, slots),
        })
        .expect("distinct declarations and locals");
    assert_eq!(block.slots().len(), 3);
    assert_eq!(
        block
            .method(SolveBlockMethodKind::InitializeConstants)
            .local_sources()
            .len(),
        1
    );
    assert_eq!(block.do_step().local_sources().len(), 1);
    assert_eq!(
        block.do_step().local_sources()[0].identity(),
        (SolveAlgorithmCodeEntityKind::MethodLocal, "DoStep.tmp")
    );
}

#[test]
fn signal_status_slots_carry_derived_provenance() {
    let status = |kind: SolveAlgorithmCodeEntityKind| {
        SolveBlockSlotDeclaration::construct(
            SolveValueType::scalar(SolveScalarType::Boolean),
            SolveStorageClass::SignalStatus,
            SolveSlotAccess::ReadWrite,
            source(kind, "ErrorSignalStatus.NAN", 50),
        )
    };
    let construct = |slots| SolveAlgorithmBlock::construct(profile(), slots, defaults);
    let mut slots = block_slots();
    slots.push(status(SolveAlgorithmCodeEntityKind::ErrorSignalStatus));
    assert!(construct(slots).is_ok());

    // A status bit is not a checked interface declaration.
    let mut slots = block_slots();
    slots.push(status(SolveAlgorithmCodeEntityKind::Interface));
    assert_eq!(
        construct(slots),
        Err(SolveAlgorithmBlockConstructionError::SourceKindMismatch {
            provenance: span(50)
        })
    );

    // Nor is declared state derived status.
    let mut slots = block_slots();
    slots.push(slot(
        SolveStorageClass::PersistentState,
        SolveSlotAccess::ReadWrite,
        SolveAlgorithmCodeEntityKind::ErrorSignalStatus,
        "z",
        51,
    ));
    assert_eq!(
        construct(slots),
        Err(SolveAlgorithmBlockConstructionError::SourceKindMismatch {
            provenance: span(51)
        })
    );
}

#[test]
fn declared_escapes_name_signal_status_slots() {
    let mut slots = block_slots();
    slots.push(SolveBlockSlotDeclaration::construct(
        SolveValueType::scalar(SolveScalarType::Boolean),
        SolveStorageClass::SignalStatus,
        SolveSlotAccess::ReadWrite,
        source(
            SolveAlgorithmCodeEntityKind::ErrorSignalStatus,
            "ErrorSignalStatus.NAN",
            50,
        ),
    ));
    let block = SolveAlgorithmBlock::construct(profile(), slots, defaults).unwrap();
    let block = block
        .with_method_escapes(SolveBlockMethodKind::DoStep, [2, 2])
        .unwrap();
    assert_eq!(block.do_step().escapes(), [2]);
    assert!(
        block
            .method(SolveBlockMethodKind::InitializeConstants)
            .escapes()
            .is_empty()
    );
    assert_eq!(
        block.with_method_escapes(SolveBlockMethodKind::InitializeConstants, [1]),
        Err(
            SolveAlgorithmBlockConstructionError::EscapeNotSignalStatus {
                method: SolveBlockMethodKind::InitializeConstants,
                slot: 1
            }
        )
    );
}

/// A block with two signal status slots and one function whose body declares
/// its two status bits first, built with the status bindings `bindings`
/// derives from its function table.
fn block_with_one_function(
    bindings: impl FnOnce(&SolvePureCallTable) -> Vec<SolveStatusBinding>,
) -> Result<SolveAlgorithmBlock, SolveAlgorithmBlockConstructionError> {
    block_with_one_function_in(crate::SolvePureCallForms::Primal, bindings)
}

/// [`block_with_one_function`] with its function table derived in `forms`.
fn block_with_one_function_in(
    forms: crate::SolvePureCallForms,
    bindings: impl FnOnce(&SolvePureCallTable) -> Vec<SolveStatusBinding>,
) -> Result<SolveAlgorithmBlock, SolveAlgorithmBlockConstructionError> {
    use crate::{SolvePureCallIdentity, SolvePureCallOutput, SolveValue};
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let status = |name: &str, start| {
        SolveBlockSlotDeclaration::construct(
            boolean.clone(),
            SolveStorageClass::SignalStatus,
            SolveSlotAccess::ReadWrite,
            source(SolveAlgorithmCodeEntityKind::ErrorSignalStatus, name, start),
        )
    };
    let table = SolvePureCallTable::construct_with_forms(profile(), forms, |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::MIN),
            vec![real()],
            vec![
                SolvePureCallOutput::result(boolean.clone()),
                SolvePureCallOutput::result(boolean.clone()),
            ],
            span(60),
            |builder, _, outputs| {
                let clear = builder.constant(SolveValue::boolean(false), span(61))?;
                for &output in outputs {
                    let local = builder.declare_slot(
                        boolean.clone(),
                        SolveStorageClass::MethodLocal,
                        SolveSlotAccess::ReadWrite,
                        span(62),
                    )?;
                    builder.store(local, clear, span(63))?;
                    let value = builder.load(local, span(64))?;
                    builder.store(output, value, span(65))?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let bindings = bindings(&table);
    let mut slots = block_slots();
    slots.push(status("ErrorSignalStatus.OVERFLOW", 50));
    slots.push(status("ErrorSignalStatus.NAN", 51));
    SolveAlgorithmBlock::construct_with_functions(
        profile(),
        slots,
        SolveBlockFunctions {
            table,
            sources: vec![source(SolveAlgorithmCodeEntityKind::Function, "f", 60)],
            status_bindings: bindings,
        },
        defaults,
    )
}

/// The status slot ids of the only owner: inputs (1), outputs (2), then the
/// two status locals.
fn owner_slots(table: &SolvePureCallTable) -> (crate::SolvePureCallOwnerId, Vec<SolveSlotId>) {
    let owner = &table.owners()[0];
    (
        owner.id(),
        owner
            .body()
            .slots()
            .iter()
            .map(crate::SolveSlot::id)
            .collect(),
    )
}

/// A block's functions are primal: a table that derives directional owners
/// is refused, and a block without functions issues an empty primal table.
#[test]
fn a_block_issues_its_functions_primal() {
    let bind = |table: &SolvePureCallTable| {
        let (owner, slots) = owner_slots(table);
        vec![SolveStatusBinding::new(owner, vec![slots[3], slots[4]])]
    };
    let primal = block_with_one_function(bind).unwrap();
    assert_eq!(
        primal.functions().forms(),
        crate::SolvePureCallForms::Primal
    );
    assert!(
        primal
            .functions()
            .owners()
            .iter()
            .all(|owner| owner.directional().is_none())
    );
    assert_eq!(
        block_with_one_function_in(crate::SolvePureCallForms::PrimalAndDirectional, bind),
        Err(SolveAlgorithmBlockConstructionError::FunctionTableForms)
    );
    let empty = SolveAlgorithmBlock::construct(profile(), block_slots(), defaults).unwrap();
    assert_eq!(empty.functions().forms(), crate::SolvePureCallForms::Primal);
}

/// Regression: a binding must cover every function owner
/// once and name exactly its canonical status channels in signal order.
#[test]
fn status_bindings_must_name_each_owners_canonical_channels() {
    let bind = |pick: fn(&[SolveSlotId]) -> Vec<SolveSlotId>| {
        move |table: &SolvePureCallTable| {
            let (owner, slots) = owner_slots(table);
            vec![SolveStatusBinding::new(owner, pick(&slots))]
        }
    };
    assert!(block_with_one_function(bind(|s| vec![s[3], s[4]])).is_ok());
    let refused = |result: Result<SolveAlgorithmBlock, SolveAlgorithmBlockConstructionError>| {
        matches!(
            result,
            Err(SolveAlgorithmBlockConstructionError::StatusBinding { .. })
        )
    };
    // Omitted owner.
    assert!(refused(block_with_one_function(|_| Vec::new())));
    // An owner outside the table.
    let unknown = block_with_one_function(|table| {
        let (_, slots) = owner_slots(table);
        vec![SolveStatusBinding::new(
            crate::SolvePureCallOwnerId::LIFECYCLE_METHOD,
            vec![slots[3], slots[4]],
        )]
    });
    assert!(matches!(
        unknown,
        Err(SolveAlgorithmBlockConstructionError::StatusBindingUnknownOwner { .. })
    ));
    assert!(
        unknown
            .unwrap_err()
            .to_string()
            .contains("function table lacks")
    );
    // Repeated slot, permuted channels, and another local (an output slot).
    assert!(refused(block_with_one_function(bind(|s| vec![s[3], s[3]]))));
    assert!(refused(block_with_one_function(bind(|s| vec![s[4], s[3]]))));
    assert!(refused(block_with_one_function(bind(|s| vec![s[1], s[4]]))));
    // Too few channels.
    assert!(refused(block_with_one_function(bind(|s| vec![s[3]]))));
    // The same owner bound twice.
    assert!(refused(block_with_one_function(|table| {
        let (owner, slots) = owner_slots(table);
        vec![
            SolveStatusBinding::new(owner, vec![slots[3], slots[4]]),
            SolveStatusBinding::new(owner, vec![slots[3], slots[4]]),
        ]
    })));
}

fn bound_function_block() -> SolveAlgorithmBlock {
    block_with_one_function(|table| {
        let (owner, slots) = owner_slots(table);
        vec![SolveStatusBinding::new(owner, vec![slots[3], slots[4]])]
    })
    .expect("canonical status binding")
}

fn digest(block: &SolveAlgorithmBlock) -> SolveAlgorithmBlockDigest {
    block
        .digest()
        .expect("a checked block has a canonical wire form")
}

#[test]
fn digest_is_a_pure_function_of_block_content() {
    // Two independent constructions, including a function owner and its
    // status binding, so call sites go through their owner-id wire form.
    let first = digest(&bound_function_block());
    assert_eq!(first, digest(&bound_function_block()));
    let hex = first.to_string();
    assert_eq!(hex.len(), 64, "{hex}");
    assert!(
        hex.bytes()
            .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte)),
        "{hex}"
    );
    let printed = first
        .as_bytes()
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect::<String>();
    assert_eq!(hex, printed);
}

#[test]
fn digest_separates_blocks_that_differ_only_in_content() {
    let base =
        || {
            SolveAlgorithmBlock::construct(profile(), block_slots(), |kind, builder, slots| {
                match kind {
                    SolveBlockMethodKind::DoStep => one_local(builder, slots),
                    _ => defaults(kind, builder, slots),
                }
            })
            .expect("checked block")
        };
    let reference = digest(&base());
    assert_eq!(reference, digest(&base()));

    // A different DoStep body.
    let body =
        SolveAlgorithmBlock::construct(profile(), block_slots(), defaults).expect("checked block");
    // The same table with one slot renamed.
    let mut renamed_slots = block_slots();
    renamed_slots[1] = slot(
        SolveStorageClass::PersistentState,
        SolveSlotAccess::ReadWrite,
        SolveAlgorithmCodeEntityKind::Protected,
        "y",
        2,
    );
    let renamed = SolveAlgorithmBlock::construct(
        profile(),
        renamed_slots,
        |kind, builder, slots| match kind {
            SolveBlockMethodKind::DoStep => one_local(builder, slots),
            _ => defaults(kind, builder, slots),
        },
    )
    .expect("checked block");
    // The same entity cited at another span: the C prints that trace.
    let mut moved_slots = block_slots();
    moved_slots[1] = slot(
        SolveStorageClass::PersistentState,
        SolveSlotAccess::ReadWrite,
        SolveAlgorithmCodeEntityKind::Protected,
        "x",
        3,
    );
    let moved =
        SolveAlgorithmBlock::construct(profile(), moved_slots, |kind, builder, slots| match kind {
            SolveBlockMethodKind::DoStep => one_local(builder, slots),
            _ => defaults(kind, builder, slots),
        })
        .expect("checked block");
    for (label, changed) in [("body", body), ("name", renamed), ("span", moved)] {
        assert_ne!(reference, digest(&changed), "{label}");
    }

    // A declared escape set is block content too.
    let escaped = bound_function_block()
        .with_method_escapes(SolveBlockMethodKind::DoStep, [2])
        .expect("slot 2 is a signal status slot");
    assert_ne!(digest(&bound_function_block()), digest(&escaped));
}

#[test]
fn digest_ignores_the_source_path_but_not_the_byte_range() {
    // The generated C is byte-identical from any checkout, so the digest it
    // prints may not hash the source path behind a span's `SourceId`.
    let input_at = |path: &str, start: usize| {
        let span = Span::from_offsets(SourceId::from_source_name(path), start, start + 1);
        SolveBlockSlotDeclaration::construct(
            real(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadWrite,
            SolveAlgorithmCodeRef::construct(SolveAlgorithmCodeEntityKind::Interface, "u", span),
        )
    };
    let block = |slot| {
        SolveAlgorithmBlock::construct(profile(), vec![slot], defaults).expect("checked block")
    };
    let home = digest(&block(input_at("/home/alice/models/M.mo", 1)));
    assert_eq!(
        home,
        digest(&block(input_at(r"D:\runner\checkout\models\M.mo", 1)))
    );
    assert_ne!(home, digest(&block(input_at("/home/alice/models/M.mo", 2))));
}

/// An owner no method calls is at level 1, and the deepest level of a block
/// with functions is at least 1.
#[test]
fn an_uncalled_function_owner_is_at_level_one() {
    let levels = bound_function_block().call_levels();
    assert_eq!(levels.levels(), [1]);
    assert_eq!(levels.level(0), Some(1));
    assert_eq!(levels.level(1), None);
    assert_eq!(levels.deepest(), 1);
}

/// Exercise root construction without the projection's earlier EL007 check.
#[test]
fn nested_loop_steps_must_fit_the_block_integer_domain() {
    for step in [i64::from(i32::MIN), i64::from(i32::MAX)] {
        with_loop_step(step).expect("an in-profile stride is legal");
    }
    for step in [i64::from(i32::MIN) - 1, i64::from(i32::MAX) + 1] {
        assert_eq!(
            with_loop_step(step).unwrap_err(),
            SolveAlgorithmBlockConstructionError::LoopStepOutOfDomain {
                provenance: span(23)
            }
        );
    }
}

fn with_loop_step(step: i64) -> Result<SolveAlgorithmBlock, SolveAlgorithmBlockConstructionError> {
    use rumoca_core::{IndexBinderProvenance, StructuredIndexBinder, StructuredIndexDomain};

    let domain = |step| StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: String::from("i"),
            lower: 1,
            upper: 1,
            step,
        }],
    };
    SolveAlgorithmBlock::construct(profile(), block_slots(), |kind, builder, slots| {
        if kind != SolveBlockMethodKind::DoStep {
            return defaults(kind, builder, slots);
        }
        let seed = builder.load(slots[0], span(20))?;
        let result = builder.fold(
            domain(1),
            &[seed],
            &[],
            span(21),
            |outer, args, _, _, out| {
                let start = outer.load(args[0], span(22))?;
                let result = outer.fold(
                    domain(step),
                    &[start],
                    &[],
                    span(23),
                    |inner, args, _, _, out| {
                        let value = inner.load(args[0], span(24))?;
                        inner.store(out[0], value, span(25))
                    },
                )?;
                outer.store(out[0], result[0], span(26))
            },
        )?;
        builder.store(slots[1], result[0], span(27))?;
        Ok(Vec::new())
    })
}
