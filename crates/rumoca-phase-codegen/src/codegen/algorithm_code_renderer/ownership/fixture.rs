//! The private printer control needs the same data as the public boundary
//! test in tests/integration/galec_c_solve_routing/fixture.rs. As with
//! solve_render_fixture_tests, each test crate owns its ordinary module.
use rumoca_ir_galec::ast as galec;
use rumoca_ir_galec::package::CheckedAlgorithmBlock;
pub(super) const MODEL: &str = "RoutingFixture";
/// A block whose DoStep computes `y := <rhs>` from an input `u`. Every
/// declaration and span is the same for each `rhs`.
pub(super) fn paired_fixture(rhs: galec::Expression) -> CheckedAlgorithmBlock {
    let variable = |kind, name| galec::InterfaceVariable {
        kind,
        decl: galec::VariableDeclaration::scalar(galec::ScalarType::Real, galec::Name::ident(name)),
        start: Some(galec::Expression::Real(0.0)),
    };
    let mut block = galec::Block::new(galec::Name::ident(MODEL));
    block.interface = vec![
        variable(galec::InterfaceKind::Input, "u"),
        variable(galec::InterfaceKind::Output, "y"),
    ];
    block.do_step.statements = vec![galec::Spanned::new(
        galec::Statement::Assignment {
            target: galec::Reference::state(galec::Name::ident("y")),
            value: rhs,
        },
        rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name("r.mo"), 0, 1),
    )];
    block.initialize_from_starts();
    CheckedAlgorithmBlock::construct(block).expect("paired fixture must be valid GALEC")
}

pub(super) fn u_times_or_plus(op: galec::BinaryOp, literal: f64) -> galec::Expression {
    galec::Expression::binary(
        op,
        galec::Expression::Ref(galec::Reference::state(galec::Name::ident("u"))),
        galec::Expression::Real(literal),
    )
}
