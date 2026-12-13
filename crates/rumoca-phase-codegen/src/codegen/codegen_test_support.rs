use rumoca_ir_solve as solve;

pub(super) fn builtin_template(target: &str, template: &str) -> &'static str {
    crate::templates::builtin_target(target)
        .and_then(|target| target.template_source(template))
        .expect("built-in target template must exist")
}

/// Render a Solve template of a target that declares it reads the DAE, with
/// an empty DAE: the DAE-derived context is present, and empty, exactly as
/// the target's manifest requires.
pub(super) fn render_solve_template_with_empty_dae(
    problem: &rumoca_ir_solve::SolveProblem,
    artifacts: &rumoca_ir_solve::SolveArtifacts,
    template: &str,
    model_name: &str,
) -> Result<String, super::CodegenError> {
    let dae = rumoca_ir_dae::Dae::construct(rumoca_core::SourceMap::new(), |_| Ok(()))
        .expect("an empty DAE constructs");
    super::SolveTemplateRenderer::new_with_dae(problem, artifacts, &dae)?
        .render_with_name(template, model_name)
}

fn fixture_span() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("codegen_solve_fixture.mo"),
        1,
        2,
    )
}

fn full_pattern(size: usize) -> solve::StructuralPattern {
    let span = fixture_span();
    let provenance =
        solve::PatternProvenance::derived(solve::PatternDerivation::TensorOperand, span)
            .expect("fixture provenance");
    let dependencies = (0..size).map(|_| (0..size).collect()).collect::<Vec<_>>();
    solve::StructuralPattern::from_row_dependencies(size, size, &dependencies, provenance)
        .expect("fixture pattern")
}

pub(super) fn solve_problem_with_two_by_two_linsolve_derivative() -> solve::SolveProblem {
    let mut problem = solve::SolveProblem::default();
    problem.continuous.derivative_rhs = solve::ComputeBlock {
        nodes: vec![solve::ComputeNode::LinSolve {
            setup_ops: vec![
                solve::LinearOp::Const { dst: 0, value: 2.0 },
                solve::LinearOp::Const { dst: 1, value: 0.0 },
                solve::LinearOp::Const { dst: 2, value: 0.0 },
                solve::LinearOp::Const { dst: 3, value: 4.0 },
                solve::LinearOp::Const { dst: 4, value: 8.0 },
                solve::LinearOp::Const {
                    dst: 5,
                    value: 20.0,
                },
            ],
            matrix_start: 0,
            rhs_start: 4,
            n: 2,
            next_reg: 6,
            matrix_pattern: full_pattern(2),
            metadata: Default::default(),
            span: fixture_span(),
        }],
    };
    problem
}

/// A Solve problem whose continuous derivative block is the one scalar
/// `program`, for template tests that render one block.
pub(super) fn derivative_problem(program: Vec<solve::LinearOp>) -> solve::SolveProblem {
    let provenance = fixture_span()
        .require_provenance("codegen scalar program fixture")
        .expect("fixture span is source-backed");
    let block = solve::ScalarProgramBlock::with_source_span(vec![program], provenance)
        .expect("fixture scalar program is checked");
    let mut problem = solve::SolveProblem::default();
    problem.continuous.derivative_rhs = solve::ComputeBlock::from_scalar_program_block(block);
    problem
}
