//! Admission of the explicit-RHS host targets, the built-in C and CasADi ODE
//! targets, on the issued ME refresh view.
//!
//! Each refusal here is decided on the same issued values the templates
//! print (`me_refresh`, its initialization view, the refresh plans and the
//! scalar programs), before any template renders, so a template never
//! decides what a target supports (it only prints an admitted view). A refusal
//! is anchored on the source of the offending block, or, for a shape of the
//! whole view, on the first refresh block.

use minijinja::Value;
use rumoca_core::Span;

use crate::errors::CodegenError;

/// The per-block sources of the issued refresh view; `None` when the renderer
/// was built without one.
type BlockSpans<'a> = Option<&'a [Option<Span>]>;

/// An issued view value, or its absence: a missing attribute or index is
/// `None`, never a sentinel value.
#[derive(Clone)]
struct Node(Option<Value>);

impl Node {
    fn of(value: &Value) -> Self {
        Self(Some(value.clone()))
    }

    fn attr(&self, name: &str) -> Self {
        Self(
            self.0
                .as_ref()
                .and_then(|value| value.get_attr(name).ok())
                .filter(|value| !value.is_undefined()),
        )
    }

    fn path(&self, names: &[&str]) -> Self {
        names
            .iter()
            .fold(self.clone(), |node, name| node.attr(name))
    }

    fn item(&self, index: usize) -> Self {
        Self(
            self.0
                .as_ref()
                .and_then(|value| value.get_item(&Value::from(index)).ok())
                .filter(|value| !value.is_undefined()),
        )
    }

    fn exists(&self) -> bool {
        self.0.is_some()
    }

    /// Jinja truthiness: present, not none, and true.
    fn truthy(&self) -> bool {
        self.0
            .as_ref()
            .is_some_and(|value| !value.is_none() && value.is_true())
    }

    fn number(&self) -> usize {
        self.0.as_ref().and_then(Value::as_usize).unwrap_or(0)
    }

    fn text(&self) -> Option<String> {
        self.0
            .as_ref()
            .and_then(|value| value.as_str().map(str::to_owned))
    }

    /// The members of a sequence; an absent value has none.
    fn items(&self) -> Vec<Self> {
        match self.0.as_ref().and_then(|value| value.try_iter().ok()) {
            Some(values) => values.map(|value| Self(Some(value))).collect(),
            None => Vec::new(),
        }
    }
}

fn block_span(spans: BlockSpans<'_>, block: usize) -> Option<Span> {
    spans.and_then(|spans| spans.get(block).copied().flatten())
}

fn first_span(spans: BlockSpans<'_>) -> Option<Span> {
    spans.and_then(|spans| spans.iter().find_map(|span| *span))
}

fn refuse(message: &str, span: Option<Span>) -> CodegenError {
    CodegenError::dae_preparation_failed(message, span)
}

/// A block an explicit-RHS host settles without a nonlinear solve: affine,
/// or an exact singleton its isolator answers.
fn settles_explicitly(block: &Node) -> bool {
    block.attr("affine").truthy() || block.attr("singleton_exact").truthy()
}

fn implicit_block(span: Option<Span>) -> CodegenError {
    refuse(
        "unsupported-feature:residual_equations: an explicit-RHS target settles only affine or \
         exact singleton algebraic blocks; this model needs a nonlinear solve",
        span,
    )
}

/// The initialization view's unknown slots, block by block.
fn initial_unknowns(init: &Node) -> Vec<usize> {
    let pool = init.attr("pool");
    init.attr("blocks")
        .items()
        .iter()
        .flat_map(|block| {
            let start = block.attr("unknowns").number();
            (start..start + block.attr("n").number())
                .map(|slot| pool.item(slot).number())
                .collect::<Vec<_>>()
        })
        .collect()
}

/// The built-in C ODE target: one chart without a state manifold, refresh
/// blocks it settles explicitly, and an initialization that publishes no
/// projected parameter.
pub(super) fn c_ode(context: &Value, spans: BlockSpans<'_>) -> Result<(), CodegenError> {
    let context = Node::of(context);
    let refresh = context.attr("me_refresh");
    if !refresh.exists() {
        return Ok(());
    }
    let assignments = context.path(&["solve_blocks", "continuous", "algebraic_assignments"]);
    let assignment_plan = assignments.truthy() && assignments.attr("scalar_plan").truthy();
    let init = refresh.attr("init");
    let projection = init.attr("rows").number() > 0;
    let blocks = refresh.attr("blocks").items();
    let shared_refresh = !blocks.is_empty() && !assignment_plan;
    if (projection || shared_refresh)
        && (refresh.attr("state_manifold").truthy() || refresh.attr("switching").truthy())
    {
        return Err(refuse(
            "unsupported-feature:initialization: C ODE projection requires a single chart without a \
             state manifold",
            first_span(spans),
        ));
    }
    if shared_refresh
        && let Some(block) = blocks.iter().position(|block| !settles_explicitly(block))
    {
        return Err(implicit_block(block_span(spans, block)));
    }
    let y_scalars = context.path(&["solve", "layout", "y_scalars"]).number();
    if projection
        && initial_unknowns(&init)
            .iter()
            .any(|&slot| slot >= y_scalars)
    {
        return Err(refuse(
            "unsupported-feature:initialization: C ODE init_state cannot publish projected parameter \
             values",
            first_span(spans),
        ));
    }
    Ok(())
}

/// The built-in CasADi ODE target: a settled initialization it can replay,
/// and, for the numeric affine refresh, a single-chart view whose every
/// projected block, plan step and scalar program it prints.
pub(super) fn casadi(
    context: &Value,
    spans: BlockSpans<'_>,
    affine: bool,
) -> Result<(), CodegenError> {
    let context = Node::of(context);
    let refresh = context.attr("me_refresh");
    let blocks = refresh.attr("blocks").items();
    let solve_blocks = context.attr("solve_blocks");
    if affine {
        let initialization = solve_blocks.attr("parameter_initialization");
        if initialization.truthy() && initialization.attr("output_count").number() > 0 {
            programs_print(&initialization.path(&["scalar_plan", "programs"]), spans)?;
        }
    }
    let init = refresh.attr("init");
    let initializes = init.truthy() && init.attr("rows").number() > 0;
    if initializes {
        initialization(&context, &refresh, &init, spans)?;
    }
    if !affine {
        return Ok(());
    }
    if !refresh.exists()
        || refresh.attr("switching").truthy()
        || refresh.attr("state_manifold").truthy()
        || initializes
    {
        return Err(refuse(
            "unsupported-feature:casadi_affine_derivative: requires a checked single-chart \
             derivative view without manifold or initialization projection",
            first_span(spans),
        ));
    }
    let table = refresh.attr("table");
    programs_print(&refresh.path(&["assign", "plan", "programs"]), spans)?;
    programs_print(&table.path(&["rows", "programs"]), spans)?;
    programs_print(&table.path(&["isolators", "programs"]), spans)?;
    let pool = table.attr("pool");
    for plan in [refresh.attr("derivative"), refresh.attr("algebraic")] {
        refresh_plan(&plan, &pool, &blocks, spans)?;
    }
    let continuous = solve_blocks.attr("continuous");
    let scalar = continuous.attr("derivative_rhs_scalar");
    let derivative = if scalar.truthy() {
        scalar
    } else {
        continuous.attr("derivative_rhs")
    };
    programs_print(&derivative.path(&["scalar_plan", "programs"]), spans)
}

fn initialization(
    context: &Node,
    refresh: &Node,
    init: &Node,
    spans: BlockSpans<'_>,
) -> Result<(), CodegenError> {
    let settled = init.attr("settled").truthy();
    let assignments = context.path(&["solve_blocks", "continuous", "algebraic_assignments"]);
    let exact_assignments =
        assignments.truthy() && assignments.path(&["scalar_plan", "output_count"]).number() > 0;
    if settled && !exact_assignments {
        return Err(refuse(
            "unsupported-feature:initialization: settled CasADi projection requires checked exact \
             algebraic assignments",
            first_span(spans),
        ));
    }
    if settled {
        let tangent = init.attr("tangent");
        let pool = init.attr("pool");
        let first = tangent.attr("blocks").number();
        let blocks = refresh.attr("blocks");
        for i in 0..tangent.attr("nblocks").number() {
            let block = pool.item(first + i).number();
            if !blocks.item(block).attr("singleton_exact").truthy() {
                return Err(refuse(
                    "unsupported-feature:initialization: CasADi cannot propagate an implicit \
                     algebraic projection tangent",
                    block_span(spans, block),
                ));
            }
        }
    }
    if init.path(&["delays", "count"]).number() > 0
        || init.path(&["tangent", "nupdates"]).number() > 0
    {
        return Err(refuse(
            "unsupported-feature:initialization: CasADi checked initialization does not yet \
             support delay or binding tangents",
            first_span(spans),
        ));
    }
    let n_y = context
        .path(&["solve", "solve_layout", "state_scalar_count"])
        .number();
    if initial_unknowns(init).iter().any(|&slot| slot >= n_y) {
        return Err(refuse(
            "unsupported-feature:initialization: CasADi init_state cannot publish a projected \
             parameter or algebraic state",
            first_span(spans),
        ));
    }
    Ok(())
}

/// One refresh plan of the affine view: a complete plan that invalidates no
/// earlier block, and steps the target prints.
fn refresh_plan(
    plan: &Node,
    pool: &Node,
    blocks: &[Node],
    spans: BlockSpans<'_>,
) -> Result<(), CodegenError> {
    let complete = plan.attr("complete");
    if !complete.truthy() {
        return Err(refuse(
            "unsupported-feature:casadi_affine_derivative: missing complete refresh plan",
            first_span(spans),
        ));
    }
    let offset = complete.item(0).number();
    for i in 0..complete.item(1).number() {
        let block = pool.item(offset + 2 * i).number();
        if pool.item(offset + 2 * i + 1).truthy() {
            return Err(refuse(
                "unsupported-feature:casadi_affine_derivative: complete plan invalidates an \
                 earlier block",
                block_span(spans, block),
            ));
        }
        projected_block(pool, blocks, block, spans)?;
    }
    for step in plan.attr("steps").items() {
        match step.item(0).number() {
            0 | 1 => {}
            2 if step.item(5).number() == 0 => {
                projected_block(pool, blocks, step.item(3).number(), spans)?;
            }
            _ => {
                return Err(refuse(
                    "unsupported-feature:casadi_affine_derivative: unsupported projection seed or \
                     step",
                    first_span(spans),
                ));
            }
        }
    }
    Ok(())
}

/// A block the affine refresh projects: settled explicitly, and an exact
/// singleton answered by a residual row or a checked isolator.
fn projected_block(
    pool: &Node,
    blocks: &[Node],
    index: usize,
    spans: BlockSpans<'_>,
) -> Result<(), CodegenError> {
    let Some(block) = blocks.get(index) else {
        return Err(implicit_block(block_span(spans, index)));
    };
    if !settles_explicitly(block) {
        return Err(implicit_block(block_span(spans, index)));
    }
    if !block.attr("singleton_exact").truthy() {
        return Ok(());
    }
    let mut kind = pool.item(block.attr("iso_default").number()).number();
    let start = block.attr("iso_start").number();
    let entries = block.attr("iso_entries").number();
    for entry in pool.item(start).number()..pool.item(start + 1).number() {
        if pool.item(entries + 3 * entry).number() == 0 {
            kind = pool.item(entries + 3 * entry + 1).number();
        }
    }
    if !matches!(kind, 1 | 2) {
        return Err(refuse(
            "unsupported-feature:casadi_affine_derivative: exact singleton has no checked isolator",
            block_span(spans, index),
        ));
    }
    Ok(())
}

/// Every operation of `programs`, nested conditionals included, is one the
/// affine refresh prints: a tensor load reads one lane of Y or P.
fn programs_print(programs: &Node, spans: BlockSpans<'_>) -> Result<(), CodegenError> {
    let mut pending: Vec<Node> = programs
        .items()
        .iter()
        .flat_map(|program| program.attr("ops").items())
        .collect();
    while let Some(op) = pending.pop() {
        match op.attr("kind").text().as_deref() {
            Some("TensorLoad") => {
                let input = op.attr("input").text();
                if op.attr("lanes").number() != 1 || !matches!(input.as_deref(), Some("Y" | "P")) {
                    return Err(refuse(
                        "unsupported-feature:casadi_affine_derivative: tensor load is not an \
                         undifferentiated Y or P span",
                        first_span(spans),
                    ));
                }
            }
            Some("FunctionConditional") => {
                pending.extend(op.path(&["fallback", "ops"]).items());
                for arm in op.attr("arms").items() {
                    pending.extend(arm.path(&["result", "ops"]).items());
                    pending.extend(arm.path(&["condition", "ops"]).items());
                }
            }
            _ => {}
        }
    }
    Ok(())
}
