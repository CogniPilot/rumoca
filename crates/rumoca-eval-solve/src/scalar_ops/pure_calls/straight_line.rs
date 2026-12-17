//! A bounded reference projection with symbolic Real inputs and exact controls.
use super::*;

/// A successful Binary64 projection using only constants, addition and
/// multiplication. Symbolic input registers come first, in argument order
/// and then in the row-major order of each argument.
pub struct StraightLineRealResult {
    pub operations: Vec<LinearOp>,
    pub result: Reg,
}

/// Project the exact owner for the supplied scalar Boolean and Integer inputs.
/// Each `None` stands for an unknown Binary64 input of the owner's declared
/// shape. Only one scalar Real result followed by optional assertion
/// predicates is supported. Every reached assertion and predicate must be true,
/// all checked reads must succeed, and any other dynamic operation refuses.
pub fn project_straight_line_real_result(
    table: &solve::SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    bindings: &[Option<SolveValueKind>],
) -> Option<StraightLineRealResult> {
    let signature = table.owner(owner)?;
    let real = solve::SolveScalarType::real(table.arithmetic());
    let (result, predicates) = signature.outputs().split_first()?;
    if table.arithmetic().real_format() != solve::SolveRealFormat::Binary64
        || result.kind() != SolvePureCallOutputKind::Result
        || result.value_type() != &solve::SolveValueType::scalar(real)
        || predicates
            .iter()
            .any(|output| output.kind() != SolvePureCallOutputKind::AssertionPredicate)
        || bindings.len() != signature.inputs().len()
    {
        return None;
    }

    let mut operations = Vec::new();
    let mut next = 0;
    let mut budget = ExpansionBudget { used: 0 };
    let mut named = None;
    let mut inliner = Inliner::new(
        table,
        &mut operations,
        &mut next,
        &mut budget,
        AssertionLowering::InlinePredicates,
        &mut named,
    );
    inliner.require_true_assertions = true;
    let arguments = signature
        .inputs()
        .iter()
        .zip(bindings)
        .map(|(ty, &binding)| inliner.bound_input(ty, binding))
        .collect::<Option<Vec<_>>>()?;
    let outputs = inliner.owner(owner, arguments)?;
    let result = inliner.materialize(outputs.first()?.one()?)?;
    Some(StraightLineRealResult { operations, result })
}

impl Inliner<'_> {
    fn bound_input(
        &mut self,
        ty: &solve::SolveValueType,
        binding: Option<SolveValueKind>,
    ) -> Option<Val> {
        let scalar = ty.element_type();
        if let Some(value) = binding {
            return (ty.dimensions().is_empty()
                && matches!(
                    value,
                    SolveValueKind::Boolean(_) | SolveValueKind::Integer(_)
                )
                && element_matches_type(value, scalar))
            .then(|| Val::scalar(scalar, Elem::Const(value)));
        }
        if scalar != solve::SolveScalarType::real(self.table.arithmetic()) {
            return None;
        }
        self.budget.reserve(
            (ty.scalar_count() as usize)
                .checked_add(ty.dimensions().len())?
                .checked_add(1)?,
        )?;
        let elems = (0..ty.scalar_count())
            .map(|_| self.fresh().map(Elem::Reg))
            .collect::<Option<Vec<_>>>()?;
        Some(Val {
            scalar,
            dims: Arc::new(ty.dimensions().to_vec()),
            elems: Arc::new(elems),
        })
    }
}

pub(super) fn arithmetic_only(op: &LinearOp) -> bool {
    matches!(
        op,
        LinearOp::Const { .. }
            | LinearOp::Binary {
                op: BinaryOp::Add | BinaryOp::Mul,
                ..
            }
    )
}
