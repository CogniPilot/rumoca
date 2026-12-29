use super::*;

/// A sampled action can observe its guard after ordinary event history
/// advances. Only the original seeds stand for implicit reads of `pre`
/// (MLS §11.1.2). A subsequent write has its own reaching definition.
#[derive(Clone, Copy)]
pub(in crate::construction) struct SampledEntry<'scope, 'dae> {
    pub(in crate::construction) coordinates: &'scope HashMap<VarName, Coordinate<'dae>>,
    pub(in crate::construction) clock: dae::ClockId<'dae>,
    pub(in crate::construction) seeds: &'scope HashMap<VarName, dae::ExprId<'dae>>,
    pub(in crate::construction) writes: &'scope analysis::WhenWrites,
}

/// A sequential body substitutes its current assignments. A settled sampled
/// assertion reads current values from the model and retains only the history
/// of the enclosing update. Both contexts scope shared call-result reads.
#[derive(Clone, Copy)]
pub(in crate::construction) enum ScopedValues<'scope, 'dae> {
    Current(&'scope HashMap<VarName, dae::ExprId<'dae>>),
    Sampled(
        &'scope HashMap<VarName, dae::ExprId<'dae>>,
        &'scope SampledEntry<'scope, 'dae>,
    ),
    Assertion(&'scope analysis::WhenWrites),
}

impl<'scope, 'dae> ScopedValues<'scope, 'dae> {
    pub(in crate::construction) fn sequential(
        values: &'scope HashMap<VarName, dae::ExprId<'dae>>,
        sampled: Option<&'scope SampledEntry<'scope, 'dae>>,
    ) -> Self {
        match sampled {
            Some(entry) => Self::Sampled(values, entry),
            None => Self::Current(values),
        }
    }

    pub(in crate::construction) fn read(
        self,
        construction: &mut dae::DaeConstruction<'dae>,
        name: &VarName,
        provenance: dae::DaeProvenance,
    ) -> Result<Option<dae::ExprId<'dae>>, dae::DaeConstructionError> {
        match self {
            Self::Current(values) => Ok(values.get(name).copied()),
            Self::Sampled(values, entry) => {
                entry.read(construction, name, values.get(name), provenance)
            }
            Self::Assertion(_) => Ok(None),
        }
    }

    fn retains_history(self, name: &VarName) -> bool {
        match self {
            Self::Current(_) => false,
            Self::Sampled(_, entry) => entry.writes.retains(name),
            Self::Assertion(writes) => writes.retains(name),
        }
    }
}

impl<'dae> SampledEntry<'_, 'dae> {
    pub(in crate::construction) fn read(
        &self,
        construction: &mut dae::DaeConstruction<'dae>,
        name: &VarName,
        value: Option<&dae::ExprId<'dae>>,
        provenance: dae::DaeProvenance,
    ) -> Result<Option<dae::ExprId<'dae>>, dae::DaeConstructionError> {
        if let Some(id) = value
            && self.seeds.get(name) == Some(id)
            && self.writes.retains(name)
        {
            return previous_value(
                construction,
                self.coordinates,
                Some(self.clock),
                name,
                provenance,
            )
            .map(Some);
        }
        Ok(value.copied())
    }
}

pub(super) fn lower_derivative<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: LoweringSymbols<'_, 'dae>,
    binders: &HashMap<VarName, dae::DomainBinderId<'dae>>,
    arguments: &[Expression],
    provenance: dae::DaeProvenance,
    span: Span,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let (name, subscripts) =
        derivative_reference(&arguments[0]).expect("analysis proves the derivative target shape");
    let coordinate = symbols.coordinates[name.var_name()]
        .derivative(span)
        .expect("analysis proves derivative role");
    lower_coordinate_reference(
        construction,
        symbols,
        binders,
        coordinate,
        subscripts,
        provenance,
    )
}

pub(super) fn lower_pre<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: LoweringSymbols<'_, 'dae>,
    binders: &HashMap<VarName, dae::DomainBinderId<'dae>>,
    arguments: &[Expression],
    provenance: dae::DaeProvenance,
    span: Span,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let (name, subscripts) =
        derivative_reference(&arguments[0]).expect("analysis proves the pre-value target shape");
    if symbols
        .values
        .is_some_and(|scope| scope.retains_history(name.var_name()))
    {
        // MLS §8.6 advances ordinary pre between event passes. For a value
        // held between ticks, its value at activation equals the previous
        // tick's value. The temporal constructor checks the exact owner.
        return lower_previous(construction, symbols, binders, arguments, provenance);
    }
    let coordinate = symbols.coordinates[name.var_name()]
        .previous(span)
        .expect("analysis proves the pre-value role");
    lower_coordinate_reference(
        construction,
        symbols,
        binders,
        coordinate,
        subscripts,
        provenance,
    )
}

/// Consume the exact analysis certificate for MLS §3.7.5 `edge`/`change`.
///
/// Both ordinary expressions and condition lowering enter here through
/// [`lower_expression_scoped`], so DAE-C06 has one implementation and one
/// generated provenance owner.
pub(super) fn lower_history_operator<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: LoweringSymbols<'_, 'dae>,
    binders: &HashMap<VarName, dae::DomainBinderId<'dae>>,
    function: BuiltinFunction,
    arguments: &[Expression],
    span: Span,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let missing = || dae::DaeConstructionError::MissingHistoryOperatorCertificate {
        operator: function.name(),
        span,
    };
    let [argument] = arguments else {
        return Err(missing());
    };
    let Some((name, subscripts)) = derivative_reference(argument) else {
        return Err(missing());
    };
    let variable = symbols
        .functions
        .flat
        .variables
        .get(name.var_name())
        .ok_or_else(missing)?;
    let plan = symbols
        .functions
        .history_operators
        .certificate(function, span, variable.instance_id)
        .ok_or_else(missing)?;
    if plan.subscripts() != subscripts {
        return Err(missing());
    }
    let coordinate = symbols
        .functions
        .coordinate_instances
        .get(&plan.instance())
        .copied()
        .ok_or_else(missing)?;
    let generated = dae::DaeProvenance::generated(dae::DaeGeneration::PreValueLowering, span)?;
    let current_provenance = dae::DaeProvenance::source(plan.operand_span())?;
    let current = lower_coordinate_reference(
        construction,
        symbols,
        binders,
        coordinate.current(),
        plan.subscripts(),
        current_provenance,
    )?;
    let previous_coordinate = coordinate.previous(span).map_err(|_| missing())?;
    let previous = lower_coordinate_reference(
        construction,
        symbols,
        binders,
        previous_coordinate,
        plan.subscripts(),
        generated,
    )?;
    match function {
        BuiltinFunction::Edge => {
            let not_previous = construction.expressions(|expressions| {
                expressions
                    .at(generated)
                    .unary(dae::UnaryOperator::Not, previous)
            })?;
            construction.expressions(|expressions| {
                expressions
                    .at(generated)
                    .binary(dae::BinaryOperator::And, current, not_previous)
            })
        }
        BuiltinFunction::Change => construction.expressions(|expressions| {
            expressions
                .at(generated)
                .binary(dae::BinaryOperator::NotEqual, current, previous)
        }),
        _ => Err(missing()),
    }
}
