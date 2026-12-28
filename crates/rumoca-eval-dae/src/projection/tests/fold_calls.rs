//! A shared helper sees the entire prior vector and a different cell of
//! the forcing vector on each iteration. Only the carry edges are invariant.
use super::*;

const WIDTH: u32 = 64;

fn spread<'dae>(
    m: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    real: dae::ValueTypeId<'dae>,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    let signature =
        dae::FunctionSignature::new(VarName::new("spread"), [vector, real], [vector], at);
    let (function, ()) = m.function(signature, |m, r| {
        let u = m.functions(|f| f.parameter(&r, VarName::new("u"), 0, at))?;
        let x = m.functions(|f| f.parameter(&r, VarName::new("x"), 1, at))?;
        let out = m.functions(|f| f.output(&r, VarName::new("y"), 0, at))?;
        let a = m.expressions(|e| {
            let u = e.at(at).function_parameter(u)?;
            let x = e.at(at).function_parameter(x)?;
            let sum = e.at(at).builtin(dae::PureBuiltin::Sum, [u])?;
            let value = e.at(at).binary(dae::BinaryOperator::Add, sum, x)?;
            e.at(at).array(vec![value; WIDTH as usize])
        })?;
        let mut body = m.functions(|f| f.begin(r, at))?;
        m.functions(|f| {
            f.assign(&mut body, out, a, at)?;
            f.define(body, at)
        })
    })?;
    Ok(function)
}

fn repeated<'dae>(
    m: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    helper: dae::FunctionId<'dae>,
    count: i64,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    let signature =
        dae::FunctionSignature::new(VarName::new("repeated"), [vector, vector], [vector], at);
    let (function, ()) = m.function(signature, |m, r| {
        let init = m.functions(|f| f.parameter(&r, VarName::new("init"), 0, at))?;
        let input = m.functions(|f| f.parameter(&r, VarName::new("x"), 1, at))?;
        let y = m.functions(|f| f.output(&r, VarName::new("y"), 0, at))?;
        let initial = m.expressions(|e| e.at(at).function_parameter(init))?;
        let mut body = m.functions(|f| f.begin(r, at))?;
        m.functions(|f| f.assign(&mut body, y, initial, at))?;
        let domain = m.domains(|d| d.structured(point_invariant_folds::points("i", count), at))?;
        let binder = m.domains(|d| d.binder(domain, 0, at))?;
        let mut iteration = m.functions(|f| f.begin_loop(body, domain, [y], at))?;
        let old = m.functions(|f| f.read(iteration.body(), y, at))?;
        let next = m.expressions(|e| {
            let i = e.at(at).binder(binder)?;
            let x = e.at(at).function_parameter(input)?;
            let cell = e.at(at).index(
                x,
                [dae::Subscript::Index {
                    expression: i,
                    provenance: at,
                }],
            )?;
            e.at(at).call(helper, 0, [old, cell])
        })?;
        m.functions(|f| {
            f.assign_loop(&mut iteration, y, next, at)?;
            let done = f.finish_loop(iteration, at)?;
            f.define(done, at)
        })
    })?;
    Ok(function)
}

fn model(count: i64) -> dae::Dae {
    let mut sources = SourceMap::new();
    let text = "for i in 1:n loop y := spread(y,x[i]); end for;";
    let at = provenance(sources.add("call.mo", text), 0, text.len());
    dae::Dae::construct(sources, |m| {
        let vector =
            m.types(|t| t.derived(dae::ValueType::array(dae::ScalarType::Real, [WIDTH]), at))?;
        let real = m.types(|t| t.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let helper = spread(m, vector, real, at)?;
        let outer = repeated(m, vector, helper, count, at)?;
        let a = m.variables(|v| v.algebraic(VarName::new("a"), vector, at, Default::default()))?;
        let b = m.variables(|v| v.algebraic(VarName::new("b"), vector, at, Default::default()))?;
        m.expressions(|e| {
            let a = e.at(at).coordinate(dae::CoordinateInput::Algebraic(a))?;
            let b = e.at(at).coordinate(dae::CoordinateInput::Algebraic(b))?;
            e.at(at).call(outer, 0, [a, b])?;
            Ok(())
        })
    })
    .unwrap()
}

#[test]
fn shared_call_preserves_order_edges_and_varying_inputs() {
    model(4).inspect(|view| {
        let root = view.expression_id(view.expression_count() - 1).unwrap();
        let mut cache = ScalarCoordinateProjectionCache::default();
        let mut reference = ScalarCoordinateProjectionCache {
            uncached_parameter_fragments: true,
            ..Default::default()
        };
        let actual = conditional_activation::project(view, root, &mut cache, false).unwrap();
        assert_eq!(
            actual,
            conditional_activation::project(view, root, &mut reference, false).unwrap()
        );
        assert_eq!(actual.len(), WIDTH as usize + 4);
        assert_eq!(cache.fold_edges, reference.fold_edges);
        assert!(cache.root_call_replays > 0);
        assert_eq!(reference.root_call_replays, 0);
    });
}

#[test]
fn shared_call_never_hides_a_late_invalid_subscript() {
    model(65).inspect(|view| {
        let root = view.expression_id(view.expression_count() - 1).unwrap();
        let mut cache = ScalarCoordinateProjectionCache::default();
        assert!(matches!(
            conditional_activation::project(view, root, &mut cache, false),
            Err(ProjectionError::IndexOutOfBounds {
                index: 65,
                extent: 64,
                ..
            })
        ));
        assert!(cache.root_call_replays > 0);
        assert!(cache.fold_recipes.is_empty());
    });
}
