use super::*;

fn calls() -> (dae::Dae, Vec<usize>) {
    let mut sources = SourceMap::new();
    let source = sources.add("forward.mo", "a := select(x, i); b := select(x, j);");
    let at = provenance(source, 0, 18);
    let mut roots = Vec::new();
    let model = dae::Dae::construct(sources, |m| {
        let vector =
            m.types(|t| t.derived(dae::ValueType::array(dae::ScalarType::Real, [3]), at))?;
        let real = m.types(|t| t.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let int = m.types(|t| t.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at))?;
        let select = construct_select_function(m, vector, int, real, at)?;
        let signature = dae::FunctionSignature::new(
            VarName::new("forward"),
            [vector, int, int],
            [real, real],
            at,
        );
        let (forward, ()) = m.function(signature, |m, r| {
            let (x, i, j, a, b) = m.functions(|f| {
                Ok((
                    f.parameter(&r, VarName::new("x"), 0, at)?,
                    f.parameter(&r, VarName::new("i"), 1, at)?,
                    f.parameter(&r, VarName::new("j"), 2, at)?,
                    f.output(&r, VarName::new("a"), 0, at)?,
                    f.output(&r, VarName::new("b"), 1, at)?,
                ))
            })?;
            let (first, second) = m.expressions(|e| {
                let x = e.at(at).function_parameter(x)?;
                let i = e.at(at).function_parameter(i)?;
                let j = e.at(at).function_parameter(j)?;
                Ok((
                    e.at(at).call(select, 0, [x, i])?,
                    e.at(at).call(select, 0, [x, j])?,
                ))
            })?;
            let mut body = m.functions(|f| f.begin(r, at))?;
            m.functions(|f| {
                f.assign(&mut body, a, first, at)?;
                f.assign(&mut body, b, second, at)?;
                f.define(body, at)
            })
        })?;
        let x = m.variables(|v| v.algebraic(VarName::new("u"), vector, at, Default::default()))?;
        m.expressions(|e| {
            let u = e.at(at).coordinate(dae::CoordinateInput::Algebraic(x))?;
            for (output, i, j) in [
                (0, 1, 3),
                (1, 1, 3),
                (0, 3, 1),
                (1, 3, 1),
                (0, 4, 1),
                (1, 1, 4),
            ] {
                let i = e.at(at).literal(dae::DaeLiteral::Integer(i))?;
                let j = e.at(at).literal(dae::DaeLiteral::Integer(j))?;
                roots.push(e.at(at).call(forward, output, [u, i, j])?.index() as usize);
            }
            Ok(())
        })
    })
    .unwrap();
    (model, roots)
}

fn table_function<'dae>(
    m: &mut dae::DaeConstruction<'dae>,
    table: dae::ValueTypeId<'dae>,
    name: &'static str,
    inner: Option<dae::FunctionId<'dae>>,
    at: dae::DaeProvenance,
    call_id: &mut u32,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    let signature = dae::FunctionSignature::new(VarName::new(name), [table], [table], at);
    let (function, ()) = m.function(signature, |m, r| {
        let input = m.functions(|f| f.parameter(&r, VarName::new("t"), 0, at))?;
        let output = m.functions(|f| f.output(&r, VarName::new("y"), 0, at))?;
        let result = m.expressions(|e| {
            let x = e.at(at).function_parameter(input)?;
            if let Some(identity) = inner {
                let call = e.at(at).call(identity, 0, [x])?;
                *call_id = call.index();
                Ok(call)
            } else {
                Ok(x)
            }
        })?;
        let mut body = m.functions(|f| f.begin(r, at))?;
        m.functions(|f| {
            f.assign(&mut body, output, result, at)?;
            f.define(body, at)
        })
    })?;
    Ok(function)
}

#[test]
fn wide_nested_call_rechecks_a_changed_caller_profile() {
    let mut sources = SourceMap::new();
    let source = sources.add("table.mo", "y := identityTable(t);");
    let at = provenance(source, 0, 21);
    let mut call_id = 0;
    let model = dae::Dae::construct(sources, |m| {
        let table =
            m.types(|t| t.derived(dae::ValueType::array(dae::ScalarType::Integer, [80]), at))?;
        let mut inner = None;
        for name in ["identityTable", "wrapTable"] {
            let function = table_function(m, table, name, inner, at, &mut call_id)?;
            inner = Some(function);
        }
        Ok(())
    })
    .unwrap();
    model.inspect(|view| {
        let call = view.expression_id(call_id as usize).unwrap();
        let dae::ExpressionOperation::Call { arguments, .. } =
            view.expression(call).unwrap().operation()
        else {
            unreachable!()
        };
        let argument = arguments.get(0).unwrap();
        let dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(input)) =
            view.expression(argument).unwrap().operation()
        else {
            unreachable!()
        };
        let mut cache = literal_profile::Profiles::default();
        for offset in [0, 400, 0] {
            let integers: Arc<[_]> = (0..80)
                .map(|scalar| IntegerBinding {
                    parameter: 0,
                    scalar,
                    value: scalar as i64 + offset,
                })
                .collect();
            let frame = FunctionFrame::Summary {
                function: input.function(),
                integers: Arc::clone(&integers),
            };
            let first = cache.for_call(view, call, &[argument], Some(&frame));
            let second = cache.for_call(view, call, &[argument], Some(&frame));
            assert_eq!(first, integers);
            assert!(Arc::ptr_eq(&first, &second));
        }
    });
}

#[test]
fn forwarded_and_reordered_inputs_preserve_exact_indices_and_bounds() {
    let (model, roots) = calls();
    model.inspect(|view| {
        let mut cache = ScalarCoordinateProjectionCache::default();
        let mut reference = conditional_activation::reference();
        for (&index, expected) in roots.iter().zip([0, 2, 2, 0]) {
            let call = view.expression_id(index).unwrap();
            let actual = conditional_activation::project(view, call, &mut cache, false).unwrap();
            assert_eq!(
                actual,
                conditional_activation::project(view, call, &mut reference, false).unwrap()
            );
            assert!(
                matches!(actual.as_slice(),[(dae::CoordinateView::Algebraic(_),k)] if *k==expected)
            );
        }
        assert!(
            cache
                .function_results
                .values()
                .all(|entry| matches!(entry, FunctionSummaryEntry::Complete(_)))
        );
        for &index in &roots[4..] {
            let call = view.expression_id(index).unwrap();
            assert!(matches!(
                conditional_activation::project(view, call, &mut cache, false),
                Err(ProjectionError::IndexOutOfBounds {
                    index: 4,
                    extent: 3,
                    ..
                })
            ));
        }
    });
}
