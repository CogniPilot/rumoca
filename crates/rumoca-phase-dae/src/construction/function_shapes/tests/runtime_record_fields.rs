use super::*;
use crate::construction::function_shapes::runtime_record_fields::{
    check_field_axes, field_axes, fill_axes,
};

#[test]
fn flexible_record_field_retains_rank_without_fabricating_an_extent() {
    let mut sources = SourceMap::new();
    let source = sources.add("runtime_field.mo", "fill(2.0, n, 3)");
    let span = Span::from_offsets(source, 0, 15);
    let variable = |name| Expression::VarRef {
        name: Reference::new(name),
        subscripts: Vec::new(),
        span,
    };
    let integer = |value| Expression::Literal {
        value: Literal::Integer(value),
        span,
    };
    let mut values = ShapeEnvironment::with_capacity(2);
    values.insert(VarName::new("n"), Vec::new());
    let fill = Expression::BuiltinCall {
        function: BuiltinFunction::Fill,
        args: vec![literal(2.0, span), variable("n"), integer(3)],
        span,
    };
    let axes = fill_axes(&fill, &values).unwrap().unwrap();
    let expected = [ExtentConstraint::Flexible, ExtentConstraint::Fixed(3)];
    assert_eq!(axes.as_ref(), &expected);
    values.bind_runtime_axes(VarName::new("sample.points"), axes);
    let field = variable("sample.points");
    assert!(values.get(&VarName::new("sample.points")).is_none());
    assert_eq!(values.runtime_operand_axes(&field).unwrap(), &expected);

    let analysis =
        FunctionShapeAnalysis::analyze(&flat::Model::new(), &EvalContext::new()).unwrap();
    for (function, args, expected) in [
        (BuiltinFunction::Size, vec![field.clone()], vec![2]),
        (
            BuiltinFunction::Size,
            vec![field.clone(), integer(1)],
            Vec::new(),
        ),
        (BuiltinFunction::Sum, vec![field], Vec::new()),
    ] {
        let read = Expression::BuiltinCall {
            function,
            args,
            span,
        };
        assert_eq!(analysis.expression_shape(&read, &values).unwrap(), expected);
    }
    let mut parameter = real_param("points", vec![0, 3], span);
    parameter.shape_expr = vec![
        Subscript::Colon { span },
        Subscript::Index { value: 3, span },
    ];
    let declared = field_axes(&parameter, &values).unwrap();
    assert_eq!(declared.as_ref(), &expected);
    assert!(
        check_field_axes(
            &parameter,
            &declared,
            &[ExtentConstraint::Flexible, ExtentConstraint::Fixed(4)],
        )
        .is_err()
    );
}
