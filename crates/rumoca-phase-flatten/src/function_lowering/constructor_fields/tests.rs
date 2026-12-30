use super::super::{RecordArgScope, expand_record_arg};
use super::*;
use crate::errors::FlattenError;
use crate::test_support::real_param;
use rumoca_core::{ComponentRefPart, ComponentReference, FunctionParam, Literal, SourceId, Span};

const FIRST: DefId = DefId(7101);

fn span() -> Span {
    Span::from_offsets(SourceId::from_source_name("constructor_fields.mo"), 1, 2)
}

fn real(value: f64) -> Expression {
    Expression::Literal {
        value: Literal::Real(value),
        span: span(),
    }
}

/// `record First Real q; Real p; Real T = <default>; end First;`
fn first(name: &str, default: f64) -> Function {
    let mut constructor = Function::new(name, span());
    constructor.def_id = Some(FIRST);
    constructor.is_constructor = true;
    for (index, field) in (7111..).zip(["q", "p", "T"]) {
        let mut input = real_param(field, Vec::new(), span());
        input.def_id = Some(DefId(index));
        constructor.add_input(input);
    }
    constructor.inputs[2].default = Some(real(default));
    constructor
}

/// A call of `First` under a name the function table does not hold.
fn call(args: &[f64]) -> Expression {
    let name = ComponentReference::construct(
        false,
        span(),
        vec![ComponentRefPart {
            ident: "Alias".to_string(),
            span: span(),
            subs: Vec::new(),
            def_id: FIRST,
        }],
    )
    .expect("the reference is nonempty and resolved");
    Expression::FunctionCall {
        name: Reference::from_component_reference(name),
        args: args.iter().copied().map(real).collect(),
        is_constructor: true,
        span: span(),
    }
}

/// `function make() output First s; end make;`
fn make() -> Function {
    let mut function = Function::new("make", span());
    let mut output = real_param("s", Vec::new(), span());
    output.type_class = Some(ClassType::Record);
    output.type_def_id = Some(FIRST);
    function.add_output(output);
    function
}

/// `make()`, a call whose result is a `First`.
fn make_call() -> Expression {
    Expression::FunctionCall {
        name: Reference::generated("make"),
        args: Vec::new(),
        is_constructor: false,
        span: span(),
    }
}

/// `argument` for a parameter whose record has the fields `p` and `T`.
fn expanded(
    constructors: &[Function],
    argument: &Expression,
) -> Result<Vec<Expression>, FlattenError> {
    expanded_for(constructors, argument, &["p", "T"])
}

/// `argument` for a parameter of another record class with the fields
/// `names`, each with an identity of that class.
fn expanded_for(
    functions: &[Function],
    argument: &Expression,
    names: &[&str],
) -> Result<Vec<Expression>, FlattenError> {
    let scope = RecordArgScope {
        function_name: "f",
        constructors: &ConstructorFields::collect(functions),
        local_record_params: None,
        aggregate_record_values: None,
    };
    let fields: Vec<FunctionParam> = (8101..)
        .zip(names)
        .map(|(index, name)| {
            let mut field = real_param(name, Vec::new(), span());
            field.def_id = Some(DefId(index));
            field
        })
        .collect();
    let mut out = Vec::new();
    expand_record_arg(&scope, argument, &fields, &mut out)?;
    Ok(out)
}

fn field_identities(values: &[Expression]) -> Vec<DefId> {
    values
        .iter()
        .filter_map(|value| match value {
            Expression::FieldAccess { field_def_id, .. } => Some(*field_def_id),
            _ => None,
        })
        .collect()
}

#[test]
fn a_call_result_of_another_record_passes_the_fields_of_its_own_record() {
    let functions = [first("A.First", 2.0), make()];
    let values = expanded_for(&functions, &make_call(), &["p", "T"]).expect("First has p and T");
    assert_eq!(field_identities(&values), [DefId(7112), DefId(7113)]);
}

#[test]
fn a_call_result_without_a_field_of_the_name_is_an_error() {
    let functions = [first("A.First", 2.0), make()];
    let error = expanded_for(&functions, &make_call(), &["p", "z"]).expect_err("First has no z");
    assert!(
        matches!(&error, FlattenError::MissingResolvedClassMetadata { name, .. } if name == "z"),
        "{error}"
    );
}

#[test]
fn a_call_of_an_unknown_function_keeps_the_parameter_fields() {
    let values = expanded_for(&[], &make_call(), &["p", "T"]).expect("each field has an identity");
    assert_eq!(field_identities(&values), [DefId(8101), DefId(8102)]);
}

#[test]
fn a_declaration_gives_the_order_and_the_default_its_constructors_share() {
    let constructors = [first("A.First", 2.0), first("B.First", 2.0)];
    let values = expanded(&constructors, &call(&[7.0, 1.0])).expect("both instances agree");
    assert_eq!(values, [real(1.0), real(2.0)]);
}

#[test]
fn an_omitted_field_with_two_possible_defaults_is_an_error() {
    let constructors = [first("A.First", 2.0), first("B.First", 3.0)];
    let values = expanded(&constructors, &call(&[7.0, 1.0, 4.0])).expect("no default is needed");
    assert_eq!(values, [real(1.0), real(4.0)]);
    let error = expanded(&constructors, &call(&[7.0, 1.0])).expect_err("T is 2 or 3");
    assert!(error.to_string().contains("`T`"), "{error}");
}

#[test]
fn a_positional_argument_of_an_unknown_constructor_is_an_error() {
    let error = expanded(&[], &call(&[7.0, 1.0, 2.0])).expect_err("the order is unknown");
    assert!(
        matches!(&error, FlattenError::MissingResolvedClassMetadata { name, .. } if name == "Alias"),
        "{error}"
    );
}
