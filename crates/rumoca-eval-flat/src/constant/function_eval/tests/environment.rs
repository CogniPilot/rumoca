//! Translation-time environment reads made from user functions.

use super::*;
use crate::constant::{TranslationInventory, eval_expr};

fn predefined_string_id() -> rumoca_core::DefId {
    rumoca_core::DefId::new(410)
}

/// `fullName = ModelicaInternal_fullPathName(name)` (SPEC_0040 FLAT-C06).
fn full_path_name_function() -> Function {
    let mut func = Function::new("Files.fullPathName", test_span());
    func.pure = false;
    func.purity_declared = true;
    let string = rumoca_core::TypeId::new(4);
    func.inputs.push(function_param("name", "String", string));
    func.outputs
        .push(function_param("fullName", "String", string));
    func.external = Some(rumoca_core::ExternalFunction {
        language: "C".to_string(),
        function_name: Some("ModelicaInternal_fullPathName".to_string()),
        output_name: Some("fullName".to_string()),
        args: vec![var_ref("name")],
        annotations: Vec::new(),
    });
    func
}

/// An environment of a translation that evaluates parameter bindings.
struct TranslationEnvironment {
    values: EvalContext,
    inventory: TranslationInventory,
}

impl EvalEnvironment for TranslationEnvironment {
    fn call_result(&self, id: rumoca_core::CallResultId) -> Option<&rumoca_core::Expression> {
        self.values.call_result(id)
    }

    fn get_value(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>> {
        self.values.get_value(name)
    }

    fn get_enum(&self, name: &str) -> Option<&(String, String)> {
        self.values.get_enum(name)
    }

    fn get_function(&self, name: &str) -> Option<&Function> {
        self.values.get_function(name)
    }

    fn get_array_dimensions(&self, name: &str) -> Option<&[i64]> {
        self.values.get_array_dimensions(name)
    }

    fn deferred_parameter(&self, name: &str) -> Option<crate::constant::DeferredParameterSource> {
        self.values.deferred_parameter(name)
    }

    fn translation(&self) -> Option<&TranslationInventory> {
        Some(&self.inventory)
    }
}

fn translation() -> TranslationEnvironment {
    TranslationEnvironment {
        values: EvalContext::new(),
        inventory: TranslationInventory::new(
            Default::default(),
            super::declared_types::typed_context()
                .predefined_types()
                .unwrap(),
            Some(predefined_string_id()),
            Default::default(),
        ),
    }
}

#[test]
fn default_string_requires_the_exact_predefined_declaration_and_scalar_type() {
    let ctx = translation();
    let conversion = |declaration, literal, minimum_length| Expression::StringConversion {
        declaration,
        value: Box::new(Expression::Literal {
            value: literal,
            span: test_span(),
        }),
        format: rumoca_core::StringConversionFormat::Options {
            minimum_length,
            left_justified: None,
            significant_digits: None,
        },
        span: test_span(),
    };
    let value = conversion(predefined_string_id(), Literal::Integer(-17), None);
    assert_eq!(
        eval_expr(&value, &ctx).unwrap(),
        Value::String("-17".into())
    );
    assert!(eval_expr(&value, &ctx.values).is_err());
    let length = Box::new(Expression::Literal {
        value: Literal::Integer(4),
        span: test_span(),
    });
    for unsupported in [
        conversion(rumoca_core::DefId::new(411), Literal::Integer(1), None),
        conversion(predefined_string_id(), Literal::Integer(1), Some(length)),
        conversion(predefined_string_id(), Literal::Real(1.23456789), None),
        conversion(
            predefined_string_id(),
            Literal::String("input".into()),
            None,
        ),
    ] {
        assert!(eval_expr(&unsupported, &ctx).is_err());
    }
}

#[test]
fn a_foreign_return_must_define_exactly_the_declared_output() {
    let valid = full_path_name_function();
    let mut wrong_target = valid.clone();
    let mut local = valid.outputs[0].clone();
    local.name = "tmp".into();
    wrong_target.locals.push(local);
    wrong_target.external.as_mut().unwrap().output_name = Some("tmp".into());
    let mut extra = valid.clone();
    extra.add_output(integer_param("untouched"));
    let mut scalar = valid.clone();
    scalar.outputs[0] = integer_param("fullName");
    let mut vector = valid.clone();
    let string = rumoca_core::TypeId::new(4);
    vector.outputs[0].effective_type =
        rumoca_core::EffectiveType::new(string, string, vec![1]).unwrap();
    for function in [wrong_target, extra, scalar, vector] {
        let result = eval_function(
            &function,
            vec![Value::String("/".into())],
            &translation(),
            &EvalLimits::default(),
            0,
            test_span(),
        );
        assert!(result.is_err(), "undeclared output read as {result:?}");
    }
}

#[test]
fn a_cataloged_reader_runs_only_in_a_translation_environment() {
    let func = full_path_name_function();
    let name = || vec![Value::String("/".to_string())];
    let outside = eval_function(
        &func,
        name(),
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        test_span(),
    );
    assert!(
        matches!(outside, Err(EvalError::NotConstant { .. })),
        "an evaluation outside translation leaves the call unevaluated: {outside:?}"
    );
    let translation = translation();
    // Apart from its translation inventory, the translation environment reads the
    // inventories of its evaluation context.
    let context: &dyn EvalEnvironment = &translation.values;
    let environment: &dyn EvalEnvironment = &translation;
    assert_eq!(environment.get_value("x"), context.get_value("x"));
    assert_eq!(environment.get_enum("x"), context.get_enum("x"));
    assert!(environment.get_function("f").is_none() && context.get_function("f").is_none());
    assert_eq!(
        environment.get_array_dimensions("x"),
        context.get_array_dimensions("x")
    );
    assert!(environment.deferred_parameter("x").is_none());
    assert!(context.translation().is_none());
    let value = eval_function(
        &func,
        name(),
        &translation,
        &EvalLimits::default(),
        0,
        test_span(),
    )
    .expect("the reader runs at translation");
    // The root resolves to `/` on Unix and to the current drive root (`D:/`) on
    // Windows, never to a verbatim `//?/` path.
    let Value::String(root) = value else {
        panic!("fullPathName yields a string");
    };
    if cfg!(windows) {
        assert!(root.len() == 3 && root.ends_with(":/"), "{root}");
    } else {
        assert_eq!(root, "/");
    }
}

/// A function body reads one element of an array the environment supplies:
/// `y := table[k]` is the `k`-th element, as it is for a local array.
#[test]
fn a_subscripted_read_of_an_environment_array_is_one_element() {
    let mut func = Function::new("test.pick", Span::DUMMY);
    func.add_input(integer_param("k"));
    func.add_output(integer_param("y"));
    func.pure = true;
    func.body = vec![assign(
        component_reference("y"),
        Expression::VarRef {
            name: rumoca_core::Reference::new("table"),
            subscripts: vec![Subscript::Expr {
                expr: Box::new(var_ref("k")),
                span: test_span(),
            }],
            span: Span::DUMMY,
        },
    )];
    let mut ctx = EvalContext::new();
    ctx.add_parameter(
        "table",
        Value::Array(vec![
            Value::Integer(10),
            Value::Integer(20),
            Value::Integer(30),
        ]),
    );

    let result = eval_function(
        &func,
        vec![Value::Integer(2)],
        &ctx,
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
    .expect("table[2] evaluates");

    assert_eq!(result.as_integer(), Some(20));
}
