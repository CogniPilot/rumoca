//! Record outputs assigned field by field against their declared layout.

use super::*;

/// `head.field` as an assignment target: one exact part per component.
fn field_target(record: &str, field: &str) -> ComponentReference {
    let part = |ident: &str, id: u32| rumoca_core::ComponentRefPart {
        ident: ident.to_string(),
        span: test_span(),
        subs: Vec::new(),
        def_id: rumoca_core::DefId::new(u64::from(id)),
    };
    ComponentReference::construct(false, test_span(), vec![part(record, 31), part(field, 32)])
        .expect("fixture field target is exact")
}

/// The record constructor of `test.R` (MLS 3.6 §12.6): its inputs are the
/// record's declared fields, in declaration order.
fn record_constructor(fields: Vec<rumoca_core::FunctionParam>) -> Function {
    let mut constructor = Function::new("test.R", Span::DUMMY);
    constructor.is_constructor = true;
    constructor.pure = true;
    for field in fields {
        constructor.add_input(field);
    }
    constructor
}

fn record_param(name: &str) -> rumoca_core::FunctionParam {
    function_param(name, "test.R", rumoca_core::TypeId::new(20))
        .with_type_class(rumoca_core::ClassType::Record)
}

fn record_fold(
    func: &Function,
    fields: Vec<rumoca_core::FunctionParam>,
    args: Vec<Value>,
) -> Result<Value, EvalError> {
    let mut ctx = super::declared_types::typed_context();
    ctx.add_function(record_constructor(fields));
    eval_function(func, args, &ctx, &EvalLimits::default(), 0, Span::DUMMY)
}

/// `function f input Real total; output test.R r; algorithm <body>; end f;`
fn record_writer(body: Vec<Statement>) -> Function {
    let mut func = Function::new("test.split", Span::DUMMY);
    func.add_input(real_param("total"));
    func.add_output(record_param("r"));
    func.pure = true;
    func.body = body;
    func
}

/// MLS 3.6 §11.2.1 and §12.2: a record output is assigned field by field, and
/// a later statement reads the field it wrote (the MSL-style
/// `head.m := total - jaw; head.c := ... / head.m` of a mass split). The
/// returned record lists its fields in declaration order, whatever order the
/// statements wrote them in.
#[test]
fn record_output_is_assigned_field_by_field() {
    let func = record_writer(vec![
        assign(
            field_target("r", "m"),
            binary(
                rumoca_core::OpBinary::Sub,
                var_ref("total"),
                real_literal(0.5),
            ),
        ),
        assign(
            field_target("r", "c"),
            binary(
                rumoca_core::OpBinary::Mul,
                var_ref("r.m"),
                real_literal(2.0),
            ),
        ),
    ]);
    let result = record_fold(
        &func,
        vec![real_param("c"), real_param("m")],
        vec![Value::Real(2.0)],
    )
    .expect("a record output assigned field by field folds");
    let fields = result.as_record().expect("record value");
    assert_eq!(
        fields.iter().collect::<Vec<_>>(),
        [
            (&"c".to_string(), &Value::Real(3.0)),
            (&"m".to_string(), &Value::Real(1.5)),
        ]
    );
}

/// MLS 3.6 §10.6.13: an Integer written into a Real field is converted when it
/// is written, so a later read of the field computes in Real arithmetic:
/// `r.a := n; r.b := r.a - m` with n = 2^53 + 1, m = 2^53 gives b = 0, the
/// Real difference, not the Integer difference 1.
#[test]
fn record_field_write_converts_to_the_declared_field_type() {
    let mut func = Function::new("test.convert", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_input(integer_param("m"));
    func.add_output(record_param("r"));
    func.pure = true;
    func.body = vec![
        assign(field_target("r", "a"), var_ref("n")),
        assign(
            field_target("r", "b"),
            binary(rumoca_core::OpBinary::Sub, var_ref("r.a"), var_ref("m")),
        ),
    ];
    let result = record_fold(
        &func,
        vec![real_param("a"), real_param("b")],
        vec![
            Value::Integer(9_007_199_254_740_993),
            Value::Integer(9_007_199_254_740_992),
        ],
    )
    .expect("the record folds");
    let fields = result.as_record().expect("record value");
    assert_eq!(fields.get("a"), Some(&Value::Real(9_007_199_254_740_992.0)));
    assert_eq!(fields.get("b"), Some(&Value::Real(0.0)));
}

/// A record is a value only once every declared field has one (MLS 3.6
/// §12.4.4): a partial record, a field left to a declared default this
/// interpreter does not evaluate, a nested field whose enclosing record was
/// never built, and a record with no declared field layout in scope are all
/// refused rather than returned as a complete value.
#[test]
fn incomplete_or_unproven_records_are_refused() {
    let partial = record_writer(vec![assign(field_target("r", "m"), var_ref("total"))]);
    assert!(
        record_fold(
            &partial,
            vec![real_param("m"), real_param("c")],
            vec![Value::Real(1.0)],
        )
        .is_err()
    );

    let mut defaulted = real_param("c");
    defaulted.default = Some(real_literal(1.0));
    assert!(
        record_fold(
            &partial,
            vec![real_param("m"), defaulted],
            vec![Value::Real(1.0)],
        )
        .is_err()
    );

    let nested_target = ComponentReference::construct(
        false,
        test_span(),
        ["r", "inner", "x"]
            .iter()
            .zip(41..)
            .map(|(ident, id)| rumoca_core::ComponentRefPart {
                ident: (*ident).to_string(),
                span: test_span(),
                subs: Vec::new(),
                def_id: rumoca_core::DefId::new(id),
            })
            .collect(),
    )
    .expect("fixture nested target is exact");
    let nested = record_writer(vec![assign(nested_target, var_ref("total"))]);
    assert!(
        record_fold(
            &nested,
            vec![
                function_param("inner", "test.Inner", rumoca_core::TypeId::new(21))
                    .with_type_class(rumoca_core::ClassType::Record)
            ],
            vec![Value::Real(1.0)],
        )
        .is_err()
    );

    let complete = record_writer(vec![assign(field_target("r", "m"), var_ref("total"))]);
    let no_layout = eval_function(
        &complete,
        vec![Value::Real(1.0)],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    );
    assert!(
        no_layout.is_err(),
        "no constructor, no field layout: {no_layout:?}"
    );

    let untouched = record_writer(Vec::new());
    assert!(record_fold(&untouched, vec![real_param("m")], vec![Value::Real(1.0)]).is_err());
}

/// A field read before any statement wrote it has no value: the record
/// output is not given an invented default.
#[test]
fn unassigned_record_output_field_is_not_invented() {
    let mut func = record_writer(Vec::new());
    func.add_output(real_param("y"));
    func.body = vec![assign(component_reference("y"), var_ref("r.m"))];
    assert!(record_fold(&func, vec![real_param("m")], vec![Value::Real(1.0)]).is_err());
}

/// `test.R(a, b)`, the record constructor called as a declaration binding.
fn constructed(a: f64, b: f64) -> Expression {
    Expression::FunctionCall {
        name: rumoca_core::Reference::new("test.R"),
        args: vec![real_literal(a), real_literal(b)],
        is_constructor: true,
        span: Span::DUMMY,
    }
}

/// A record declared with a binding keeps the binding's fields and takes a
/// later field write (`output R r = R(1, 2); algorithm r.a := 3;`); an Integer
/// written to its Real field reads back as a Real.
#[test]
fn an_initialised_record_output_takes_a_field_update() {
    let mut output = record_param("r");
    output.default = Some(constructed(1.0, 2.0));
    let mut func = Function::new("test.update", Span::DUMMY);
    func.add_input(real_param("total"));
    func.add_output(output);
    func.pure = true;
    func.body = vec![assign(field_target("r", "a"), integer_literal(3))];
    let result = record_fold(
        &func,
        vec![real_param("a"), real_param("b")],
        vec![Value::Real(1.0)],
    )
    .expect("the field update folds");
    let fields = result.as_record().expect("record value");
    assert_eq!(fields.get("a"), Some(&Value::Real(3.0)));
    assert_eq!(fields.get("b"), Some(&Value::Real(2.0)));
}

/// The same for a protected local record read back through a Real output.
#[test]
fn an_initialised_record_local_takes_a_field_update() {
    let mut local = record_param("q");
    local.default = Some(constructed(1.0, 2.0));
    let mut func = Function::new("test.localUpdate", Span::DUMMY);
    func.add_input(real_param("total"));
    func.add_local(local);
    func.add_output(real_param("y"));
    func.pure = true;
    func.body = vec![
        assign(field_target("q", "b"), integer_literal(5)),
        assign(
            component_reference("y"),
            binary(rumoca_core::OpBinary::Add, var_ref("q.a"), var_ref("q.b")),
        ),
    ];
    assert_eq!(
        record_fold(
            &func,
            vec![real_param("a"), real_param("b")],
            vec![Value::Real(1.0)],
        )
        .expect("the local field update folds"),
        Value::Real(6.0)
    );
}

/// `if given then <target> := 3; end if;`
fn written_when_given(target: ComponentReference) -> Statement {
    Statement::If {
        cond_blocks: vec![StatementBlock {
            cond: var_ref("given"),
            stmts: vec![assign(target, real_literal(3.0))],
        }],
        else_block: None,
        span: test_span(),
    }
}

/// `function test.make input Boolean given; output test.R r; protected Real
/// a; Real b; algorithm a := 2; if given then b := 3; end if; r.a := a;
/// r.b := b; end test.make;`, the body a record output written through
/// locals takes once flattened: the last two lines copy the locals into the
/// output whether or not `b` was written.
fn written_through_locals() -> Function {
    let mut func = Function::new("test.make", Span::DUMMY);
    func.add_input(boolean_param("given"));
    func.add_output(record_param("r"));
    func.add_local(real_param("a"));
    func.add_local(real_param("b"));
    func.pure = true;
    func.body = vec![
        assign(component_reference("a"), real_literal(2.0)),
        written_when_given(component_reference("b")),
        assign(field_target("r", "a"), var_ref("a")),
        assign(field_target("r", "b"), var_ref("b")),
    ];
    func
}

fn ab_fields() -> Vec<rumoca_core::FunctionParam> {
    vec![real_param("a"), real_param("b")]
}

/// `test.make(given).<field>` evaluated where a model binding reads it.
fn model_field_read(given: bool, field: &str) -> Result<Value, EvalError> {
    let mut ctx = super::declared_types::typed_context();
    ctx.add_function(record_constructor(ab_fields()));
    ctx.add_function(written_through_locals());
    let read = Expression::FieldAccess {
        base: Box::new(call("test.make", vec![bool_literal(given)])),
        field: field.to_string(),
        field_def_id: rumoca_core::DefId::new(32),
        span: test_span(),
    };
    crate::constant::eval_expr(&read, &ctx)
}

/// MLS 3.7 §12.4.4: a local declared without a binding has no value until it
/// is assigned, and copying it into a field is not a use of it. The returned
/// record carries that field without a value, never the slot's zero, so the
/// whole record, taken as a value, is refused by the local's name; a read of
/// the written field alone folds (below).
#[test]
fn a_field_copied_from_an_unwritten_local_is_returned_without_a_value() {
    let error = record_fold(
        &written_through_locals(),
        ab_fields(),
        vec![Value::Bool(false)],
    )
    .expect_err("the whole record holds a field without a value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );

    let written = record_fold(
        &written_through_locals(),
        ab_fields(),
        vec![Value::Bool(true)],
    )
    .expect("the record folds when both fields are written");
    let fields = written.as_record().expect("record value");
    assert_eq!(fields.get("b"), Some(&Value::Real(3.0)));
}

/// A model binding reading the unwritten field of a call's record is absent:
/// the parameter fold skips it as a value it cannot settle, never as zero,
/// while a binding reading the written field of the same call still folds.
#[test]
fn a_model_read_of_an_unwritten_call_field_is_absent_and_its_written_sibling_folds() {
    assert_eq!(
        model_field_read(false, "a").expect("written field"),
        Value::Real(2.0)
    );
    let error = model_field_read(false, "b").expect_err("an unwritten field has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
    assert_eq!(
        error.runtime_dependent_reason(),
        Some(crate::constant::RuntimeDependentReason::Absent)
    );
    assert_eq!(
        model_field_read(true, "b").expect("written field"),
        Value::Real(3.0)
    );
}

/// A computation reading a local nobody assigned is refused as absent, by
/// the local's name, instead of computing with the slot's zero.
#[test]
fn a_computation_reading_an_unwritten_local_is_absent() {
    let mut func = written_through_locals();
    func.body = vec![
        written_when_given(component_reference("b")),
        assign(field_target("r", "a"), real_literal(2.0)),
        assign(
            field_target("r", "b"),
            binary(rumoca_core::OpBinary::Add, var_ref("b"), real_literal(1.0)),
        ),
    ];
    let error = record_fold(&func, ab_fields(), vec![Value::Bool(false)])
        .expect_err("`b + 1` reads an unwritten local");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
}

/// A scalar output declared without a binding and written only under a
/// branch not taken is absent when the function returns it, not zero.
#[test]
fn an_unwritten_scalar_output_is_absent() {
    let mut func = Function::new("test.maybe", Span::DUMMY);
    func.add_input(boolean_param("given"));
    func.add_output(real_param("y"));
    func.pure = true;
    func.body = vec![written_when_given(component_reference("y"))];
    let error = record_fold(&func, ab_fields(), vec![Value::Bool(false)])
        .expect_err("an output nobody wrote has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "y"),
        "{error:?}"
    );
    assert_eq!(
        record_fold(&func, ab_fields(), vec![Value::Bool(true)]).expect("written output"),
        Value::Real(3.0)
    );
}

/// `test.wrap(2, test.make(given).b).<field>` read where a model binding
/// reads it, with `function test.wrap input Real a; input Real b; output
/// test.R r; algorithm r.a := a; r.b := b; end test.wrap;`.
fn wrapped_field_read(given: bool, field: &str) -> Result<Value, EvalError> {
    let mut wrap = Function::new("test.wrap", Span::DUMMY);
    wrap.add_input(real_param("a"));
    wrap.add_input(real_param("b"));
    wrap.add_output(record_param("r"));
    wrap.pure = true;
    wrap.body = vec![
        assign(field_target("r", "a"), var_ref("a")),
        assign(field_target("r", "b"), var_ref("b")),
    ];
    let mut ctx = super::declared_types::typed_context();
    ctx.add_function(record_constructor(ab_fields()));
    ctx.add_function(written_through_locals());
    ctx.add_function(wrap);
    let unwritten = Expression::FieldAccess {
        base: Box::new(call("test.make", vec![bool_literal(given)])),
        field: "b".to_string(),
        field_def_id: rumoca_core::DefId::new(32),
        span: test_span(),
    };
    let read = Expression::FieldAccess {
        base: Box::new(call("test.wrap", vec![real_literal(2.0), unwritten])),
        field: field.to_string(),
        field_def_id: rumoca_core::DefId::new(32),
        span: test_span(),
    };
    crate::constant::eval_expr(&read, &ctx)
}

/// A model binding that hands an unwritten call field to a function copies
/// it: the callee returns its record with that field still without a value,
/// the written field folds, and only a read of the copied one is absent.
#[test]
fn an_unwritten_call_field_handed_to_a_function_is_carried_into_its_record() {
    assert_eq!(
        wrapped_field_read(false, "a").expect("the written field folds"),
        Value::Real(2.0)
    );
    let error = wrapped_field_read(false, "b").expect_err("the copied field has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
    assert_eq!(
        wrapped_field_read(true, "b").expect("written"),
        Value::Real(3.0)
    );
}

/// `test.make` with `r.b := b + 1` in place of the copy `r.b := b`.
fn computed_from_locals() -> Function {
    let mut func = written_through_locals();
    func.name = "test.makeComputed".into();
    func.body[3] = assign(
        field_target("r", "b"),
        binary(rumoca_core::OpBinary::Add, var_ref("b"), real_literal(1.0)),
    );
    func
}

/// `function test.ignoresY input Real x; input Real y; output Real z;
/// algorithm z := x; end test.ignoresY;`
fn ignores_second() -> Function {
    let mut func = Function::new("test.ignoresY", Span::DUMMY);
    func.add_input(real_param("x"));
    func.add_input(real_param("y"));
    func.add_output(real_param("z"));
    func.pure = true;
    func.body = vec![assign(component_reference("z"), var_ref("x"))];
    func
}

/// A field computed from an unwritten local is refused where it is
/// computed, also when the call's record is handed on as an argument to a
/// function that never reads that field: a computation on nothing is not a
/// copy of nothing.
#[test]
fn a_field_computed_from_an_unwritten_local_is_refused_even_when_handed_on() {
    let mut ctx = super::declared_types::typed_context();
    ctx.add_function(record_constructor(ab_fields()));
    ctx.add_function(computed_from_locals());
    ctx.add_function(ignores_second());
    let field = Expression::FieldAccess {
        base: Box::new(call("test.makeComputed", vec![bool_literal(false)])),
        field: "b".to_string(),
        field_def_id: rumoca_core::DefId::new(32),
        span: test_span(),
    };
    let read = call("test.ignoresY", vec![real_literal(2.0), field]);
    let error = crate::constant::eval_expr_with_span(&read, &ctx, test_span())
        .expect_err("`b + 1` reads `b`");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
}

/// `function test.<name> input Boolean given; output Real y; protected
/// test.R s; algorithm <body>; end test.<name>;` folded with `given`, with
/// `test.make` in scope.
fn fold_with_record_local(body: Vec<Statement>, given: bool) -> Result<Value, EvalError> {
    let mut func = Function::new("test.copies", Span::DUMMY);
    func.add_input(boolean_param("given"));
    func.add_output(real_param("y"));
    func.add_local(record_param("s"));
    func.pure = true;
    func.body = body;
    let mut ctx = super::declared_types::typed_context();
    ctx.add_function(record_constructor(ab_fields()));
    ctx.add_function(written_through_locals());
    eval_function(
        &func,
        vec![Value::Bool(given)],
        &ctx,
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
}

fn make_given() -> Expression {
    call("test.make", vec![var_ref("given")])
}

fn make_given_field(field: &str) -> Expression {
    Expression::FieldAccess {
        base: Box::new(make_given()),
        field: field.to_string(),
        field_def_id: rumoca_core::DefId::new(32),
        span: test_span(),
    }
}

/// Assigning the unwritten field of a call's record is a copy, as handing it
/// to a function is: with nothing using the target, the function folds.
#[test]
fn assigning_an_unwritten_call_field_that_nothing_uses_folds() {
    let body = vec![
        assign(component_reference("y"), real_literal(1.0)),
        assign(field_target("s", "b"), make_given_field("b")),
    ];
    assert_eq!(
        fold_with_record_local(body, false).expect("`s.b` is never used"),
        Value::Real(1.0)
    );
}

/// A whole call record assigned to a record local keeps its unwritten field
/// without a value: the written field reads, the unwritten one is refused by
/// the name nothing assigned.
#[test]
fn a_record_copied_whole_keeps_its_unwritten_field_without_a_value() {
    let read = |field: &str| {
        vec![
            assign(component_reference("s"), make_given()),
            assign(
                component_reference("y"),
                binary(
                    rumoca_core::OpBinary::Mul,
                    var_ref(&format!("s.{field}")),
                    real_literal(1.0),
                ),
            ),
        ]
    };
    assert_eq!(
        fold_with_record_local(read("a"), false).expect("the written field"),
        Value::Real(2.0)
    );
    let error = fold_with_record_local(read("b"), false).expect_err("`s.b` has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
    assert_eq!(
        fold_with_record_local(read("b"), true).expect("written"),
        Value::Real(3.0)
    );
}

/// `test.remake(given).<field>` read where a model binding reads it, with
/// `function test.remake input Boolean given; output test.R r; algorithm r
/// := test.make(given); end test.remake;`.
fn remade_field_read(given: bool, field: &str) -> Result<Value, EvalError> {
    let mut remake = Function::new("test.remake", Span::DUMMY);
    remake.add_input(boolean_param("given"));
    remake.add_output(record_param("r"));
    remake.pure = true;
    remake.body = vec![assign(component_reference("r"), make_given())];
    let mut ctx = super::declared_types::typed_context();
    ctx.add_function(record_constructor(ab_fields()));
    ctx.add_function(written_through_locals());
    ctx.add_function(remake);
    let read = Expression::FieldAccess {
        base: Box::new(call("test.remake", vec![bool_literal(given)])),
        field: field.to_string(),
        field_def_id: rumoca_core::DefId::new(32),
        span: test_span(),
    };
    crate::constant::eval_expr(&read, &ctx)
}

/// A function that returns a call's record whole returns its unwritten field
/// still without a value: the written field folds, the other is absent.
#[test]
fn a_record_returned_whole_keeps_its_unwritten_field_without_a_value() {
    assert_eq!(
        remade_field_read(false, "a").expect("the written field"),
        Value::Real(2.0)
    );
    let error = remade_field_read(false, "b").expect_err("`b` has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
}

/// `test.reads<field>(test.make(given))` where a model binding reads it,
/// with `function test.readsField input test.R p; output Real y; algorithm
/// y := p.<field> * 1; end test.readsField;`.
fn record_input_read(given: bool, field: &str) -> Result<Value, EvalError> {
    let mut reads = Function::new("test.readsField", Span::DUMMY);
    reads.add_input(record_param("p"));
    reads.add_output(real_param("y"));
    reads.pure = true;
    reads.body = vec![assign(
        component_reference("y"),
        binary(
            rumoca_core::OpBinary::Mul,
            var_ref(&format!("p.{field}")),
            real_literal(1.0),
        ),
    )];
    let mut ctx = super::declared_types::typed_context();
    ctx.add_function(record_constructor(ab_fields()));
    ctx.add_function(written_through_locals());
    ctx.add_function(reads);
    let read = call(
        "test.readsField",
        vec![call("test.make", vec![bool_literal(given)])],
    );
    crate::constant::eval_expr_with_span(&read, &ctx, test_span())
}

/// A call's record handed whole to a function keeps its unwritten field
/// without a value there too: the callee computing with it is refused by
/// the name nothing assigned, and computing with the written field folds.
#[test]
fn a_record_argument_keeps_its_unwritten_field_without_a_value() {
    assert_eq!(
        record_input_read(false, "a").expect("the written field"),
        Value::Real(2.0)
    );
    let error = record_input_read(false, "b").expect_err("`p.b` has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
}
