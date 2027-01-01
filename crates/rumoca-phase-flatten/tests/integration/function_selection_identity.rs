//! Flat resolves every call to exactly one exposed function declaration plus
//! exactly one selected implementation.  A short-class function alias inherits
//! its implementation, so the alias chain must terminate in a single body.
//!
//! When it does not, two `extends` clauses each contributing an algorithm
//! section, the function has two bodies, which MLS 3.7 §12.2 forbids (\"A
//! function can have at most one algorithm section\"). Flatten refuses the
//! function with `EF035` rather than pick an arbitrary body.

use miette::Diagnostic;
use rumoca_core::ExpressionVisitor;
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;
use rumoca_phase_flatten::FlattenError;

/// Both bases carry an algorithm section, so `ambiguous` inherits two rival
/// implementations and exposes neither exactly.
const AMBIGUOUS_ALIAS: &str = r#"
function baseA
  input Real u;
  output Real y;
algorithm
  y := u;
end baseA;

function baseB
  input Real u;
  output Real y;
algorithm
  y := 2 * u;
end baseB;

function ambiguous
  extends baseA;
  extends baseB;
end ambiguous;

model UsesAmbiguous
  Real x;
equation
  x = ambiguous(1.0);
end UsesAmbiguous;
"#;

/// The same alias shape with a single base: selection is exact, so flattening
/// must still succeed.  This keeps `EF025` a guard on ambiguity rather than a
/// blanket rejection of inherited function bodies.
const UNIQUE_ALIAS: &str = r#"
function baseA
  input Real u;
  output Real y;
algorithm
  y := u;
end baseA;

function aliasA
  extends baseA;
end aliasA;

model UsesUniqueAlias
  Real x;
equation
  x = aliasA(1.0);
end UsesUniqueAlias;
"#;

const AMBIGUOUS_FILE: &str = "<function_selection_identity_ambiguous>";
const UNIQUE_FILE: &str = "<function_selection_identity_unique>";

/// One source carried through parse, resolve, instantiate and typecheck, so
/// flattening runs on the same tree the compiler builds rather than on a
/// hand-assembled one.
struct Fixture {
    tree: ast::ClassTree,
    overlay: ast::InstanceOverlay,
    model_name: String,
}

impl Fixture {
    fn prepare(source: &str, file_name: &str, model_name: &str) -> Self {
        Self::prepare_with_options(source, file_name, model_name, Default::default())
    }

    fn prepare_with_options(
        source: &str,
        file_name: &str,
        model_name: &str,
        options: rumoca_phase_instantiate::InstantiateOptions,
    ) -> Self {
        let stored = rumoca_phase_parse::parse_to_ast(source, file_name).expect("source parses");
        let mut tree = ast::ClassTree::from_parsed(stored);
        tree.source_map.add(file_name, source);
        let resolved =
            rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
        let ast::InstancedTree { tree, mut overlay } =
            rumoca_phase_instantiate::instantiate_with_options(resolved, model_name, options)
                .expect("model instantiates");
        rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, model_name)
            .expect("model typechecks");
        Self {
            tree,
            overlay,
            model_name: model_name.to_string(),
        }
    }

    fn flatten(&self) -> Result<flat::Model, FlattenError> {
        rumoca_phase_flatten::flatten_ref(&self.tree, &self.overlay, &self.model_name)
    }
}

/// Gathers the call references a flat model still carries, so the positive
/// control can follow a call to the implementation it selected.
#[derive(Default)]
struct CallReferences {
    references: Vec<rumoca_core::Reference>,
}

impl ExpressionVisitor for CallReferences {
    // This model has no record-valued call, so Flatten makes no shared call.
    fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
        unreachable!("no shared call expected, found {id:?}");
    }

    fn visit_function_call(
        &mut self,
        name: &rumoca_core::Reference,
        args: &[rumoca_core::Expression],
        is_constructor: bool,
    ) {
        self.references.push(name.clone());
        self.walk_function_call(name, args, is_constructor);
    }
}

#[test]
fn ambiguous_alias_is_refused_as_a_function_with_two_bodies() {
    let fixture = Fixture::prepare(AMBIGUOUS_ALIAS, AMBIGUOUS_FILE, "UsesAmbiguous");
    let error = fixture
        .flatten()
        .expect_err("a function inheriting two algorithm sections has two bodies");
    let FlattenError::MultipleFunctionBodies { sections, .. } = &error else {
        panic!("expected a multiple-function-bodies failure, got {error:?}");
    };
    assert_eq!(*sections, 2);
    assert_eq!(
        error.code().map(|code| code.to_string()).as_deref(),
        Some("rumoca::flatten::EF035")
    );
}

#[test]
fn unique_alias_keeps_its_inherited_function_selection_identity() {
    let fixture = Fixture::prepare(UNIQUE_ALIAS, UNIQUE_FILE, "UsesUniqueAlias");
    let model = fixture
        .flatten()
        .expect("a single-base alias has an exact selection");

    let mut calls = CallReferences::default();
    for equation in &model.equations {
        calls.visit_expression(&equation.residual);
    }
    let [call] = calls.references.as_slice() else {
        panic!(
            "the alias call must survive flattening exactly once; got {:?}",
            calls.references
        );
    };
    assert_eq!(
        call.as_str(),
        "aliasA",
        "the call keeps the exposed alias as its display spelling"
    );

    let selected = call
        .resolved_function()
        .expect("an exactly selected call records its function instance");
    let implementation = model
        .functions
        .values()
        .find(|function| function.instance_id == Some(selected.instance_id))
        .unwrap_or_else(|| {
            let collected = model
                .functions
                .values()
                .map(|function| (function.name.as_str(), function.instance_id))
                .collect::<Vec<_>>();
            panic!(
                "the recorded instance {:?} must name a collected flat function; collected \
                 {collected:?}",
                selected.instance_id
            )
        });
    assert!(
        !implementation.body.is_empty(),
        "selection must reach the inherited algorithm body, not the empty alias shell"
    );
}

#[test]
fn unqualified_component_calls_keep_distinct_selected_package_shapes() {
    let source = r#"package TwoFunctionShapes
  partial package Root
    constant String names[:];
    constant Integer nS = size(names, 1);
    constant Integer n = nS;
  end Root;
  partial package Base
    extends Root;
    function f
      input Real x[n];
      output Real y;
    algorithm
      y := sum(x);
    end f;
    model State
      Real x[n];
      Real y;
    equation
      x = fill(1.0, n);
      y = f(x);
    end State;
  end Base;
  package Selected
    extends Base(names={"a", "b"});
  end Selected;
  model Box
    replaceable package Medium = Base;
    Medium.State state;
  end Box;
  package Other
    extends Base(names={"a", "b", "c"});
  end Other;
  model Top
    Box box(redeclare package Medium = Selected);
    Box other(redeclare package Medium = Other);
  end Top;
end TwoFunctionShapes;
"#;
    let model = Fixture::prepare(source, "<two_function_shapes>", "TwoFunctionShapes.Top")
        .flatten()
        .expect("selected package calls flatten");
    let mut calls = CallReferences::default();
    for equation in &model.equations {
        calls.visit_expression(&equation.residual);
    }
    for (package, extent) in [("Selected", 2), ("Other", 3)] {
        let name = format!("TwoFunctionShapes.{package}.f");
        let function = model
            .functions
            .values()
            .find(|function| function.name.as_str() == name)
            .expect("call retains selected package");
        assert_eq!(function.inputs[0].effective_type.dimensions(), &[extent]);
        assert!(calls.references.iter().any(|call| call.as_str() == name));
    }
}

const CLASS_PACKAGE_READS: &str = r#"
model Base
  partial package Parameters
    constant Integer steps;
  end Parameters;
  package Original
    extends Parameters(steps=10);
  end Original;
  replaceable package Config = Original constrainedby Parameters;
  function iterations
    input Integer extra;
    output Integer count;
  algorithm
    count := Config.steps + extra;
  end iterations;
  input Integer k = 0;
  output Integer n;
equation
  n = iterations(k);
end Base;

package Selected
  extends Base.Parameters(steps=5);
end Selected;

model Middle
  extends Base;
end Middle;

model Derived
  extends Middle(redeclare package Config=Selected);
end Derived;

model Pair
  Middle first;
  Middle second(redeclare package Config=Selected);
  Derived third;
end Pair;
"#;

fn selected_count(model: &flat::Model, reference: &rumoca_core::Reference) -> i64 {
    use rumoca_core::{Expression, Literal, Statement};
    let call = reference.resolved_function().expect("resolved function");
    let function = model
        .get_function_instance(call.instance_id)
        .expect("reachable function");
    assert_eq!(reference.var_name(), &function.name);
    let [
        Statement::Assignment {
            value: Expression::Binary { lhs, .. },
            ..
        },
        ..,
    ] = function.body.as_slice()
    else {
        panic!("expected one addition: {:?}", function.body)
    };
    let Expression::Literal {
        value: Literal::Integer(value),
        ..
    } = lhs.as_ref()
    else {
        panic!("unfolded read {lhs:?}")
    };
    *value
}

#[test]
fn inline_package_modifiers_select_distinct_function_bodies() {
    let source = r#"
package F
  package A
    constant Real c=10;
    function f input Real x; output Real y; algorithm y:=c*x; end f;
    model P
      Real y = c*time;
      Real z = f(time);
      Real base = F.A.f(time);
    end P;
  end A;
  package B=A(c=30);
  model Parent
    replaceable package L=A;
    replaceable package R=A;
  end Parent;
  model Inner
    extends Parent;
    L.P left;
    R.P right;
    Real x, y, z;
  equation
    x=L.f(time);
    y=R.f(time);
    z=F.A.f(time);
  end Inner;
  model Pair
    Inner both(redeclare package L=A(c=1000), redeclare package R=A(c=4197));
    Inner named(redeclare package L=B);
  end Pair;
end F;
"#;
    let model = Fixture::prepare(source, "<inline-package>", "F.Pair")
        .flatten()
        .expect("flatten inline package selections");
    let mut calls = CallReferences::default();
    for equation in &model.equations {
        calls.visit_expression(&equation.residual);
    }
    let values: Vec<_> = calls
        .references
        .iter()
        .map(|call| selected_count(&model, call))
        .collect();
    assert_eq!(values, [1000, 4197, 10, 30, 10, 10]);

    // MLS §5.3, §7.3: the model belongs to the selected package. A call
    // explicitly through F.A still sees the original declaration.
    for (prefix, expected) in [
        ("both.left", 1000),
        ("both.right", 4197),
        ("named.left", 30),
        ("named.right", 10),
    ] {
        check_package_bindings(&model, prefix, expected);
        let base = &model.variables[&rumoca_core::VarName::new(format!("{prefix}.base"))].binding;
        let Some(rumoca_core::Expression::FunctionCall { name, .. }) = base else {
            panic!("expected an explicit call in {prefix}.base")
        };
        assert_eq!(selected_count(&model, name), 10, "{prefix}.base");
    }
}

fn check_package_bindings(model: &flat::Model, prefix: &str, expected: i64) {
    let binding = |field| {
        model.variables[&rumoca_core::VarName::new(format!("{prefix}.{field}"))]
            .binding
            .as_ref()
            .expect("nested model binding")
    };
    let rumoca_core::Expression::FunctionCall { name, .. } = binding("z") else {
        panic!("expected a call in {prefix}.z")
    };
    assert_eq!(selected_count(model, name), expected, "{prefix}.z");
    let rumoca_core::Expression::Binary { lhs, .. } = binding("y") else {
        panic!("expected a product in {prefix}.y")
    };
    assert!(
        matches!(
            lhs.as_ref(),
            rumoca_core::Expression::Literal { value: rumoca_core::Literal::Integer(v), .. }
                if *v == expected
        ),
        "{prefix}.y: {lhs:?}"
    );
}

/// Same declaration under two distinct selections, past the default depth
/// limit. Reverse the component order too, so a child can precede its parent.
#[test]
fn deeply_nested_members_retain_the_selecting_package_slot() {
    std::thread::Builder::new()
        .stack_size(32 * 1024 * 1024)
        .spawn(check_deep_package_selections)
        .expect("start deep instantiation")
        .join()
        .expect("deep package selections");
}

fn check_deep_package_selections() {
    use std::fmt::Write;
    const DEPTH: usize = 48;
    let mut source = String::from(
        r#"
package F
  package A
    constant Real c=10;
    function f input Real x; output Real y; algorithm y:=c*x; end f;
    model C0
      package Original0=F.A;
      Real y=c*time;
      Real z=f(time);
"#,
    );
    for level in 1..=DEPTH {
        let previous = level - 1;
        writeln!(source, "      package Original{level}=Original{previous};").unwrap();
    }
    writeln!(source, "      Real base=Original{DEPTH}.f(time); end C0;").unwrap();
    for level in 1..=DEPTH {
        let previous = level - 1;
        writeln!(
            source,
            "    model C{level} C{previous} child; end C{level};"
        )
        .unwrap();
    }
    writeln!(
        source,
        r#"
  end A;
  model Inner
    replaceable package M=A;
    M.C{DEPTH} root;
  end Inner;
  model Pair
    Inner a(redeclare package M=A(c=30));
    Inner b(redeclare package M=A(c=75));
  end Pair;
end F;
"#
    )
    .unwrap();
    let mut fixture = Fixture::prepare_with_options(
        &source,
        "<deep-package>",
        "F.Pair",
        rumoca_phase_instantiate::InstantiateOptions {
            depth_limit: DEPTH + 4,
            ..Default::default()
        },
    );
    let flat = fixture.flatten().expect("flatten deep selections");
    fixture.overlay.components.reverse();
    let reversed = fixture.flatten().expect("flatten reversed components");
    for (owner, expected) in [("a", 30), ("b", 75)] {
        let prefix = format!("{owner}.root{}", ".child".repeat(DEPTH));
        for model in [&flat, &reversed] {
            check_package_bindings(model, &prefix, expected);
            let base =
                &model.variables[&rumoca_core::VarName::new(format!("{prefix}.base"))].binding;
            let Some(rumoca_core::Expression::FunctionCall { name, .. }) = base else {
                panic!("expected an explicit call through the alias chain")
            };
            assert_eq!(selected_count(model, name), 10, "{prefix}.base");
        }
    }
}

#[test]
fn inherited_function_reads_the_redeclared_package_constants() {
    let model = Fixture::prepare(CLASS_PACKAGE_READS, "<inherited-settings>", "Derived")
        .flatten()
        .expect("flatten derived model");
    let mut calls = CallReferences::default();
    for equation in &model.equations {
        calls.visit_expression(&equation.residual);
    }
    assert_eq!(calls.references.len(), 1);
    assert_eq!(selected_count(&model, &calls.references[0]), 5);
}

#[test]
fn component_functions_use_only_their_own_package_selection() {
    let model = Fixture::prepare(CLASS_PACKAGE_READS, "<component-settings>", "Pair")
        .flatten()
        .expect("flatten component settings");
    let mut calls = CallReferences::default();
    for equation in &model.equations {
        calls.visit_expression(&equation.residual);
    }
    let mut counts: Vec<_> = calls
        .references
        .iter()
        .map(|reference| selected_count(&model, reference))
        .collect();
    counts.sort_unstable();
    assert_eq!(counts, [5, 5, 10]);
    let selected: Vec<_> = calls
        .references
        .iter()
        .filter(|r| selected_count(&model, r) == 5)
        .map(|r| r.resolved_function().unwrap().instance_id)
        .collect();
    assert_eq!(
        selected[0], selected[1],
        "identical selections share a specialization"
    );
}

#[test]
fn helper_inherits_only_its_callers_package_slot() {
    let source = CLASS_PACKAGE_READS
        .replace(
            "  input Integer k",
            r#"
  function wrapper
    input Integer arg;
    output Integer n;
  algorithm
    n := iterations(arg) + Base.iterations(arg);
  end wrapper;
  input Integer k"#,
        )
        .replace("n = iterations(k);", "n = wrapper(k);");
    let model = Fixture::prepare(&source, "<helper-settings>", "Derived")
        .flatten()
        .expect("flatten helper");
    let mut calls = CallReferences::default();
    for equation in &model.equations {
        calls.visit_expression(&equation.residual);
    }
    let outer = model
        .get_function_instance(calls.references[0].resolved_function().unwrap().instance_id)
        .unwrap();
    let [rumoca_core::Statement::Assignment { value, .. }] = outer.body.as_slice() else {
        panic!("missing wrapper")
    };
    let mut inner = CallReferences::default();
    inner.visit_expression(value);
    assert_eq!(inner.references.len(), 2);
    assert_eq!(selected_count(&model, &inner.references[0]), 5);
    assert_eq!(selected_count(&model, &inner.references[1]), 10);
}

#[test]
fn explicit_default_is_unaffected_by_a_package_redeclaration() {
    let source = CLASS_PACKAGE_READS.replace("n = iterations(k);", "n = Base.iterations(k);");
    let model = Fixture::prepare(&source, "<explicit-settings>", "Derived")
        .flatten()
        .expect("flatten explicit call");
    let mut calls = CallReferences::default();
    for equation in &model.equations {
        calls.visit_expression(&equation.residual);
    }
    assert_eq!(selected_count(&model, &calls.references[0]), 10);
}

#[test]
fn algorithm_tuple_call_selects_the_derived_package() {
    let source = CLASS_PACKAGE_READS
        .replace("output Integer count;", "output Integer count, other;")
        .replace(" + extra;", " + extra;\n    other := extra;")
        .replace(
            "  output Integer n;\nequation\n  n = iterations(k);",
            "  output Integer n, m;\nalgorithm\n  (n, m) := iterations(k);",
        );
    let model = Fixture::prepare(&source, "<algorithm-settings>", "Derived")
        .flatten()
        .expect("flatten tuple assignment");
    let [rumoca_core::Statement::FunctionCall { comp, .. }] =
        model.algorithms[0].statements.as_slice()
    else {
        panic!("expected tuple assignment");
    };
    assert_eq!(selected_count(&model, comp), 5);
}

#[test]
fn clocked_function_reads_the_redeclared_package_constants() {
    let source = CLASS_PACKAGE_READS.replace(
        "  n = iterations(k);",
        "  when Clock(0.01) then\n    n = iterations(sample(k));\n  end when;",
    );
    let model = Fixture::prepare(&source, "<clocked-settings>", "Derived")
        .flatten()
        .expect("flatten clocked model");
    let mut calls = CallReferences::default();
    let flat::WhenEquation::Assign { value, .. } = &model.when_chains[0].first().equations[0]
    else {
        panic!("expected clocked assignment")
    };
    calls.visit_expression(value);
    assert_eq!(calls.references.len(), 1);
    assert_eq!(selected_count(&model, &calls.references[0]), 5);
}

#[test]
fn a_captured_constant_collects_and_certifies_its_functions_record_constructor() {
    let source = r#"
partial package Base
    constant Real gain=1;
    constant Real defaultValue=value(gain);
    replaceable partial function value
        input Real p;
        output Real h;
    end value;
end Base;
package Concrete
    extends Base;
    record State
        Real x;
    end State;
    redeclare function extends value
    protected
        State state;
    algorithm
        state := State(x=p);
        h := state.x;
    end value;
end Concrete;
model Plant
    package Medium = Concrete(gain=2);
    Real y = Medium.defaultValue;
end Plant;
"#;
    let model = Fixture::prepare(source, "captured_constructor.mo", "Plant")
        .flatten()
        .expect("record calls in a captured function must have constructor identity");
    let function = model
        .functions
        .values()
        .find(|f| f.name.as_str() == "Plant.Medium.value")
        .expect("inherited binding calls the selected implementation");
    let rumoca_core::Statement::Assignment {
        value:
            rumoca_core::Expression::FunctionCall {
                name,
                is_constructor: true,
                ..
            },
        ..
    } = &function.body[0]
    else {
        panic!("expected a record constructor, got {:?}", function.body);
    };
    let constructor = &model.functions[name.var_name()];
    assert!(constructor.is_constructor);
    let target = name
        .resolved_function()
        .expect("exact constructor instance");
    assert_eq!(Some(target.instance_id), constructor.instance_id);
    assert_eq!(name.target_def_id(), constructor.def_id);
}
