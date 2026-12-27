//! MLS §12.4.3: `(a, b) := f(x)` calls the same function as `a := g(x)`
//! would, so a call statement inside a function a model inherits through
//! `extends` must name its callee as the expression call beside it does.
//! RumPakStd's tests call `Entities.Regatta.markContact(...)` from a function
//! of a test model; `markContact` is declared in `partial model RegattaBase`,
//! and its unqualified callees are rendered through the extending class.

use rumoca_core::{Expression, ExpressionVisitor, Reference};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

const SOURCE_NAME: &str = "<inherited_tuple_call_statement>";
const SOURCE: &str = r#"
package P
  package Entities
    partial model Base
      parameter Real k = 1;
      function pair
        input Real p[3];
        output Real gap;
        output Integer face;
      algorithm
        gap := p[1];
        face := 1;
      end pair;
      function single
        input Real x;
        output Real a;
      algorithm
        a := 3*x;
      end single;
      function contact
        input Real x;
        output Real y;
      protected
        Real s;
        Real g;
        Integer f;
      algorithm
        s := single(x);
        (g, f) := pair({x, 0, 0});
        y := s + g + f;
      end contact;
    end Base;
    model Child
      extends Base(k = 2);
    end Child;
  end Entities;
  model Tests
    function check
      output Boolean passed;
    protected
      Real y;
    algorithm
      y := Entities.Child.contact(1);
      passed := y > 0;
    end check;
    Boolean ok = check();
  end Tests;
  model Declared
    function check
      output Boolean passed;
    protected
      Real y;
    algorithm
      y := Entities.Base.contact(1);
      passed := y > 0;
    end check;
    Boolean ok = check();
  end Declared;
end P;
"#;

fn flatten(source: &str, model: &str) -> Result<flat::Model, String> {
    let stored = rumoca_phase_parse::parse_to_ast(source, SOURCE_NAME).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, source);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let mut instanced =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("source instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&instanced.tree, &mut instanced.overlay, model)
        .expect("source typechecks");
    rumoca_phase_flatten::flatten_ref(&instanced.tree, &instanced.overlay, model)
        .map_err(|error| error.to_string())
}

fn function<'m>(flat: &'m flat::Model, suffix: &str) -> &'m rumoca_core::Function {
    flat.functions
        .values()
        .find(|function| function.name.as_str().ends_with(suffix))
        .unwrap_or_else(|| {
            let names: Vec<_> = flat.functions.values().map(|f| f.name.as_str()).collect();
            panic!("flatten retains a function ending in {suffix}: {names:?}")
        })
}

struct Calls(Vec<Reference>);

impl ExpressionVisitor for Calls {
    fn visit_function_call(&mut self, name: &Reference, args: &[Expression], constructor: bool) {
        if !constructor {
            self.0.push(name.clone());
        }
        self.walk_function_call(name, args, constructor);
    }

    /// Function bodies hold no shared call results (MLS §7.2.3).
    fn visit_call_result(&mut self, _: rumoca_core::CallResultId) {}
}

/// The callee of the one expression call and of the one call statement in
/// `function`'s body.
fn callees(function: &rumoca_core::Function) -> (Reference, Reference) {
    let mut expression_calls = Calls(Vec::new());
    let mut statement_callee = None;
    for statement in &function.body {
        match statement {
            rumoca_core::Statement::Assignment { value, .. } => {
                expression_calls.visit_expression(value);
            }
            rumoca_core::Statement::FunctionCall { comp, outputs, .. } => {
                assert_eq!(outputs.len(), 2, "the tuple call keeps both outputs");
                statement_callee = Some(comp.clone());
            }
            _ => {}
        }
    }
    let [expression_callee] = expression_calls.0.as_slice() else {
        panic!("expected one expression call: {:?}", expression_calls.0);
    };
    let statement_callee = statement_callee
        .unwrap_or_else(|| panic!("expected the tuple call statement: {:?}", function.body));
    (expression_callee.clone(), statement_callee)
}

fn assert_consistent(callee: &Reference) {
    let structured = callee
        .component_ref()
        .expect("a callee keeps its structured path")
        .to_var_name();
    assert_eq!(
        structured.as_str(),
        callee.as_str(),
        "rendered and structured callee"
    );
}

#[test]
fn a_call_statement_in_an_inherited_function_names_its_callee_like_an_expression_call() {
    let flat = flatten(SOURCE, "P.Tests").expect("the inherited call statement flattens");
    let (single, pair) = callees(function(&flat, ".contact"));
    assert_consistent(&single);
    assert_consistent(&pair);
    let scope = single
        .as_str()
        .strip_suffix("single")
        .expect("the expression callee ends in its function's name");
    assert_eq!(
        pair.as_str(),
        format!("{scope}pair"),
        "expression callee {single:?}"
    );
}

/// The same body called through the declaring class, with nothing inherited.
#[test]
fn a_call_statement_called_through_the_declaring_class_flattens() {
    let source = SOURCE.replace("partial model Base", "model Base");
    let flat = flatten(&source, "P.Declared").expect("the declared call statement flattens");
    let (single, pair) = callees(function(&flat, ".contact"));
    assert_consistent(&single);
    assert_consistent(&pair);
}
