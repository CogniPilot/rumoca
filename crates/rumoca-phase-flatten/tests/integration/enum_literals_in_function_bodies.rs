//! MLS 3.7 §4.9.5, §7.3: a package constant of an enumeration type keeps the
//! spelling of the scope that declares it, `{Sub.Euler.Axis.z, ...}`, and a
//! short class modifier keeps the spelling of its own scope. A function that
//! reads the constant receives that value in its body; its literals must name
//! the cataloged enumeration literal by declaration, as the literals of a model
//! do, or the DAE cannot resolve them (ED008). `Rumoca.LieGroups.SO3` reads
//! its Euler sequence this way.

use rumoca_core::{CallResultId, Expression, ExpressionRewriter, Span, StatementRewriter};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

const SOURCE_NAME: &str = "enum_literals_in_function_bodies.mo";
const SOURCE: &str = r#"
package Lib
  package Sub
    package Euler
      type Axis = enumeration(x, y, z);
      function index
        input Sub.Euler.Axis axis;
        output Integer i;
      algorithm
        i := if axis == Sub.Euler.Axis.x then 1 elseif axis == Sub.Euler.Axis.y then 2 else 3;
      end index;
    end Euler;
    package Rep
      constant Sub.Euler.Axis sequence[3] = {Sub.Euler.Axis.z, Sub.Euler.Axis.y, Sub.Euler.Axis.x};
      function first
        input Real x;
        output Integer i;
      algorithm
        i := Sub.Euler.index(sequence[1]) + integer(0 * x);
      end first;
    end Rep;
    package Seqs
      package B232 = Sub.Rep(sequence = {Sub.Euler.Axis.y, Sub.Euler.Axis.z, Sub.Euler.Axis.y});
    end Seqs;
  end Sub;
  model PlainCall
    Real x = time;
    Integer first;
  equation
    first = Sub.Rep.first(x);
  end PlainCall;
  model ModifiedCall
    Real x = time;
    Integer first;
  equation
    first = Sub.Seqs.B232.first(x);
  end ModifiedCall;
end Lib;
"#;

fn flatten_with_sources(model: &str) -> (flat::Model, rumoca_core::SourceMap) {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let mut instanced =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("source instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&instanced.tree, &mut instanced.overlay, model)
        .expect("source typechecks");
    let flat = rumoca_phase_flatten::flatten_ref(&instanced.tree, &instanced.overlay, model)
        .unwrap_or_else(|error| panic!("{model} flattens: {error}"));
    (flat, instanced.tree.source_map.clone())
}

fn flatten(model: &str) -> flat::Model {
    flatten_with_sources(model).0
}

/// Every name a statement list reads.
#[derive(Default)]
struct Reads(Vec<String>);

impl ExpressionRewriter for Reads {
    fn rewrite_expression(&mut self, expr: &Expression) -> Expression {
        if let Expression::VarRef { name, .. } = expr {
            self.0.push(name.as_str().to_string());
        }
        self.walk_expression(expr)
    }

    fn rewrite_call_result(&mut self, id: CallResultId, span: Span) -> Expression {
        Expression::CallResult { id, span }
    }
}

impl StatementRewriter for Reads {}

/// The enumeration literals the body of the Flat function `first` reads.
fn literals_read_by_first(flat: &flat::Model) -> Vec<String> {
    let function = flat
        .functions
        .values()
        .find(|function| function.name.as_str().ends_with("first"))
        .expect("the model calls `first`");
    let mut reads = Reads::default();
    reads.rewrite_statements(&function.body);
    reads
        .0
        .into_iter()
        .filter(|name| name.contains(".Axis."))
        .collect()
}

fn assert_cataloged(model: &str, expected: &str) {
    let flat = flatten(model);
    let literals = literals_read_by_first(&flat);
    assert!(!literals.is_empty(), "{model}: `first` reads its sequence");
    for literal in &literals {
        assert!(
            flat.enum_literal_ordinals.contains_key(literal),
            "{model}: `{literal}` is not a cataloged literal {:?}",
            flat.enum_literal_ordinals.keys().collect::<Vec<_>>()
        );
    }
    assert!(
        literals.iter().any(|literal| literal.ends_with(expected)),
        "{model}: {literals:?}"
    );
}

#[test]
fn a_package_constant_read_in_a_function_names_cataloged_literals() {
    assert_cataloged("Lib.PlainCall", "Axis.z");
}

#[test]
fn a_modified_package_constant_read_in_a_function_names_cataloged_literals() {
    assert_cataloged("Lib.ModifiedCall", "Axis.y");
}

/// The DAE resolves every literal the function reads (ED008 before).
#[test]
fn a_function_reading_an_enumeration_constant_reaches_the_dae() {
    for model in ["Lib.PlainCall", "Lib.ModifiedCall"] {
        let (flat, sources) = flatten_with_sources(model);
        if let Err(error) = rumoca_phase_dae::to_dae(&flat, sources) {
            panic!("{model} reaches the DAE: {error:?}");
        }
    }
}
