//! A record binding that calls a function is one call (MLS §7.2.3): Flat
//! holds it once per record instance and every field binding reads it.

use std::collections::HashSet;

use rumoca_core::{CallResultId, Expression, VarName};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

const RECORD_AND_FUNCTIONS: &str = r#"
  record R
    Real x;
    Real y;
    Real z;
  end R;

  record Nest
    R part;
    Real w;
  end Nest;

  function f
    input Real u;
    output R r;
  algorithm
    r := R(x = u, y = 2 * u, z = 3 * u);
  end f;

  function g
    input Real u;
    output Nest o;
  algorithm
    o := Nest(part = f(u), w = u);
  end g;
"#;

struct Flattened {
    flat: flat::Model,
    source_map: rumoca_core::SourceMap,
}

impl std::ops::Deref for Flattened {
    type Target = flat::Model;

    fn deref(&self) -> &flat::Model {
        &self.flat
    }
}

fn flatten(body: &str, model: &str) -> Result<Flattened, String> {
    let source = format!("package P\n{RECORD_AND_FUNCTIONS}\n{body}\nend P;\n");
    let stored = rumoca_phase_parse::parse_to_ast(&source, "shared-record-calls.mo")
        .map_err(|error| format!("parse: {error:?}"))?;
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add("shared-record-calls.mo", &source);
    let resolved = rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree))
        .map_err(|error| format!("resolve: {error:?}"))?;
    let ast::InstancedTree { tree, mut overlay } =
        rumoca_phase_instantiate::instantiate(resolved, model)
            .map_err(|error| format!("instantiate: {error:?}"))?;
    rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, model)
        .map_err(|error| format!("typecheck: {error:?}"))?;
    let source_map = tree.source_map.clone();
    let flat = rumoca_phase_flatten::flatten_ref(&tree, &overlay, model)
        .map_err(|error| format!("flatten: {error:?}"))?;
    Ok(Flattened { flat, source_map })
}

fn to_dae(flattened: &Flattened) -> Result<(), String> {
    rumoca_phase_dae::to_dae(&flattened.flat, flattened.source_map.clone())
        .map(|_| ())
        .map_err(|error| format!("{error:?}"))
}

fn binding<'m>(flat: &'m flat::Model, name: &str) -> &'m Expression {
    flat.variables[&VarName::new(name)]
        .binding
        .as_ref()
        .unwrap_or_else(|| panic!("`{name}` keeps its binding"))
}

/// The shared calls a binding reads, outermost first.
fn read_calls(expression: &Expression) -> Vec<CallResultId> {
    let mut ids = Vec::new();
    let _ = expression.contains_subexpression(&rumoca_core::WithoutCallResults, |node| {
        if let Expression::CallResult { id, .. } = node {
            ids.push(*id);
        }
        false
    });
    ids
}

fn called_function(flat: &flat::Model, id: CallResultId) -> String {
    match &flat.call_results.get(id).expect("entry exists").call {
        Expression::FunctionCall { name, .. } => name.as_str().to_string(),
        other => panic!("entry holds a call, not {other:?}"),
    }
}

#[test]
fn every_field_reads_one_entry() {
    let flat = flatten(
        "model M\n  parameter Real u = 1;\n  parameter R r = f(u);\nend M;",
        "P.M",
    )
    .expect("model flattens");
    assert_eq!(
        flat.call_results.len(),
        1,
        "one call for one record binding"
    );
    for field in ["r.x", "r.y", "r.z"] {
        let Expression::FieldAccess { base, .. } = binding(&flat, field) else {
            panic!("`{field}` reads a field of the call");
        };
        assert!(
            matches!(base.as_ref(), Expression::CallResult { id, .. } if id.index() == 0),
            "`{field}` reads the one entry"
        );
    }
    assert!(called_function(&flat, CallResultId(0)).ends_with('f'));
    to_dae(&flat).expect("model reaches DAE");
}

fn asserted_table(text: &str) -> Flattened {
    flatten(
        &format!(
            r#"
        record Table
          String name;
          Integer sizeHint;
        end Table;

        function makeTable
          input String name;
          output Table table;
        algorithm
          table := Table(name, 1);
        end makeTable;

        model M
          parameter Boolean onFile = false;
          parameter Table table = makeTable(given);
          parameter String given = {text};
        equation
          assert(not onFile or table.name == "named", "missing table name");
        end M;
        "#
        ),
        "P.M",
    )
    .expect("model flattens")
}

#[test]
fn an_assertion_fixes_the_string_it_reads_from_a_shared_call() {
    let flat = asserted_table(r#""named""#);
    assert_eq!(flat.call_results.len(), 1, "the record binding is shared");
    assert!(matches!(
        binding(&flat, "table.name"),
        Expression::Literal { value: rumoca_core::Literal::String(text), .. } if text == "named"
    ));
    assert!(flat.variables[&VarName::new("table.name")].evaluate);
    assert!(flat.variables[&VarName::new("given")].evaluate);
    assert!(!flat.variables[&VarName::new("onFile")].evaluate);
    to_dae(&flat).expect("the assertion has no runtime String comparison");
}

#[test]
fn a_shared_call_keeps_an_argument_that_depends_on_a_tunable_parameter() {
    let flat = asserted_table(r#"if onFile then "named" else "other""#);
    assert!(!flat.variables[&VarName::new("onFile")].evaluate);
    assert!(!flat.variables[&VarName::new("table.name")].evaluate);
    assert_eq!(read_calls(binding(&flat, "table.name")), [CallResultId(0)]);
}

#[test]
fn a_read_in_the_call_arguments_is_found_through_a_field() {
    let flat = flatten(
        "model M\n  parameter Real hidden = 1;\n  parameter R r = f(hidden);\nend M;",
        "P.M",
    )
    .expect("model flattens");
    let mut reads = HashSet::new();
    binding(&flat, "r.y").collect_var_refs(&flat.flat, &mut reads);
    assert!(
        reads.iter().any(|name| name.as_str() == "hidden"),
        "the field read reaches `hidden` through its entry: {reads:?}"
    );
    let mut leaf_reads = HashSet::new();
    binding(&flat, "r.y").collect_var_refs(&rumoca_core::WithoutCallResults, &mut leaf_reads);
    assert!(leaf_reads.is_empty(), "only the entry holds the argument");
}

#[test]
fn one_base_under_two_prefixes_is_two_entries() {
    let flat = flatten(
        "model C\n  parameter Real u = 1;\n  parameter R r = f(u);\nend C;\n\
         model M\n  C c1(u = 1);\n  C c2(u = 2);\nend M;",
        "P.M",
    )
    .expect("model flattens");
    assert_eq!(flat.call_results.len(), 2, "each instance calls once");
    let first = read_calls(binding(&flat, "c1.r.x"));
    let second = read_calls(binding(&flat, "c2.r.x"));
    assert_eq!(first.len(), 1);
    assert_eq!(second.len(), 1);
    assert_ne!(first, second, "the instances read their own calls");
    assert_eq!(read_calls(binding(&flat, "c1.r.z")), first);
    to_dae(&flat).expect("model reaches DAE");
}

#[test]
fn a_constructor_keeps_each_field_binding() {
    let flat = flatten(
        "model M\n  parameter Real u = 1;\n  parameter R r = R(x = u, y = 2, z = 3);\nend M;",
        "P.M",
    )
    .expect("model flattens");
    assert!(
        flat.call_results.is_empty(),
        "a constructor is not a shared call"
    );
    assert!(read_calls(binding(&flat, "r.x")).is_empty());
}

#[test]
fn each_if_branch_reads_its_own_call() {
    let flat = flatten(
        "model M\n  parameter Boolean b = true;\n  parameter Real u = 1;\n  \
         parameter R r = if b then f(u) else f(2 * u);\nend M;",
        "P.M",
    )
    .expect("model flattens");
    assert_eq!(flat.call_results.len(), 2, "one call per branch");
    let Expression::If { .. } = binding(&flat, "r.x") else {
        panic!("the field keeps the choice between branches");
    };
    assert_eq!(read_calls(binding(&flat, "r.x")).len(), 2);
    assert_eq!(
        read_calls(binding(&flat, "r.x")),
        read_calls(binding(&flat, "r.z")),
        "every field reads the same two calls"
    );
    to_dae(&flat).expect("model reaches DAE");
}

#[test]
fn a_nested_record_reads_one_call() {
    let flat = flatten(
        "model M\n  parameter Real u = 1;\n  parameter Nest o = g(u);\nend M;",
        "P.M",
    )
    .expect("model flattens");
    assert_eq!(
        flat.call_results.len(),
        1,
        "one call for the whole nested value"
    );
    for field in ["o.part.x", "o.part.z", "o.w"] {
        assert_eq!(
            read_calls(binding(&flat, field)),
            vec![CallResultId(0)],
            "{field}"
        );
    }
    to_dae(&flat).expect("model reaches DAE");
}

#[test]
fn a_field_modifier_does_not_make_a_false_cycle() {
    let flat = flatten("model M\n  parameter R p1(x = 3) = f(p1.x);\nend M;", "P.M")
        .expect("model flattens");
    assert!(
        read_calls(binding(&flat, "p1.x")).is_empty(),
        "the modified field keeps only its own binding"
    );
    to_dae(&flat).expect("p1.y reads the call, which reads p1.x = 3: no cycle");
}

/// The base accepts this cyclic binding too (it reaches a DAE), so refusing
/// it is not this change's job. What sharing must keep is the dependency:
/// reading `p.y`'s references through the model reaches `p.y` again, so
/// whatever checks parameter cycles still sees this one.
#[test]
fn a_cycle_through_a_call_stays_visible_through_the_entry() {
    let flat = flatten("model M\n  parameter R p = f(p.y);\nend M;", "P.M")
        .expect("model flattens, as on the base");
    let binding = binding(&flat, "p.y");
    assert!(!read_calls(binding).is_empty(), "p.y reads the shared call");
    let mut names = Vec::new();
    binding.collect_var_refs(&flat.flat, &mut names);
    assert!(
        names.iter().any(|name| name.as_str() == "p.y"),
        "p.y's references, read through its call, include p.y: {names:?}"
    );
}

#[test]
fn an_array_of_records_still_reaches_dae() {
    let flat = flatten(
        "model M\n  parameter Real u = 1;\n  parameter R rs[2] = {f(u), f(2 * u)};\nend M;",
        "P.M",
    )
    .expect("model flattens");
    for variable in flat.variables.values() {
        if let Some(binding) = &variable.binding {
            for id in read_calls(binding) {
                assert!(
                    flat.call_results.get(id).is_some(),
                    "{} reads a real entry",
                    variable.name
                );
            }
        }
    }
    to_dae(&flat).expect("model reaches DAE");
}
