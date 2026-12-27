//! MLS 3.7 §11.2.2: a function's for-loop range may read an enclosing loop
//! index. `for k in i + 1:3` inside `for i in 1:3` has at most two iterations
//! for every `i`, so its domain is finite and known at translation time, as
//! `Rumoca.Planning.DubinsPolynomial.smoothOffsets` uses it to find the next
//! active segment. The function reaches the DAE (ED019 before).

use rumoca_ir_ast as ast;

const SOURCE_NAME: &str = "dependent_loop_ranges.mo";
const SOURCE: &str = r#"
package L
  function nextActiveTotal
    input Real len[3];
    output Real total;
  protected
    Integer next;
  algorithm
    total := 0;
    for segmentIndex in 1:3 loop
      if len[segmentIndex] > 1e-10 then
        next := 0;
        for candidateIndex in segmentIndex + 1:3 loop
          if next == 0 and len[candidateIndex] > 1e-10 then
            next := candidateIndex;
          end if;
        end for;
        total := total + (if next == 0 then 0 else len[next]);
      end if;
    end for;
  end nextActiveTotal;
  model M
    Real len[3] = {1 + time, 0, 2};
    Real total = nextActiveTotal(len);
  end M;
end L;
"#;

fn to_dae(model: &str) -> Result<(), String> {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let ast::InstancedTree { tree, mut overlay } =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("source instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, model)
        .expect("source typechecks");
    let source_map = tree.source_map.clone();
    let flat = rumoca_phase_flatten::flatten_ref(&tree, &overlay, model)
        .map_err(|error| format!("flatten: {error:?}"))?;
    rumoca_phase_dae::to_dae(&flat, source_map)
        .map(|_| ())
        .map_err(|error| format!("dae: {error:?}"))
}

#[test]
fn a_loop_range_starting_at_an_outer_index_reaches_the_dae() {
    to_dae("L.M").expect("the dependent loop domain is finite");
}
