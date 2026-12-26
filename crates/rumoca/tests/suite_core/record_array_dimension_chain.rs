//! An array dimension is evaluable at translation (MLS §10.1) through any
//! chain of parameter bindings, including bindings that select on enumeration
//! comparisons. Integer, Boolean, and enumeration evaluation at instantiation
//! share one recursion depth, so the enumeration comparison reached through
//! `nFM -> nFMDistributed` must be judged against the same bound as the
//! integer chain that reached it. A record array whose dimension is evaluated
//! expands into one record per element, `statesFM[k].p`, instead of keeping
//! one array coordinate per field.

use rumoca::Compiler;
use rumoca_core::VarName;

const SOURCE: &str = r#"
package DimensionChain
  record State
    Real p;
    Real T;
  end State;
  package Types
    type Structure = enumeration(a_v_b, a_vb, av_b, av_vb);
  end Types;
  model Base
    parameter Integer nNodes(min = 1) = 2 annotation(Evaluate = true);
    final parameter Integer n = nNodes;
  end Base;
  model Pipe
    extends Base;
    parameter Types.Structure modelStructure = Types.Structure.av_vb annotation(Evaluate = true);
    parameter Boolean useLumpedPressure = false annotation(Evaluate = true);
    final parameter Integer nFM = if useLumpedPressure then nFMLumped else nFMDistributed;
    final parameter Integer nFMDistributed = if modelStructure == Types.Structure.a_v_b then n + 1
      else if (modelStructure == Types.Structure.a_vb or modelStructure == Types.Structure.av_b) then n
      else n - 1;
    final parameter Integer nFMLumped = if modelStructure == Types.Structure.a_v_b then 2 else 1;
    State[nFM + 1] states;
  equation
    for i in 1:nFM + 1 loop
      states[i].p = i;
      states[i].T = 300;
    end for;
  end Pipe;
  model Top
    Pipe pipe(nNodes = 3);
  end Top;
end DimensionChain;
"#;

#[test]
fn a_record_array_dimension_through_an_enumeration_chain_expands() {
    let flat = Compiler::new()
        .model("DimensionChain.Top")
        .compile_str_flat(SOURCE, "DimensionChain.mo")
        .unwrap_or_else(|error| panic!("DimensionChain.Top flattens: {error:?}"));
    // nNodes = 3 under av_vb gives nFM = n - 1 = 2, so three records.
    for k in 1..=3 {
        for field in ["p", "T"] {
            let name = format!("pipe.states[{k}].{field}");
            assert!(
                flat.variables.contains_key(&VarName::new(&name)),
                "{name} missing; have {:?}",
                flat.variables.keys().collect::<Vec<_>>()
            );
        }
    }
    assert!(
        !flat
            .variables
            .contains_key(&VarName::new("pipe.states[4].p"))
    );
    assert!(!flat.variables.contains_key(&VarName::new("pipe.states.p")));
}

#[test]
fn forwarded_record_dimensions_use_the_selected_source_instance() {
    let source = r#"
model SelectedDimensions
  record Data
    parameter Integer n;
  end Data;
  record Bank
    parameter Data first;
    parameter Data second;
    parameter Data entries[2,2] =
      {{if i == j then first else second for j in 1:2} for i in 1:2};
  end Bank;
  model Sink
    Real a;
    Real b;
  equation
    a = time + 1;
    b = a*a;
  end Sink;
  model Branch
    Sink sink[data.n];
    parameter Data data;
  end Branch;
  model Layer
    parameter Data data;
    Branch branch(data=data);
  end Layer;
  parameter Bank bank(first(n=2), second(n=3));
  Layer layer[2,2](data=bank.entries);
end SelectedDimensions;
"#;
    let reversed = source.replace(
        "  parameter Bank bank(first(n=2), second(n=3));\n  Layer layer[2,2](data=bank.entries);",
        "  Layer layer[2,2](data=bank.entries);\n  parameter Bank bank(first(n=2), second(n=3));",
    );
    assert_selected_dimensions(source);
    assert_selected_dimensions(&reversed);
}

fn assert_selected_dimensions(source: &str) {
    let compiler = Compiler::new().model("SelectedDimensions");
    let flat = compiler
        .compile_str_flat(source, "SelectedDimensions.mo")
        .expect("the projected record fields determine the component extents");
    for (i, j, n) in [(1, 1, 2), (1, 2, 3), (2, 1, 3), (2, 2, 2)] {
        for k in 1..=4 {
            let name = format!("layer[{i},{j}].branch.sink[{k}].b");
            assert_eq!(
                flat.variables.contains_key(&VarName::new(&name)),
                k <= n,
                "{name}"
            );
        }
    }
    compiler
        .compile_str(source, "SelectedDimensions.mo")
        .expect("each expanded component must contribute both scalar equations");
}
