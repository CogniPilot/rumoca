//! Record values a function writes whole, updates field by field inside
//! branches, and reads whole (MLS §12.4.4, §12.6): the record is split into
//! field locals, a whole write is projected (or held once when its value is a
//! call), and a whole read is reassembled by the record constructor from the
//! field locals current at the read.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at};

const WHOLE_VALUES: &str = r#"
within;
package W
  record Frame
    Integer generation;
    Real x[2];
    Real histogram[2];
  end Frame;
  function Empty
    output Frame f;
  algorithm
    f.generation := 0;
    f.x := zeros(2);
    f.histogram := {7, 8};
  end Empty;
  function Build
    input Boolean valid;
    input Integer g;
    input Real v;
    output Frame frame;
  protected
    Frame candidate;
  algorithm
    frame := Empty();
    if valid then
      candidate := Empty();
      candidate.x[1] := v;
      if v > 0 then
        candidate.generation := g;
        for k in 1:2 loop
          candidate.x[2] := candidate.x[2] + k * v;
        end for;
        frame := candidate;
      end if;
    end if;
  end Build;
  function Total
    input Frame f;
    output Real y;
  algorithm
    y := f.generation + 10 * f.x[1] + 100 * f.x[2] + 1000 * f.histogram[1];
  end Total;
  function Carry
    input Frame previous;
    input Real v;
    output Real y;
  protected
    Frame next;
  algorithm
    next := previous;
    if v > 0 then
      next.generation := next.generation + 1;
      next.x[2] := v;
    end if;
    y := Total(next);
  end Carry;
end W;

model ObserveWholeValues
  Real accepted = W.Total(W.Build(true, 3, 2));
  Real rejected = W.Total(W.Build(true, 3, -1));
  Real idle = W.Total(W.Build(false, 3, 2));
  Real carried = W.Carry(W.Frame(4, {1, 2}, {5, 6}), 9);
  Real kept = W.Carry(W.Frame(4, {1, 2}, {5, 6}), -9);
end ObserveWholeValues;
"#;

fn value(report: &rumoca_sim::EvalAtReport, name: &str) -> f64 {
    report
        .solver_y
        .iter()
        .find(|slot| slot.name.replace(' ', "") == name)
        .unwrap_or_else(|| panic!("missing solver value {name}"))
        .value
}

const CONSTRUCTOR_SIZED_RECORD: &str = r#"
model ConstructorSizedRecord
  record Sample
    Real points[:, 3];
    Integer offsets[:];
  end Sample;

  function readSample
    input Integer n;
    input Real scale;
    output Real result;
  protected
    Sample sample = Sample(fill(scale, n, 3), fill(1, n + 1));
  algorithm
    result := sum(sample.points) + size(sample.offsets, 1);
  end readSample;

  output Real small = readSample(2, 2 + time);
  output Real large = readSample(3, 2 + time);
end ConstructorSizedRecord;
"#;

#[test]
fn constructor_operands_size_colon_declared_record_fields() {
    let compiler = Compiler::new().model("ConstructorSizedRecord");
    let compiled = compiler
        .compile_str(CONSTRUCTOR_SIZED_RECORD, "ConstructorSizedRecord.mo")
        .expect("constructor operands prove the field extents");
    assert_constructor_sized_values(&compiled);
    let wrong_extent = CONSTRUCTOR_SIZED_RECORD.replace("fill(scale, n, 3)", "fill(scale, n, 4)");
    let error = compiler
        .compile_str(&wrong_extent, "ConstructorSizedRecord.mo")
        .expect_err("a constructor operand must agree with the fixed extent");
    assert!(format!("{error:?}").contains("axis 2 requires extent 3"));
}

#[test]
fn whole_constructor_assignments_size_colon_declared_record_fields() {
    let source = CONSTRUCTOR_SIZED_RECORD.replace(
        "Sample sample = Sample(fill(scale, n, 3), fill(1, n + 1));\n  algorithm",
        "Sample sample;\n  algorithm\n    sample := Sample(fill(scale, n, 3), fill(1, n + 1));",
    );
    let compiler = Compiler::new().model("ConstructorSizedRecord");
    let compiled = compiler
        .compile_str(&source, "ConstructorSizedRecord.mo")
        .expect("the whole-record assignment proves both field extents");
    assert_constructor_sized_values(&compiled);

    let resized = source.replace(
        "    result :=",
        "    sample := Sample(fill(scale, n + 1, 3), fill(1, n + 1));\n    result :=",
    );
    let error = compiler
        .compile_str(&resized, "ConstructorSizedRecord.mo")
        .expect_err("a changed extent needs a runtime-sized field");
    assert!(format!("{error:?}").contains("whole-record assignments change its extents"));
}

#[test]
fn factory_result_carries_colon_declared_record_field_extents() {
    let source = CONSTRUCTOR_SIZED_RECORD
        .replace(
            "  function readSample",
            r#"
  function makeSample
    input Integer n;
    input Real scale;
    output Sample sample;
  algorithm
    sample := Sample(fill(scale, n, 3), fill(1, n + 1));
  end makeSample;

  function readSample"#,
        )
        .replace(
            "Sample sample = Sample(fill(scale, n, 3), fill(1, n + 1));",
            "Sample sample = makeSample(n, scale);",
        );
    let compiled = Compiler::new()
        .model("ConstructorSizedRecord")
        .compile_str(&source, "ConstructorSizedRecord.mo")
        .expect("the specialized factory result carries both field extents");
    assert_constructor_sized_values(&compiled);
}

fn assert_constructor_sized_values(compiled: &rumoca::CompilationResult) {
    for (time, small, large) in [(0.0, 15.0, 22.0), (0.125, 15.75, 23.125)] {
        let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], time)
            .expect("the constructor-sized record should evaluate");
        assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
        assert_eq!(value(&probe.report, "small"), small);
        assert_eq!(value(&probe.report, "large"), large);
    }
}

#[test]
fn a_record_written_whole_updated_in_branches_and_read_whole_is_split() {
    let compiled = Compiler::new()
        .model("ObserveWholeValues")
        .compile_str(WHOLE_VALUES, "ObserveWholeValues.mo")
        .expect("whole writes, branch updates and whole reads of a record compile");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the split record DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    // `Total` weighs generation, x[1], x[2] and histogram[1] by 1, 10, 100 and
    // 1000; the histogram keeps the value `Empty()` held.
    assert_eq!(
        value(&probe.report, "accepted"),
        3.0 + 20.0 + 600.0 + 7000.0
    );
    assert_eq!(value(&probe.report, "rejected"), 7000.0);
    assert_eq!(value(&probe.report, "idle"), 7000.0);
    assert_eq!(value(&probe.report, "carried"), 5.0 + 10.0 + 900.0 + 5000.0);
    assert_eq!(value(&probe.report, "kept"), 4.0 + 10.0 + 200.0 + 5000.0);
}

const ARRAY_FIELDS: &str = r#"
within;
package A
  record Edge
    Integer id;
    Real r;
  end Edge;
  record State
    Edge edges[2];
  end State;
  function Count
    input Edge edges[:];
    output Real y;
  algorithm
    y := sum(edges.r);
  end Count;
  function CountState
    input State s;
    output Real y;
  algorithm
    y := Count(s.edges);
  end CountState;
  function Edges
    input Real u;
    output Real y;
  protected
    State s;
  algorithm
    s.edges[1].id := 1;
    s.edges[1].r := 1;
    s.edges[2].id := 2;
    s.edges[2].r := 2;
    if u > 0 then
      s.edges[2].r := u;
    end if;
    y := Count(s.edges);
  end Edges;
  function Whole
    input Real u;
    output Real y;
  protected
    State s;
  algorithm
    s.edges[1].id := 1;
    s.edges[1].r := 1;
    s.edges[2].id := 2;
    s.edges[2].r := 2;
    if u > 0 then
      s.edges[2].r := u;
    end if;
    y := CountState(s);
  end Whole;
end A;
model ObserveEdges
  Real y = A.Edges(3);
end ObserveEdges;
model ObserveWhole
  Real y = A.Whole(3);
end ObserveWhole;
"#;

/// An array-of-records field read whole is not split, so it keeps one
/// record-array local whose element fields the branch writes.
#[test]
fn an_array_of_records_read_whole_keeps_its_local() {
    let compiled = Compiler::new()
        .model("ObserveEdges")
        .compile_str(ARRAY_FIELDS, "ObserveEdges.mo")
        .expect("an array of records read whole compiles from its record-array local");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the record-array DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    assert_eq!(value(&probe.report, "y"), 4.0);
}

/// A record read whole whose array-of-records field is written below keeps
/// its source form (no constructor call reassembles struct-of-arrays
/// columns), and the existing record-array element owners evaluate it.
#[test]
fn a_record_with_a_written_record_array_field_keeps_its_source_form() {
    let compiled = Compiler::new()
        .model("ObserveWhole")
        .compile_str(ARRAY_FIELDS, "ObserveWhole.mo")
        .expect("a record read whole over a written record-array field compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the record DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    assert_eq!(value(&probe.report, "y"), 4.0);
}

/// MLS 3.7 §12.4.4: a split record whose only whole write is conditional
/// leaves its other fields unassigned on the untaken path, so reading it
/// whole is refused rather than reassembled from undefined field locals.
#[test]
fn a_conditionally_defined_split_record_read_whole_is_refused() {
    let source = r#"
within;
package U
  record Frame
    Integer generation;
    Real x[2];
  end Frame;
  function Empty
    output Frame f;
  algorithm
    f.generation := 0;
    f.x := zeros(2);
  end Empty;
  function Build
    input Real v;
    output Frame frame;
  protected
    Frame candidate;
  algorithm
    if v > 0 then
      candidate := Empty();
    end if;
    candidate.x[1] := v;
    if v > 1 then
      candidate.generation := 1;
    end if;
    frame := candidate;
  end Build;
end U;
model ObserveUndefined
  U.Frame f = U.Build(time + 2);
end ObserveUndefined;
"#;
    let error = Compiler::new()
        .model("ObserveUndefined")
        .compile_str(source, "ObserveUndefined.mo")
        .expect_err("a field unassigned on one path is not read");
    let message = error.to_string();
    assert!(
        message.contains("do not all have a definition"),
        "unexpected diagnostic: {message}"
    );
}

/// MLS 3.7 §11.2.1: a whole assignment evaluates its value before it writes
/// the record, so a value that reads the record being written sees its old
/// fields, not the fields an earlier part of the same write just stored.
#[test]
fn a_whole_write_reading_its_own_record_sees_the_old_fields() {
    let source = r#"
within;
package S
  record R
    Real x;
    Real y;
  end R;
  function Swap
    input Real v;
    output Real y;
  protected
    R r;
  algorithm
    r := R(v, 2 * v);
    if v > 0 then
      r.x := r.x + 1;
    end if;
    r := R(r.y, r.x);
    y := 100 * r.x + r.y;
  end Swap;
  function Named
    input Real v;
    output Real y;
  protected
    R r;
  algorithm
    r := R(v, v);
    if v > 0 then
      r.x := r.x + 1;
    end if;
    r := R(x = 1, y = r.x + 10);
    y := 100 * r.x + r.y;
  end Named;
end S;
model ObserveSelfReads
  Real swapped = S.Swap(3);
  Real named = S.Named(3);
end ObserveSelfReads;
"#;
    let compiled = Compiler::new()
        .model("ObserveSelfReads")
        .compile_str(source, "ObserveSelfReads.mo")
        .expect("a whole write reading its own record compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the self-reading record DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    // r = (4, 6) before the swap, so the swap gives (6, 4).
    assert_eq!(value(&probe.report, "swapped"), 604.0);
    // r.x = 4 before the write, so y = 4 + 10.
    assert_eq!(value(&probe.report, "named"), 114.0);
}

/// MLS 3.7 section 12.4.4: a record copied whole from an input, one of its
/// record fields replaced whole, other fields updated in a branch and the
/// record read whole is split into field locals, also when a nested field is
/// an array of records that a whole read cannot reassemble from columns.
const NESTED_WHOLE_WRITE: &str = r#"
package D
  record Cat
    Real pos[2];
    Integer n;
  end Cat;
  record Edge
    Boolean enabled;
    Real w;
  end Edge;
  record Graph
    Edge edges[2];
    Integer rev;
  end Graph;
  record Loc
    Cat catalog;
    Graph graph;
    Real g;
  end Loc;
  record Poses
    Real p[2]; Real pos2[3,2];
    Integer rev;
  end Poses;
  record Est
    Loc localization;
    Poses poses;
  end Est;
  record S
    Est estimator;
    Real w;
  end S;
  record Res
    Loc next;
    Boolean accepted;
  end Res;
  function MkRes
    input Loc l;
    output Res r;
  algorithm
    r.next := l;
    r.accepted := true;
  end MkRes;
  function ValidView
    input Cat c;
    input Poses p;
    output Boolean ok;
  algorithm
    ok := c.n > 0 and p.rev > 0;
  end ValidView;
  function ValidS
    input S s;
    output Boolean ok;
  algorithm
    ok := s.w > 0;
  end ValidS;
  function Pub
    input S previous;
    input Loc proposed;
    input Boolean captured;
    output S next;
  protected
    S candidate;
    Res published;
    Boolean valid; Integer slot;
  algorithm
    next := previous;
    published := MkRes(proposed);
    if published.accepted then
      candidate := previous;
      candidate.estimator.localization := published.next;
      valid := true; slot := published.next.catalog.n;
      if captured then
        candidate.estimator.poses.rev := previous.estimator.poses.rev + 1;
        candidate.estimator.poses.p[1] := published.next.catalog.pos[1]; candidate.estimator.poses.pos2[slot,:] := published.next.catalog.pos;
      end if;
      if valid then
        valid := ValidView(candidate.estimator.localization.catalog, candidate.estimator.poses);
      end if;
      if valid then
        valid := ValidS(candidate);
        if valid then next := candidate; end if;
      end if;
    end if;
  end Pub;
end D;
model Accepted
  parameter Real u = 1;
  D.S r = D.Pub(D.S(D.Est(D.Loc(D.Cat({1, 2}, 1), D.Graph({D.Edge(true, 1), D.Edge(false, 2)}, 5), 3), D.Poses({4, 5}, zeros(3,2), 6)), 7), D.Loc(D.Cat({u, 2}, 2), D.Graph({D.Edge(true, 3), D.Edge(true, 4)}, 6), 8), true);
  Real y = r.estimator.poses.p[1];
  Real z = r.estimator.localization.g;
  Real w = r.estimator.localization.graph.edges[2].w;
end Accepted;
model Rejected
  parameter Real u = 1;
  D.S r = D.Pub(D.S(D.Est(D.Loc(D.Cat({1, 2}, 1), D.Graph({D.Edge(true, 1), D.Edge(false, 2)}, 5), 3), D.Poses({4, 5}, zeros(3,2), 0)), 7), D.Loc(D.Cat({u, 2}, 2), D.Graph({D.Edge(true, 3), D.Edge(true, 4)}, 6), 8), false);
  Real y = r.estimator.poses.p[1];
  Real z = r.estimator.localization.g;
  Real w = r.estimator.localization.graph.edges[2].w;
end Rejected;
"#;

fn nested_whole_write_values(model: &str) -> [f64; 3] {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(NESTED_WHOLE_WRITE, "NestedWholeWrite.mo")
        .expect("a nested whole write beside an array of records compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the nested record DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    ["y", "z", "w"].map(|name| value(&probe.report, name))
}

#[test]
fn a_nested_record_replaced_whole_beside_an_array_of_records_is_split() {
    assert_eq!(nested_whole_write_values("Accepted"), [1.0, 8.0, 4.0]);
}

#[test]
fn a_rejected_nested_update_keeps_the_previous_record() {
    // The previous pose revision is 0, so the view check fails and the
    // result stays the previous record.
    assert_eq!(nested_whole_write_values("Rejected"), [4.0, 3.0, 2.0]);
}

/// MLS 3.7 section 12.4.4: a record local whose array-of-records field is
/// written element by element, replaced whole in the branches of a
/// conditional, passed to and returned from calls, and updated through a
/// nested record keeps one value per field.
const BRANCH_RECORD_ARRAY: &str = r#"
package G
  constant Integer cap = 3;
  record Edge
    Boolean enabled;
    Integer id;
    Real w;
  end Edge;
  record State
    Integer generation;
    Integer revision;
    Edge edges[cap];
  end State;
  record Insertion
    State state;
    Boolean accepted;
  end Insertion;
  function EmptyEdge
    output Edge result;
  algorithm
    result.enabled := false; result.id := 0; result.w := 0;
  end EmptyEdge;
  function Empty
    input Integer generation = 1;
    output State result;
  algorithm
    result.generation := generation; result.revision := 0;
    for i in 1:cap loop
      result.edges[i] := EmptyEdge();
    end for;
  end Empty;
  function Insert
    input State state;
    input Real w;
    output Insertion result;
  algorithm
    result.state := state;
    result.accepted := false;
    for i in 1:cap loop
      if not result.state.edges[i].enabled and not result.accepted then
        result.state.edges[i].enabled := true;
        result.state.edges[i].id := i;
        result.state.edges[i].w := w;
        result.accepted := true;
      end if;
    end for;
  end Insert;
  function Total
    input State s;
    output Real y;
  algorithm
    y := s.revision * 100 + s.generation * 10;
    for i in 1:cap loop
      if s.edges[i].enabled then y := y + s.edges[i].w; end if;
    end for;
  end Total;
  function Capture
    input State previous;
    input Boolean reset;
    input Real w;
    output Real y;
  protected
    State working; Insertion insertion; Boolean valid;
  algorithm
    y := -1;
    if reset then
      working := Empty(5);
    else
      working := previous;
    end if;
    valid := true;
    for slot in 1:cap loop
      if working.edges[slot].enabled and working.edges[slot].w > 100 then
        working.edges[slot] := EmptyEdge();
      end if;
    end for;
    insertion := Insert(working, w);
    working := insertion.state;
    valid := insertion.accepted;
    if valid then
      working.revision := if reset then 1 else previous.revision + 1;
      y := Total(working);
    end if;
  end Capture;
end G;
model M
  parameter Real w = 7;
  Real a = G.Capture(G.State(2, 3, {G.Edge(true, 1, 1.5), G.Edge(false, 0, 0), G.Edge(false, 0, 0)}), false, w);
  Real b = G.Capture(G.State(2, 3, {G.Edge(true, 1, 1.5), G.Edge(false, 0, 0), G.Edge(false, 0, 0)}), true, w);
end M;
"#;

#[test]
fn a_record_with_an_array_of_records_is_replaced_whole_in_branches_and_updated() {
    let compiled = Compiler::new()
        .model("M")
        .compile_str(BRANCH_RECORD_ARRAY, "BranchRecordArray.mo")
        .expect("a record local with an array-of-records field compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the record-array DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    // Kept previous record: revision 3 + 1, generation 2, and the inserted
    // edge of weight 7 beside the retained 1.5.
    assert_eq!(value(&probe.report, "a"), 400.0 + 20.0 + 1.5 + 7.0);
    // Reset record: revision 1, generation 5, one inserted edge.
    assert_eq!(value(&probe.report, "b"), 100.0 + 50.0 + 7.0);
}

/// MLS 3.7 section 11.2.1: statements run in order and the last write wins, so
/// a record copied whole and then updated field by field in straight-line
/// code holds the updated field where it is read whole afterwards.
const STRAIGHT_LINE_OVERWRITE: &str = r#"
package O
  record Catalog
    Real positions[2];
    Real rotations[2];
    Integer count;
  end Catalog;
  function Score
    input Catalog catalog;
    output Real y;
  algorithm
    y := sum(catalog.positions) + 10 * sum(catalog.rotations) + 100 * catalog.count;
  end Score;
  function Policy
    input Catalog catalog;
    input Real nodePosition[2];
    input Real nodeRotation[2];
    output Real y;
  protected
    Catalog policy;
  algorithm
    policy := catalog;
    policy.positions := nodePosition;
    policy.rotations := nodeRotation;
    y := Score(policy);
  end Policy;
end O;
model Overwrite
  parameter Real u = 1;
  Real y = O.Policy(O.Catalog({100, 200}, {300, 400}, 5), {u, 2}, {3, 4});
end Overwrite;
"#;

#[test]
fn a_record_copied_whole_then_updated_in_straight_line_code_keeps_the_update() {
    let compiled = Compiler::new()
        .model("Overwrite")
        .compile_str(STRAIGHT_LINE_OVERWRITE, "Overwrite.mo")
        .expect("a straight-line overwrite of a copied record compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the overwritten record DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    // The updated positions and rotations, and the copied count.
    assert_eq!(value(&probe.report, "y"), 3.0 + 70.0 + 500.0);
}

/// MLS 3.7 section 12.4.4: an output record whose array-of-records field is
/// filled element by element from calls and read through the fields of its
/// elements holds one column per element field.
const ELEMENT_CALLS: &str = r#"
package E
  record Proposal
    Real value;
    Boolean verified;
  end Proposal;
  record Batch
    Proposal proposals[3];
    Real nextSeeds[3];
    Real total;
  end Batch;
  function Verify
    input Real seed;
    output Proposal proposal;
  algorithm
    proposal.value := 2 * seed;
    proposal.verified := seed > 1.5;
  end Verify;
  function Run
    input Real base;
    output Batch result;
  algorithm
    result.total := 0;
    for rank in 1:3 loop
      result.proposals[rank] := Verify(base + rank);
      result.nextSeeds[rank] := result.proposals[rank].value + 1;
      result.total := result.total + (if result.proposals[rank].verified then 1 else 0);
    end for;
  end Run;
end E;
model Elements
  parameter Real base = 0.5;
  E.Batch b = E.Run(base);
  Real second = b.nextSeeds[2];
  Real total = b.total;
end Elements;
"#;

#[test]
fn an_array_of_records_filled_from_calls_and_read_by_fields_is_split() {
    let compiled = Compiler::new()
        .model("Elements")
        .compile_str(ELEMENT_CALLS, "Elements.mo")
        .expect("element-wise record calls with field reads compile");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the element-call DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    // Seeds 1.5, 2.5, 3.5: the second proposal is 5, so its next seed is 6;
    // seed 1.5 is not above 1.5, so two of three proposals verify.
    assert_eq!(value(&probe.report, "second"), 6.0);
    assert_eq!(value(&probe.report, "total"), 2.0);
}

/// MLS 3.7 section 12.4.4: a record local with an array-of-records field,
/// copied whole into a field of the output record, is split into columns and
/// the copy reads each column, since a constructor cannot reassemble an array
/// of records from them.
const RECORD_ARRAY_COPY: &str = r#"
package G
  constant Integer cap = 3;
  record Edge
    Boolean enabled;
    Integer id;
    Real w;
  end Edge;
  record State
    Integer generation;
    Integer revision;
    Edge edges[cap];
  end State;
  record Insertion
    State state;
    Boolean accepted;
  end Insertion;
  function EmptyEdge
    output Edge result;
  algorithm
    result.enabled := false; result.id := 0; result.w := 0;
  end EmptyEdge;
  function Empty
    input Integer generation = 1;
    output State result;
  algorithm
    result.generation := generation; result.revision := 0;
    for i in 1:cap loop
      result.edges[i] := EmptyEdge();
    end for;
  end Empty;
  function Insert
    input State state;
    input Real w;
    output Insertion result;
  algorithm
    result.state := state;
    result.accepted := false;
    for i in 1:cap loop
      if not result.state.edges[i].enabled and not result.accepted then
        result.state.edges[i].enabled := true;
        result.state.edges[i].id := i;
        result.state.edges[i].w := w;
        result.accepted := true;
      end if;
    end for;
  end Insert;
  function Total
    input State s;
    output Real y;
  algorithm
    y := s.revision * 100 + s.generation * 10;
    for i in 1:cap loop
      if s.edges[i].enabled then y := y + s.edges[i].w; end if;
    end for;
  end Total;
  record Update
    State state;
    Boolean accepted;
  end Update;
  function Capture
    input State previous;
    input Boolean reset;
    input Real w;
    output Update result;
  protected
    State working; Insertion insertion; Boolean valid; Real y;
  algorithm
    result.state := previous; result.accepted := false; y := -1;
    if reset then
      working := Empty(5);
    else
      working := previous;
    end if;
    valid := true;
    for slot in 1:cap loop
      if working.edges[slot].enabled and working.edges[slot].w > 100 then
        working.edges[slot] := EmptyEdge();
      end if;
    end for;
    insertion := Insert(working, w);
    working := insertion.state;
    valid := insertion.accepted;
    if valid then
      working.revision := if reset then 1 else previous.revision + 1;
      y := Total(working);
      result.state := working; result.accepted := true;
    end if;
  end Capture;
  function Probe
    input State previous;
    input Boolean reset;
    input Real w;
    output Real y;
  protected
    Update u;
  algorithm
    u := Capture(previous, reset, w);
    y := u.state.revision * 1000 + u.state.edges[2].w + (if u.accepted then 0.5 else 0);
  end Probe;
end G;
model M
  parameter Real w = 7;
  Real a = G.Probe(G.State(2, 3, {G.Edge(true, 1, 1.5), G.Edge(false, 0, 0), G.Edge(false, 0, 0)}), false, w);
  Real b = G.Probe(G.State(2, 3, {G.Edge(true, 1, 1.5), G.Edge(false, 0, 0), G.Edge(false, 0, 0)}), true, w);
end M;
"#;

#[test]
fn a_record_array_field_copied_whole_into_an_output_record_is_copied_by_column() {
    let compiled = Compiler::new()
        .model("M")
        .compile_str(RECORD_ARRAY_COPY, "RecordArrayCopy.mo")
        .expect("a whole copy of a split record with a record-array field compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the copied record DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    // Revision 4 with the new edge of weight 7 beside the kept 1.5, accepted.
    assert_eq!(value(&probe.report, "a"), 4000.0 + 7.0 + 0.5);
    // Reset to revision 1, whose second edge is the empty one, accepted.
    assert_eq!(value(&probe.report, "b"), 1000.0 + 0.5);
}

/// MLS 3.7 section 8.3.1: a whole-record equation whose value is a record
/// constructor nested in another equates every leaf field with the matching
/// field of the nested constructor, through the scalar record-lane path.
const NESTED_RECORD_EQUATION: &str = r#"
record Part
  Real a;
  Real b[2];
end Part;
record Wrap
  Part part;
  Real c;
end Wrap;
model M
  parameter Real u = 2;
  Wrap o;
  Real y = o.part.b[1] + o.c + o.part.a;
  Real z(start = 0);
equation
  o = Wrap(Part(u, {u + 1, 5}), 7);
  der(z) = -z + o.part.b[2];
end M;
"#;

#[test]
fn a_record_equation_over_a_nested_constructor_projects_each_lane() {
    let compiled = Compiler::new()
        .model("M")
        .compile_str(NESTED_RECORD_EQUATION, "NestedRecordEquation.mo")
        .expect("a nested record constructor equation compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the nested record equation DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    assert_eq!(value(&probe.report, "o.part.a"), 2.0);
    assert_eq!(value(&probe.report, "o.part.b[1]"), 3.0);
    assert_eq!(value(&probe.report, "o.part.b[2]"), 5.0);
    assert_eq!(value(&probe.report, "o.c"), 7.0);
    assert_eq!(value(&probe.report, "y"), 12.0);
}

/// MLS 3.7 section 12.4.4: an output record written through the fields of
/// individual elements of an array of records, in straight-line code, and
/// updated after a whole write from a call, keeps one value per field.
const ELEMENT_FIELD_WRITES: &str = r#"
package W
  record Edge
    Boolean enabled;
    Real w;
  end Edge;
  record State
    Integer generation;
    Real x[2];
    Edge edges[2];
  end State;
  function Base
    input Real u;
    output State s;
  algorithm
    s.generation := 1;
    s.x := {u, u};
    s.edges[1].enabled := false; s.edges[1].w := 0;
    s.edges[2].enabled := false; s.edges[2].w := 0;
  end Base;
  function Make
    input Real u;
    output State next;
  algorithm
    next := Base(u);
    next.x[2] := 5 * u;
    next.edges[1].enabled := true; next.edges[1].w := u;
    next.edges[2].enabled := u > 1; next.edges[2].w := 2 * u;
  end Make;
  function Read
    input Real u;
    output Real y;
  protected
    State s;
  algorithm
    s := Make(u);
    y := s.x[1] + s.x[2] + s.edges[1].w + (if s.edges[2].enabled then s.edges[2].w else 0);
  end Read;
end W;
model Elements
  parameter Real u = 2;
  Real small = W.Read(0.5);
  Real large = W.Read(u);
end Elements;
"#;

#[test]
fn element_field_writes_after_a_whole_call_write_are_split() {
    let compiled = Compiler::new()
        .model("Elements")
        .compile_str(ELEMENT_FIELD_WRITES, "ElementFieldWrites.mo")
        .expect("element field writes after a whole call write compile");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the element-field DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    // u = 0.5: x = {0.5, 2.5}, edge 1 weighs 0.5, edge 2 is disabled.
    assert_eq!(value(&probe.report, "small"), 3.5);
    // u = 2: x = {2, 10}, edge 1 weighs 2, edge 2 enabled and weighs 4.
    assert_eq!(value(&probe.report, "large"), 18.0);
}

/// MLS 3.7 section 11.2.1: an element of an array of records copied whole
/// from another element of the same output record reads that element's
/// current field values, including the field writes before the copy.
fn element_copy_model(body: &str) -> String {
    format!(
        r#"
record E Real u; Real w[2]; end E;
record S Integer n; E edges[2]; end S;
function L2
  input Real x;
  output S s;
algorithm
  s.n := 1;
  s.edges := {{E(1, {{1, 2}}), E(2, {{3, 4}})}};
{body}
end L2;
model ElementCopy
  S s = L2(7);
end ElementCopy;
"#
    )
}

fn assert_edges(body: &str, expected: [[f64; 3]; 2]) {
    let compiled = Compiler::new()
        .model("ElementCopy")
        .compile_str(&element_copy_model(body), "ElementCopy.mo")
        .expect("an element copy of an output record compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the element-copy DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    for (index, [u, w1, w2]) in expected.iter().enumerate() {
        let edge = index + 1;
        assert_eq!(value(&probe.report, &format!("s.edges[{edge}].u")), *u);
        assert_eq!(value(&probe.report, &format!("s.edges[{edge}].w[1]")), *w1);
        assert_eq!(value(&probe.report, &format!("s.edges[{edge}].w[2]")), *w2);
    }
}

#[test]
fn an_element_copy_after_field_writes_keeps_the_writes_and_a_later_update() {
    assert_edges(
        "  s.edges[2].u := x;
  s.edges[1] := s.edges[2];
  s.edges[1].w[1] := 9;",
        [[7.0, 9.0, 4.0], [7.0, 3.0, 4.0]],
    );
}

#[test]
fn an_element_copy_keeps_a_written_array_field_element() {
    assert_edges(
        "  s.edges[2].w[1] := x;
  s.edges[1] := s.edges[2];",
        [[2.0, 7.0, 4.0], [2.0, 7.0, 4.0]],
    );
}

#[test]
fn an_element_copy_keeps_a_written_scalar_field() {
    assert_edges(
        "  s.edges[2].u := x;
  s.edges[1] := s.edges[2];",
        [[7.0, 3.0, 4.0], [7.0, 3.0, 4.0]],
    );
}

#[test]
fn a_chain_of_element_copies_carries_each_update() {
    assert_edges(
        "  s.edges[2].u := x;
  s.edges[1] := s.edges[2];
  s.edges[1].w[2] := 8;
  s.edges[2] := s.edges[1];",
        [[7.0, 3.0, 8.0], [7.0, 3.0, 8.0]],
    );
}

/// A whole-record copy between two field writes of the output replaces every
/// earlier field write and is itself replaced field by field afterwards.
fn whole_copy_model(body: &str) -> String {
    format!(
        r#"
record Ed Real u; Real w[2]; end Ed;
record S Real m; Ed edges[2]; end S;
function L2
  input Real x;
  output S s;
protected
  S t;
algorithm
  t.m := 100;
  t.edges := {{Ed(10, {{11, 12}}), Ed(20, {{21, 22}})}};
{body}
end L2;
model WholeCopy
  S s = L2(7);
end WholeCopy;
"#
    )
}

fn whole_copy_values(body: &str) -> rumoca_sim::EvalAtReport {
    let compiled = Compiler::new()
        .model("WholeCopy")
        .compile_str(&whole_copy_model(body), "WholeCopy.mo")
        .expect("a whole-record copy in an output record compiles");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("the whole-copy DAE should evaluate");
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    probe.report
}

#[test]
fn a_field_write_before_a_whole_record_copy_is_replaced_by_the_copy() {
    let report = whole_copy_values(
        "  s.m := 5;
  s := t;
  s.edges := {Ed(1, {1, 2}), Ed(2, {3, 4})};",
    );
    assert_eq!(value(&report, "s.m"), 100.0);
    assert_eq!(value(&report, "s.edges[1].u"), 1.0);
    assert_eq!(value(&report, "s.edges[2].w[2]"), 4.0);
}

#[test]
fn an_element_field_write_after_a_whole_record_copy_updates_the_copy() {
    let report = whole_copy_values(
        "  s.m := 5;
  s := t;
  s.edges[2].u := x;",
    );
    assert_eq!(value(&report, "s.m"), 100.0);
    assert_eq!(value(&report, "s.edges[1].u"), 10.0);
    assert_eq!(value(&report, "s.edges[2].u"), 7.0);
    assert_eq!(value(&report, "s.edges[2].w[1]"), 21.0);
}

#[test]
fn an_element_copy_after_a_whole_record_copy_reads_the_copied_element() {
    let report = whole_copy_values(
        "  s.m := 5;
  s := t;
  s.edges[2].u := x;
  s.edges[1] := s.edges[2];",
    );
    assert_eq!(value(&report, "s.m"), 100.0);
    assert_eq!(value(&report, "s.edges[1].u"), 7.0);
    assert_eq!(value(&report, "s.edges[1].w[2]"), 22.0);
    assert_eq!(value(&report, "s.edges[2].u"), 7.0);
}
const RUNTIME_SIZED_RECORD: &str = r#"
model RuntimeSizedRecord
  record Sample
    Real points[:, 3];
    Integer offsets[:];
  end Sample;

  function makeSample
    input Integer n;
    output Sample sample;
  algorithm
    sample := Sample(fill(2.0, n, 3), fill(1, n + 1));
  end makeSample;

  function readSample
    input Integer n;
    output Real result;
  protected
    Sample sample = makeSample(n);
  algorithm
    result := sum(sample.points) + size(sample.offsets, 1);
  end readSample;

  output Real observed;
equation
  observed = readSample(if time < 0.05 then 2 else 3);
end RuntimeSizedRecord;
"#;

fn assert_runtime_record_results(source: &str, expected: [f64; 2]) {
    let compiled = Compiler::new()
        .model("RuntimeSizedRecord")
        .compile_str(source, "RuntimeSizedRecord.mo")
        .expect("the factory returns both runtime-sized fields");
    let wire = serde_json::to_string(&compiled.dae).expect("serialize runtime record types");
    let decoded: rumoca_ir_dae::Dae =
        serde_json::from_str(&wire).expect("replay runtime record types");
    assert_eq!(serde_json::to_string(&decoded).unwrap(), wire);
    for (dae, execution_policy) in [
        (&decoded, rumoca_sim::SimExecutionPolicy::Interpreter),
        (
            &compiled.dae,
            rumoca_sim::SimExecutionPolicy::NativeRequired,
        ),
    ] {
        let result = rumoca_sim::simulate_dae_with_diagnostics(
            dae,
            &SimOptions {
                t_end: 0.125,
                execution_policy,
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("{execution_policy:?}: {error}"));
        let observed = result
            .names
            .iter()
            .position(|name| name == "observed")
            .unwrap();
        let values = &result.data[observed];
        assert_eq!(values.first(), Some(&expected[0]), "{execution_policy:?}");
        assert_eq!(values.last(), Some(&expected[1]), "{execution_policy:?}");
    }
}

#[test]
fn runtime_record_results_keep_the_extents_of_each_invocation() {
    assert_runtime_record_results(RUNTIME_SIZED_RECORD, [15.0, 22.0]);

    let compiler = Compiler::new().model("RuntimeSizedRecord");
    let wrong_extent = RUNTIME_SIZED_RECORD.replace("fill(2.0, n, 3)", "fill(2.0, n, 4)");
    let error = compiler
        .compile_str(&wrong_extent, "RuntimeSizedRecord.mo")
        .expect_err("the second field axis is declared as 3");
    assert!(format!("{error:?}").contains("axis 2 requires extent 3"));
}

#[test]
fn runtime_record_fields_accept_more_general_axis_declarations() {
    let source = RUNTIME_SIZED_RECORD.replace("points[:, 3]", "points[:, :]");
    assert_runtime_record_results(&source, [15.0, 22.0]);
}

#[test]
fn runtime_record_fields_check_declared_axes_against_concrete_extents() {
    let source = RUNTIME_SIZED_RECORD.replace("points[:, 3]", "points[3, :]");
    assert_runtime_record_fault(&source, "axis 1 requires extent 3 but the value has 2");
}

fn assert_runtime_record_fault(source: &str, expected: &str) {
    let compiled = Compiler::new()
        .model("RuntimeSizedRecord")
        .compile_str(source, "RuntimeSizedRecord.mo")
        .expect("the shape or coordinate fault is known only at execution time");
    for execution_policy in [
        rumoca_sim::SimExecutionPolicy::Interpreter,
        rumoca_sim::SimExecutionPolicy::NativeRequired,
    ] {
        let error = rumoca_sim::simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.125,
                execution_policy,
                ..SimOptions::default()
            },
        )
        .expect_err("the first invocation violates a runtime tensor constraint");
        assert!(
            error.to_string().contains(expected),
            "{execution_policy:?}: expected {expected:?}, got {error}"
        );
    }
}

#[test]
fn runtime_record_elements_refuse_out_of_bounds_reads_and_writes() {
    let bad_read = RUNTIME_SIZED_RECORD.replace(
        "sum(sample.points) + size(sample.offsets, 1)",
        "sample.points[n+1, 3] + size(sample.offsets, 1)",
    );
    assert_runtime_record_fault(&bad_read, "tensor index 3");

    let bad_write = RUNTIME_SIZED_RECORD.replace(
        "Sample sample = makeSample(n);
  algorithm
    result := sum(sample.points)",
        "Sample sample = makeSample(n);
    Real points[:, 3] = sample.points;
  algorithm
    points[n+1, 3] := 4.0;
    result := sum(points)",
    );
    assert_runtime_record_fault(&bad_write, "tensor index 3");
}

#[test]
fn runtime_record_boolean_elements_read_as_canonical_true() {
    let source = RUNTIME_SIZED_RECORD
        .replace("Real points[:, 3]", "Boolean points[:, 3]")
        .replace("fill(2.0, n, 3)", "fill(true, n, 3)")
        .replace(
            "sum(sample.points) + size(sample.offsets, 1)",
            "(if sample.points[n, 3] then 10.0 else 0.0) + size(sample.offsets, 1)",
        );
    assert_runtime_record_results(&source, [13.0, 14.0]);
}

#[test]
fn runtime_record_field_copies_preserve_the_original_after_indexed_updates() {
    let source = RUNTIME_SIZED_RECORD.replace(
        "Sample sample = makeSample(n);
  algorithm
    result := sum(sample.points) + size(sample.offsets, 1);",
        "Sample sample = makeSample(n);
    Real points[:, 3] = sample.points;
  algorithm
    points[n, 3] := 4.0;
    result := sample.points[n, 3] + points[n, 3] * n * 3 + size(sample.offsets, 1);",
    );
    assert_runtime_record_results(&source, [29.0, 42.0]);
}

#[test]
fn runtime_record_fields_take_the_shape_of_an_indexed_local() {
    let source = RUNTIME_SIZED_RECORD
        .replace(
            "output Sample sample;
  algorithm
    sample := Sample(fill(2.0, n, 3), fill(1, n + 1));",
            "output Sample sample;
  protected
    Real points[:, 3] = fill(2.0, n, 3);
  algorithm
    points[n, 3] := 4.0;
    sample := Sample(points, fill(1, n + 1));",
        )
        .replace(
            "sum(sample.points) + size(sample.offsets, 1)",
            "sample.points[1, 1] + sample.points[n, 3] * n * 3 + size(sample.offsets, 1)",
        );
    assert_runtime_record_results(&source, [29.0, 42.0]);
}

#[test]
fn runtime_record_fields_project_fixed_width_rows() {
    let source = RUNTIME_SIZED_RECORD.replace(
        "Sample sample = makeSample(n);
  algorithm
    result := sum(sample.points) + size(sample.offsets, 1);",
        "Sample sample = makeSample(n);
    Real points[:, 3] = sample.points;
  algorithm
    points[n, 3] := 4.0;
    result := points[n,:] * {1.0, 2.0, 4.0} + size(sample.offsets, 1);",
    );
    assert_runtime_record_results(&source, [25.0, 26.0]);

    let bad_row = source.replace("points[n,:]", "points[n+1,:]");
    assert_runtime_record_fault(&bad_row, "tensor index 3");
}

#[test]
fn runtime_record_fields_take_a_primitive_runtime_result() {
    let source = RUNTIME_SIZED_RECORD
        .replace(
            "  function makeSample",
            "  function makePoints
    input Integer n;
    output Real points[:,3];
  algorithm
    points := fill(2.0, n, 3);
  end makePoints;

  function makeSample",
        )
        .replace(
            "Sample(fill(2.0, n, 3), fill(1, n + 1))",
            "Sample(makePoints(n), fill(1, n + 1))",
        );
    assert_runtime_record_results(&source, [15.0, 22.0]);
}

const RUNTIME_TUPLE_RECEIVER: &str = r"
record TupleCount
  Integer cells;
end TupleCount;

function tuplePair
  input Integer n;
  output Real matrix[:, 3];
  output Real coupled;
algorithm
  matrix := fill(2.0, n, 3);
  coupled := sum(matrix);
end tuplePair;

function tupleConsume
  input Integer n;
  output Real y;
protected
  TupleCount count = TupleCount(n);
  Real matrix[count.cells, 3];
  Real coupled;
algorithm
  (matrix, coupled) := tuplePair(n);
  y := sum(matrix) + coupled;
end tupleConsume;

model TupleDynamic
  Real y = tupleConsume(integer(time) + 2);
end TupleDynamic;
";

#[test]
fn tuple_receiver_checks_runtime_extent_before_later_function_statements() {
    let compiler = Compiler::new().model("TupleDynamic");
    let valid = compiler
        .compile_str(RUNTIME_TUPLE_RECEIVER, "TupleDynamic.mo")
        .expect("a whole runtime tuple receiver retains its tensor descriptor");
    let source = RUNTIME_TUPLE_RECEIVER.replace("TupleCount(n)", "TupleCount(n + 1)");
    let mismatch = compiler
        .compile_str(&source, "TupleDynamic.mo")
        .expect("the record field extent is known only when the function runs");
    let wire = serde_json::to_string(&valid.dae).expect("serialize checked tuple");
    let replayed: rumoca_ir_dae::Dae = serde_json::from_str(&wire).expect("replay checked tuple");
    assert_eq!(serde_json::to_string(&replayed).unwrap(), wire);
    for execution_policy in [
        rumoca_sim::SimExecutionPolicy::Interpreter,
        rumoca_sim::SimExecutionPolicy::NativeRequired,
    ] {
        let options = SimOptions {
            t_end: 0.125,
            execution_policy,
            ..SimOptions::default()
        };
        let result = rumoca_sim::simulate_dae_with_diagnostics(&replayed, &options)
            .unwrap_or_else(|error| panic!("{execution_policy:?}: {error}"));
        let observed = result.names.iter().position(|name| name == "y").unwrap();
        let observed = &result.data[observed];
        assert_eq!(observed.first(), Some(&24.0), "{execution_policy:?}");
        assert_eq!(observed.last(), Some(&24.0), "{execution_policy:?}");

        let error = rumoca_sim::simulate_dae_with_diagnostics(&mismatch.dae, &options)
            .expect_err("the tuple extent differs from its declared record field extent");
        assert!(
            format!("{error:?}")
                .contains("Tuple receiver matrix has an unexpected extent on axis 1"),
            "{execution_policy:?}: {error}"
        );
    }
}
