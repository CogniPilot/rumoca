//! Failure boundaries of the library function projection. Numerical checks
//! are in Rumoca.Tests.ArrayKernelTests.

use super::{Session, builtin_template_source, render_library_functions};
use rumoca_compile::compile::FlatModel;

fn compile(body: &str) -> FlatModel {
    let source = format!(
        "function transform
           input Real a[:];
           output Real b[size(a,1)];
         algorithm
           {body}
         end transform;
         model Probe
           input Real v[3];
           Real x[3];
         equation
           x = transform(v);
         end Probe;"
    );
    flat(&source)
}

fn flat(source: &str) -> FlatModel {
    let mut session = Session::new(Default::default());
    session.add_document("Probe.mo", source).unwrap();
    session
        .compile_model_flat_strict_reachable_uncached_with_recovery_detailed("Probe")
        .unwrap()
}

#[test]
fn library_calls_retain_the_declared_inlining_request() {
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    for (annotation, hint) in [
        ("", "inline"),
        ("annotation(Inline=true);", "inline(always)"),
        ("annotation(LateInline=true);", "inline(always)"),
        ("annotation(Inline=false);", "inline(never)"),
        ("annotation(InlineAfterIndexReduction=true);", "inline"),
    ] {
        let model = compile(&format!("b := a; {annotation}"));
        let code = render_library_functions(&model, &[("transform", "copy")], &[], template)
            .expect("checked library function");
        let declaration = format!("#[{hint}]\npub(crate) fn array_copy(");
        assert!(code.contains(&declaration), "{annotation}\n{code}");
    }
}

#[test]
fn real_intrinsics_apply_to_the_entire_argument() {
    let model = flat(
        "function transform
           input Real x; input Real y; output Real n;
         algorithm n := ceil(abs(x-y)/2) + sqrt(if x < 0 then -x else x); end transform;
         model Probe input Real x; Real n = transform(x, 2); end Probe;",
    );
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let mut source = render_library_functions(&model, &[("transform", "sample")], &[], template)
        .expect("the generated receiver preserves each argument's grouping");
    source.push_str(
        r#"
fn main() {
    assert_eq!(array_sample(-4.0, 1.0), 5.0);
    assert_eq!(array_sample(9.0, 7.0), 4.0);
}
"#,
    );
    run_generated("real-intrinsics", &source);
}

#[test]
fn literal_lookup_tables_are_shared_only_until_a_write_is_possible() {
    let source = "function pair
       input Real x; output Real a[2]; output Real b;
       algorithm a := {x, x+1}; b := x; end pair;
      function transform
       input Real x; output Real y;
       protected Real v[2] = {1.0,2.0};
       algorithm
         y := v[integer(x)+1];
       end transform;
      model Probe input Real x; Real y = transform(x); end Probe;";
    let render = |stmt: &str| {
        let probe = source.replace("y := v", &format!("{stmt} y := v"));
        let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
        render_library_functions(&flat(&probe), &[("transform", "lookup")], &[], template).unwrap()
    };
    let lookup = render("");
    assert!(lookup.contains("&'static [f64; 2usize]"));
    for write in [
        "v[1] := x;",
        "if x > 0 then v := {x, x+1}; end if;",
        "(v,y) := pair(x);",
    ] {
        assert!(!render(write).contains("&'static"), "{write}");
    }
}

#[test]
fn scalar_results_follow_the_operations_in_reachable_helpers() {
    let model = flat(
        "function twice
           input Real x; output Real y;
         algorithm y := x+x; end twice;
         function truncateDown
           input Real x; output Real y;
         algorithm y := integer(x); end truncateDown;
         function transform
           input Real x; output Real y;
         algorithm y := twice(x); end transform;
         function checked
           input Real x; output Real y;
         algorithm y := twice(truncateDown(x)); end checked;
         model Probe input Real x; Real y = transform(x) + checked(x); end Probe;",
    );
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let mut source = render_library_functions(
        &model,
        &[("transform", "direct"), ("checked", "checked")],
        &[],
        template,
    )
    .unwrap();
    source.push_str(
        r#"
fn main() {
    let direct: fn(f64) -> f64 = array_direct;
    let checked: fn(f64) -> Option<f64> = array_checked;
    assert_eq!(direct(1.25), 2.5);
    assert!(direct(f64::NAN).is_nan());
    assert_eq!(checked(-1.25), Some(-4.0));
    assert_eq!(checked(f64::INFINITY), None);
}
"#,
    );
    run_generated("scalar", &source);
}

#[test]
fn generated_binary_scale_checks_the_integer_before_scaling() {
    let model = flat(
        "function transform
           input Real x;
           output Real y;
         algorithm
           y := 2.0^integer(x);
         end transform;
         model Probe input Real x; Real y = transform(x); end Probe;",
    );
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let mut source =
        render_library_functions(&model, &[("transform", "scale")], &[], template).unwrap();
    source.push_str(
        r#"
fn main() {
    for (x, y) in [
        (-9223372036854775808.0, 0.0),
        (-1074.25, 0.0),
        (-1074.0, f64::from_bits(1)),
        (-1023.0, f64::MIN_POSITIVE / 2.0),
        (-1022.0, f64::MIN_POSITIVE),
        (-0.25, 0.5),
        (0.75, 1.0),
        (1023.5, f64::from_bits(0x7fe0000000000000)),
        (1024.0, f64::INFINITY),
    ] {
        assert_eq!(array_scale(x), Some(y));
    }
    for invalid in [f64::NAN, f64::INFINITY, f64::NEG_INFINITY, 9223372036854775808.0] {
        assert_eq!(array_scale(invalid), None);
    }
}
"#,
    );
    run_generated("scale", &source);
}

fn run_generated(name: &str, source: &str) {
    let dir = std::env::temp_dir().join(format!("rumoca-{name}-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let path = dir.join("scale.rs");
    let binary = dir.join(format!("scale{}", std::env::consts::EXE_SUFFIX));
    std::fs::write(&path, source).unwrap();
    let compiled = std::process::Command::new("rustc")
        .args(["--edition", "2024"])
        .arg(path)
        .arg("-o")
        .arg(&binary)
        .status()
        .unwrap();
    assert!(compiled.success());
    let status = std::process::Command::new(binary).status().unwrap();
    std::fs::remove_dir_all(dir).unwrap();
    assert!(status.success());
}

#[test]
fn one_specialization_cannot_prove_two_independent_axes_equal() {
    // Both inputs happen to have length 3 at the call in Probe. The
    // standalone procedure must be sound over its own formal dimensions.
    let model = flat(
        "function innerProduct
           input Real a[:]; input Real b[size(a,1)]; output Real result;
         algorithm result := a[1]*b[1];
         end innerProduct;
         function transform
           input Real a[:]; input Real b[:]; output Real result;
         algorithm result := innerProduct(a,b);
         end transform;
         model Probe input Real a[3]; input Real b[3];
           Real result = transform(a,b);
         end Probe;",
    );
    refused(&model, "argument-extent");
}

#[test]
fn derived_extents_bind_to_their_formal_input_and_use_checked_integer_arithmetic() {
    let source = "function expand
        input Real a[:]; output Real y[2*(size(a,1)-1)+div(size(a,1),2)];
      algorithm y := fill(a[1],size(y,1)); end expand;
      function transform
        input Real a[:]; input Real b[:]; output Real z[2*(size(a,1)-1)+div(size(a,1),2)];
      algorithm z := expand(a); end transform;
      model Probe input Real a[3], b[3]; Real z[5] = transform(a,b); end Probe;";
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let model = flat(source);
    let code = render_library_functions(&model, &[("transform", "test")], &[], template).unwrap();
    for operation in ["checked_sub", "checked_mul", "checked_add", "checked_div"] {
        assert!(code.contains(operation), "missing {operation} in {code}");
    }
    refused(
        &flat(&source.replace("expand(a)", "expand(b)")),
        "result-shape",
    );
}

#[test]
fn half_open_ranges_require_a_proven_predecessor_of_the_lower_bound() {
    let model = flat(
        "function transform
           input Integer start; input Integer stop; output Integer result;
         algorithm
           result := 0;
           for i in max(start,1):stop loop result := i; end for;
           for i in stop:-1:max(1,start) loop result := i; end for;
           for i in start:stop loop result := i; end for;
           for i in stop:-1:min(1,start) loop result := i; end for;
         end transform;
         model Probe
           input Integer x; Integer result = transform(x,3);
         end Probe;",
    );
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let code = render_library_functions(&model, &[("transform", "test")], &[], template).unwrap();
    assert_eq!(code.matches("for offset in ").count(), 2, "{code}");
    assert_eq!(code.matches("..=").count(), 2, "{code}");
}

#[test]
fn render_only_index_helpers_used_by_the_procedures() {
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let render = |body| {
        render_library_functions(&compile(body), &[("transform", "test")], &[], template).unwrap()
    };
    let copied = render("b := a;");
    assert!(!copied.contains("fn element("));
    assert!(!copied.contains("fn column("));
    let indexed = render("b := a; b[1] := 1.0;");
    assert!(indexed.contains("fn element("));
    assert!(!indexed.contains("fn column("));
    let matrix = flat(
        "function transform
           input Real a[:,:]; output Real result;
         algorithm result := a[1,1]; end transform;
         model Probe input Real a[2,2]; Real result = transform(a); end Probe;",
    );
    let code = render_library_functions(&matrix, &[("transform", "test")], &[], template).unwrap();
    assert!(code.contains("fn element("));
    assert!(code.contains("fn column("));
}

#[test]
fn a_row_traversal_checks_both_indices_without_forming_a_slice_for_each_column() {
    let model = flat(
        "function transform
           input Real a[:,:]; input Integer row; output Real result;
         algorithm
           result := 0.0;
           for j in 1:size(a,2) loop
             result := result + a[row,j];
           end for;
         end transform;
         model Probe input Real a[2,3]; Real result = transform(a,2); end Probe;",
    );
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let code = render_library_functions(&model, &[("transform", "test")], &[], template).unwrap();
    assert!(code.contains("element(v1, d0)?"), "{code}");
    assert!(code.contains(", d1)? * d0"), "{code}");
    assert!(!code.contains("fn column("));
}

#[test]
fn a_non_contiguous_row_cannot_be_passed_as_a_whole_column() {
    let model = flat(
        "function first
           input Real a[:]; output Real result;
         algorithm result := a[1];
         end first;
         function transform
           input Real a[:,:]; output Real result;
         algorithm result := first(a[1,:]);
         end transform;
         model Probe input Real a[3,3]; Real result = transform(a); end Probe;",
    );
    refused(&model, "index-slice");
}

#[test]
fn a_fixed_window_requires_a_shared_origin_and_unit_stride() {
    let source = "function first
        input Real values[2]; output Real result;
      algorithm result := values[1]; end first;
      function transform
        input Real a[:]; input Integer i; input Integer j; output Real y;
      algorithm y := first(a[i+1:i+2]); end transform;
      model Probe input Real a[4]; Real y = transform(a,1,1); end Probe;";
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let code =
        render_library_functions(&flat(source), &[("transform", "test")], &[], template).unwrap();
    assert!(code.contains(".get("));
    refused(&flat(&source.replace("i+1:i+2", "i+1:j+2")), "window-width");
    refused(
        &flat(&source.replace("i+1:i+2", "i+1:2:i+3")),
        "window-stride",
    );
}

#[test]
fn a_window_can_inherit_a_formal_extent_only_from_the_same_origin() {
    let source = "function pair
        input Real a[:]; input Real b[size(a,1)]; output Real y;
      algorithm y := a[1] + b[1]; end pair;
      function transform
        input Real a[:]; input Real b[:]; input Integer i; input Integer j; output Real y;
      algorithm y := pair(a[i+1:i+size(b,1)],b); end transform;
      model Probe input Real a[4]; input Real b[2]; Real y = transform(a,b,1,1); end Probe;";
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    for range in ["i+1:i+size(b,1)", "i+1:size(b,1)+i", "1:size(b,1)"] {
        let model = flat(&source.replace("i+1:i+size(b,1)", range));
        let code =
            render_library_functions(&model, &[("transform", "test")], &[], template).unwrap();
        assert!(code.contains(".get("));
    }
    refused(&flat(&source.replace("i+size", "j+size")), "window-width");
    refused(&flat(&source.replace("i+1:", "i+2:")), "window-width");
    refused(
        &flat(&source.replace("i+size(b,1)", "size(a,1)")),
        "window-width",
    );
    refused(
        &flat(&source.replace("size(b,1)", "size(a,1)")),
        "argument-extent",
    );
}

fn refused(model: &FlatModel, fact: &str) {
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let error = render_library_functions(model, &[("transform", "test")], &[], template)
        .unwrap_err()
        .to_string();
    assert!(
        error.contains(&format!("library-function.{fact}")),
        "{error}"
    );
}

#[test]
fn transferred_input_has_no_readable_alias() {
    refused(&compile("b := a; b[1] := a[2];"), "unavailable-value");
}

#[test]
fn a_private_copy_preserves_the_input_and_requires_its_formal_shape() {
    let source = "function transform
        input Real a[:]; input Real sizes[:]; output Real result;
      protected Real work[size(a,1)];
      algorithm work := a; work[1] := 3; result := work[1] + a[1]; end transform;
      model Probe input Real x[3], y[3]; Real z = transform(x,y); end Probe;";
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let rendered =
        render_library_functions(&flat(source), &[("transform", "test")], &[], template).unwrap();
    assert!(rendered.contains(".copy_from_slice("));
    refused(
        &flat(&source.replace("size(a,1)", "size(sizes,1)")),
        "array-transfer",
    );
}

#[test]
fn scratch_storage_has_a_single_exported_owner() {
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let model = compile("b := a;");
    let render = |workspaces: &[(&str, &str)]| {
        render_library_functions(&model, &[("transform", "test")], workspaces, template)
    };
    assert!(
        render(&[("test", "Scratch")])
            .unwrap()
            .contains("pub(crate) struct Scratch")
    );
    assert!(render(&[("missing", "Scratch")]).is_err());
    assert!(render(&[("test", "bad-type")]).is_err());
    assert!(render(&[("test", "One"), ("test", "Two")]).is_err());
}

fn nested(body: &str) -> FlatModel {
    flat(&format!(
        "function step
           input Real a[:]; input Real b[size(a,1)]; input Real x;
           output Real v[size(a,1)]; output Real y;
         algorithm v := a; v[1] := b[1]; y := x;
         end step;
         function transform
           input Real a[:]; input Real b[size(a,1)]; input Real c[:];
           output Real v[size(a,1)]; output Real y;
         protected Real w[size(c,1)];
         algorithm {body}
         end transform;
         model Probe input Real a[3], b[3], c[3]; Real v[3], y;
         equation (v,y) = transform(a,b,c); end Probe;"
    ))
}

#[test]
fn nested_calls_prove_result_shapes_and_exclusive_writes() {
    let model = nested("v := a; (v,y) := step(v,b,v[1]);");
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    render_library_functions(&model, &[("transform", "test")], &[], template).unwrap();
    refused(&nested("v := a; (v,y) := step(v,v,b[1]);"), "call-alias");
    refused(&nested("(w,y) := step(a,b,c[1]); v := a;"), "result-shape");
    refused(&nested("(v,y) := step(v,b,c[1]);"), "unavailable-value");
    refused(
        &nested("(a,y) := step(a,b,c[1]); v := a;"),
        "read-only-target",
    );
}

#[test]
fn nested_calls_require_distinct_output_slots() {
    let model = flat(
        "function pair
           input Real x; output Real y; output Real z;
         algorithm y := x; z := 2*x; end pair;
         function transform input Real x; output Real y;
         algorithm (y,y) := pair(x); end transform;
         model Probe input Real x; Real y = transform(x); end Probe;",
    );
    refused(&model, "call-alias");
}

#[test]
fn ignored_by_value_results_do_not_need_destinations() {
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let model = nested("v := a; (v,) := step(v,b,c[1]); y := v[1];");
    render_library_functions(&model, &[("transform", "test")], &[], template).unwrap();
    let model = nested("v := a; (,y) := step(v,b,c[1]);");
    refused(&model, "skipped-buffer");
}

#[test]
fn zero_iterations_and_missing_branches_do_not_define_a_result() {
    refused(
        &compile("for k in 1:size(a,1) loop b := fill(1.0,size(a,1)); end for;"),
        "unassigned-output",
    );
    refused(
        &compile("if size(a,1) > 0 then b := fill(1.0,size(a,1)); end if;"),
        "unassigned-output",
    );
}

#[test]
fn unsupported_stride_and_wrong_shape_fail_before_printing() {
    refused(
        &compile("b := a; for k in 1:2:size(a,1) loop b[k] := 0.0; end for;"),
        "range-step",
    );
    let mut model = compile("b := a;");
    let function = model.functions.values_mut().next().unwrap();
    function.inputs[0].shape_expr.clear();
    refused(&model, "formal-rank");
}

#[test]
fn absent_identity_cannot_be_recovered_from_the_spelling() {
    let mut model = compile("b := a;");
    model.functions.values_mut().next().unwrap().inputs[0].def_id = None;
    refused(&model, "missing-declaration");
}

#[test]
fn a_recursive_call_is_rejected_before_emission() {
    let model = compile("b := transform(a);");
    refused(&model, "recursion");
    let mut session = Session::new(Default::default());
    session
        .add_document(
            "Recursive.mo",
            "function transform input Real x; output Real y;
       algorithm y := if x > 0 then transform(x - 1) else 1; end transform;
       model Probe input Real x; Real y = transform(x); end Probe;",
        )
        .unwrap();
    let model = session
        .compile_model_flat_strict_reachable_uncached_with_recovery_detailed("Probe")
        .unwrap();
    refused(&model, "recursion");
}
