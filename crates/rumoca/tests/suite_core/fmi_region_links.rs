//! A nested region of a generated function body belongs to the one operation
//! that holds it, so its C body has exactly one call site. Solve IR's print
//! plan records that each such region is placed inline at its call; the C
//! target renders that choice and does not make it. The check reads the
//! rendered C and needs no C toolchain or FMI importer.

use rumoca::Compiler;

const SOURCE: &str = r#"
model RegionLinks
  function lowest
    input Real v[5];
    input Real s;
    output Real y;
  algorithm
    y := 1e60;
    for i in 1:5 loop
      if s*v[i] < y then
        y := s*v[i];
      end if;
    end for;
  end lowest;
  function elems
    input Real v[3];
    input Real s;
    output Real y[3];
  algorithm
    y := zeros(3);
    for i in 1:3 loop
      if v[i] > s then
        y[i] := v[i];
      else
        y[i] := s;
      end if;
    end for;
  end elems;
  function guarded
    input Real s;
    output Real y;
  algorithm
    if s > 0 then
      assert(s < 100, "s is too large: " + String(s));
      y := sqrt(s);
    else
      y := 0;
    end if;
  end guarded;
  parameter Real v[5] = {3, 1, 4, 1, 5};
  Real x(start = 1, fixed = true);
  Real a = lowest(v, x);
  Real b[3] = elems({3, 1, 4}, x);
  Real d = guarded(x - 0.5);
equation
  der(x) = -x;
end RegionLinks;
"#;

fn rendered_functions() -> String {
    let compiled = Compiler::new()
        .model("RegionLinks")
        .compile_str(SOURCE, "fmi_region_links.mo")
        .unwrap_or_else(|error| panic!("RegionLinks compiles: {error:?}"));
    let files = rumoca::render_target_files(&compiled, "RegionLinks", "fmi3", None)
        .unwrap_or_else(|error| panic!("render fmi3: {error:#}"));
    files
        .iter()
        .find(|file| file.path.ends_with("rmc_functions.c"))
        .expect("fmi3 renders its function sources")
        .content
        .clone()
}

/// The definition lines of the nested-region functions.
fn region_definitions(functions: &str) -> Vec<&str> {
    functions
        .lines()
        .filter(|line| line.starts_with("static ") && line.ends_with(" {"))
        .filter(|line| {
            line.split('(')
                .next()
                .is_some_and(|head| head.contains("_region_"))
        })
        .collect()
}

#[test]
fn every_nested_region_is_rendered_inline_at_its_one_call_site() {
    let functions = rendered_functions();
    let regions = region_definitions(&functions);
    for kind in ["_fold(", "_map(", "_true(", "_false(", "_message("] {
        assert!(
            regions.iter().any(|line| line.contains(kind)),
            "the probe renders a `{kind}` region:\n{functions}"
        );
    }
    let outlined: Vec<_> = regions
        .iter()
        .filter(|line| !line.starts_with("static RMC_ALWAYS_INLINE int "))
        .collect();
    assert!(
        outlined.is_empty(),
        "regions kept out of line: {outlined:#?}"
    );
}
