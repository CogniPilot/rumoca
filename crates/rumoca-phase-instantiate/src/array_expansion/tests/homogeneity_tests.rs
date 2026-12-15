//! Coverage for the homogeneity gate that decides whether an array component
//! keeps a compact family (SPEC_0032 §1).
//!
//! The gate is the only thing standing between a genuinely per-element array and
//! a wrong model, so each input it must refuse is exercised here, together with
//! the modifier shape classes that feed it.
//!
//! The gate's verdict itself is deliberately not observable: SPEC_0032 §1
//! requires compaction to produce the same overlay as element-by-element
//! expansion, so nothing in Instance IR distinguishes the two paths. What the
//! gate protects — that a genuinely per-element array is not collapsed onto its
//! template — is exactly what `assert_overlays_equivalent` checks, so each case
//! below pins the per-element content plus that differential.
//!
//! That covers safety but not liveness: the differential stays trivially true
//! if the gate silently stops compacting anything at all, so nothing here would
//! notice the optimization regressing to element-by-element expansion. Closing
//! that needs an out-of-band compaction counter, which SPEC_0032 §1 permits and
//! records as a follow-up; it must not come back as IR state.

use super::homogeneous_family_tests::{assert_overlays_equivalent, instantiate};

#[test]
fn nested_class_modification_keeps_scalar_expansion() {
    // Reaches `HomogeneityVerdict::Scalar("per-element modifier")`: a
    // non-`each` nested class modification with an array value is classified
    // `Array` (rewritten per element), so the gate refuses the family.
    //
    // Without `each` the nested value gives one value per element (MLS
    // §7.2.5), so element `k` really does get `R = k` and the refusal is
    // necessary. A scalar value there is refused as EI038.
    const SOURCE: &str = r"
        model Inner
            parameter Real R = 1.0;
        end Inner;
        model Cell
            Inner sub;
        end Cell;
        model Stack
            Cell c[3](sub(R = {1.0, 2.0, 3.0}));
        end Stack;
    ";
    let compact = instantiate(SOURCE, "Stack", true);
    assert_overlays_equivalent(&compact, &instantiate(SOURCE, "Stack", false));
    for index in 1..=3 {
        let path = format!("c[{index}].sub.R");
        let data = compact
            .components
            .values()
            .find(|data| data.qualified_name.to_flat_string() == path)
            .unwrap_or_else(|| panic!("missing {path}"));
        let expected = format!("{index}.0");
        assert!(
            format!("{:?}", data.binding).contains(&expected),
            "expected {path} to bind {expected}: {:?}",
            data.binding
        );
    }
}

#[test]
fn component_reference_modifier_to_an_array_keeps_scalar_expansion() {
    // Reaches `HomogeneityVerdict::Scalar("per-element modifier")`.
    // `pre_resolve_array_modifications` deliberately leaves component
    // references symbolic, so this modifier is not pre-resolved; its `Array`
    // class comes from the per-element rewrite: element `k` really does get
    // `R = Rs[k]`.
    const SOURCE: &str = r"
        model Cell
            parameter Real R = 1.0;
        end Cell;
        model Stack
            parameter Real Rs[3] = {1.0, 2.0, 3.0};
            Cell c[3](R = Rs);
        end Stack;
    ";
    let compact = instantiate(SOURCE, "Stack", true);
    assert_overlays_equivalent(&compact, &instantiate(SOURCE, "Stack", false));
    for index in 1..=3 {
        let path = format!("c[{index}].R");
        let data = compact
            .components
            .values()
            .find(|data| data.qualified_name.to_flat_string() == path)
            .unwrap_or_else(|| panic!("missing {path}"));
        let rendered = format!("{:?}", data.binding);
        assert!(
            rendered.contains(&format!("Rs[{index}]")),
            "expected {path} to be bound to Rs[{index}], got {rendered}"
        );
    }
}

#[test]
fn each_scalar_component_reference_modifier_stays_compact() {
    // `each R = Rref` gives every element the same scalar (MLS §7.2.5), so every
    // element is identical and the family survives. Without `each` the same
    // scalar reference is refused as EI038.
    const SOURCE: &str = r"
        model Cell
            parameter Real R = 1.0;
        end Cell;
        model Stack
            parameter Real Rref = 7.0;
            Cell c[3](each R = Rref);
        end Stack;
    ";
    let compact = instantiate(SOURCE, "Stack", true);
    assert_overlays_equivalent(&compact, &instantiate(SOURCE, "Stack", false));
    for index in 1..=3 {
        let path = format!("c[{index}].R");
        let data = compact
            .components
            .values()
            .find(|data| data.qualified_name.to_flat_string() == path)
            .unwrap_or_else(|| panic!("missing {path}"));
        assert!(
            format!("{:?}", data.binding).contains("Rref"),
            "expected {path} to bind Rref"
        );
    }
}

#[test]
fn enclosing_scope_modification_compacts_exactly_as_scalar_expansion_does() {
    // Every per-element rewrite lives in `prepare_element_declaration`, and its
    // only inputs are the array component's own `start`, the resolved
    // `original_binding` (which *does* consult `ctx.mod_env()`), and
    // `comp.modifications` — the three things the gate inspects.
    //
    // A class modification arriving from an enclosing scope, as here, reaches
    // none of them: rumoca does not currently distribute `s(c(R = {...}))` over
    // the elements of `c` in either path. So the gate compacting this array is
    // not a divergence — the compact and scalar overlays agree, wrong
    // distribution and all. Pinning that keeps the "gate == negation of the
    // per-element rewrites" claim honest: if element distribution ever learns
    // this case, this test fails and the gate must learn it too.
    const SOURCE: &str = r"
        model Cell
            parameter Real R = 1.0;
        end Cell;
        model Stack
            Cell c[3];
        end Stack;
        model Top
            Stack s(c(R = {1.0, 2.0, 3.0}));
        end Top;
    ";
    let compact = instantiate(SOURCE, "Top", true);
    let scalar = instantiate(SOURCE, "Top", false);
    assert_overlays_equivalent(&compact, &scalar);
    for index in 1..=3 {
        let path = format!("s.c[{index}].R");
        let rendered = |overlay: &rumoca_ir_ast::InstanceOverlay| {
            let data = overlay
                .components
                .values()
                .find(|data| data.qualified_name.to_flat_string() == path)
                .unwrap_or_else(|| panic!("missing {path}"));
            format!("{:?}", data.binding)
        };
        assert_eq!(rendered(&compact), rendered(&scalar), "{path} differs");
    }
}

#[test]
fn an_overloaded_product_can_return_an_array_from_two_vectors() {
    // Flatten resolves the overload. Instantiation must not impose the
    // scalar result of a numeric dot product on these record vectors.
    const SOURCE: &str = r"
        package AliasProductReview
          operator record CellValue
            Real x;
            encapsulated operator function '*'
              import AliasProductReview.CellValue;
              input CellValue a[3];
              input CellValue b[3];
              output Real y[3];
            algorithm
              for i in 1:3 loop
                y[i] := a[i].x * b[i].x;
              end for;
            end '*';
          end CellValue;
          model Cell
            Real k;
          end Cell;
          model Overloaded
            CellValue a[3] = {CellValue(time + 1), CellValue(2), CellValue(3)};
            CellValue b[3] = {CellValue(2), CellValue(3), CellValue(4)};
            Cell c[3](k = a * b);
          end Overloaded;
        end AliasProductReview;
    ";
    let model = "AliasProductReview.Overloaded";
    let compact = instantiate(SOURCE, model, true);
    let scalar = instantiate(SOURCE, model, false);
    assert_overlays_equivalent(&compact, &scalar);
    assert_product_selectors(&compact);
    assert_product_selectors(&scalar);
}

fn assert_product_selectors(overlay: &rumoca_ir_ast::InstanceOverlay) {
    for index in 1..=3 {
        let path = format!("c[{index}].k");
        let binding = overlay
            .components
            .values()
            .find(|data| data.qualified_name.to_flat_string() == path)
            .and_then(|data| data.binding.as_ref());
        let Some(rumoca_ir_ast::Expression::ArrayIndex {
            base, subscripts, ..
        }) = binding
        else {
            panic!("expected a projected product at {path}, got {binding:?}");
        };
        assert!(matches!(
            base.as_ref(),
            rumoca_ir_ast::Expression::Binary {
                op: rumoca_core::OpBinary::Mul,
                ..
            }
        ));
        let [
            rumoca_ir_ast::Subscript::Expression(rumoca_ir_ast::Expression::Terminal {
                terminal_type: rumoca_ir_ast::TerminalType::UnsignedInteger,
                token,
                ..
            }),
        ] = subscripts.as_slice()
        else {
            panic!("expected one integer selector at {path}, got {subscripts:?}");
        };
        assert_eq!(token.text.as_ref(), index.to_string(), "{path}");
    }
}

#[test]
fn numeric_array_producers_keep_the_selector_on_the_product() {
    for expr in [
        "identity(3) * v",
        "[1,0,0;0,2,0;0,0,3] * v",
        "v * transpose(m)",
        "diagonal(v) * v",
        "v * outerProduct(v,v)",
        "skew(v) * v",
        "symmetric(m) * v",
        "cat(1,m[1:1,:],m[2:3,:]) * v",
        "zeros(3,3) * v",
        "v * ones(3,3)",
        "fill(1.0,3,3) * v",
        "m * {time+i for i in 1:3}",
        "m * array(time+i for i in 1:3)",
        "transpose(array(v)) * {time}",
        "m * v[1:3]",
        "m * sin(v)",
        "m * twice(v)",
        "m * linspace(1,3,3)",
        "m * (1:3)",
        "(if time > 1 then m else identity(3)) * v",
        "(m + m) * v",
        "m * (m * v)",
        "m * cross(v,v)",
        "m * {v[1], v[2], v[3]}",
        "{{1,0,0},{0,2,0},{0,0,3}} * v",
        "2 * bank.cells.R",
        "2 * bank.cells[1:3].R",
        "2 * banks.cells[1].R",
    ] {
        let source = format!(
            r"
            function twice
                input Real x;
                output Real y;
            algorithm
                y := 2*x;
            end twice;
            model Cell
                Real k;
            end Cell;
            type Ohm = Real;
            record Resistance
                Ohm R;
            end Resistance;
            record BankBase
                parameter Real scale = 1;
            end BankBase;
            record BankIcon
            end BankIcon;
            record Bank
                extends BankBase;
                extends BankIcon;
                parameter Resistance cells[3] =
                    {{Resistance(scale), Resistance(2 * scale), Resistance(3 * scale)}};
            end Bank;
            record BankArray = Bank[3];
            model Top
                parameter Bank bank;
                parameter BankArray banks;
                parameter Real m[3,3] = [1,0,0;0,2,0;0,0,3];
                Real v[3] = {{time+1, time+2, time+3}};
                Cell c[3](k = {expr});
            end Top;
        "
        );
        for compact in [true, false] {
            assert_product_selectors(&instantiate(&source, "Top", compact));
        }
    }
}
