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
