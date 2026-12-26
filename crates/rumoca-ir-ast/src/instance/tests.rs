use super::*;
use crate::{ComponentRefPart, ComponentReference, Location, Token};

#[test]
fn test_from_dotted_simple() {
    let qn = QualifiedName::from_dotted("x.start");
    assert_eq!(qn.parts.len(), 2);
    assert_eq!(qn.parts[0].0, "x");
    assert_eq!(qn.parts[1].0, "start");
    assert_eq!(qn.to_flat_string(), "x.start");
}

#[test]
fn test_from_dotted_single() {
    let qn = QualifiedName::from_dotted("x");
    assert_eq!(qn.parts.len(), 1);
    assert_eq!(qn.parts[0].0, "x");
}

#[test]
fn test_from_dotted_empty() {
    let qn = QualifiedName::from_dotted("");
    assert!(qn.is_empty());
}

#[test]
fn test_from_dotted_trailing_dot() {
    // Trailing dots should be filtered out
    let qn = QualifiedName::from_dotted("x.y.");
    assert_eq!(qn.parts.len(), 2);
    assert_eq!(qn.to_flat_string(), "x.y");
}

#[test]
fn test_from_dotted_leading_dot() {
    // Leading dots should be filtered out
    let qn = QualifiedName::from_dotted(".x.y");
    assert_eq!(qn.parts.len(), 2);
    assert_eq!(qn.to_flat_string(), "x.y");
}

#[test]
fn test_from_dotted_consecutive_dots() {
    // Consecutive dots should be filtered out
    let qn = QualifiedName::from_dotted("x..y");
    assert_eq!(qn.parts.len(), 2);
    assert_eq!(qn.to_flat_string(), "x.y");
}

#[test]
fn test_starts_with_match() {
    let qn = QualifiedName::from_dotted("l2.x.start");
    assert!(qn.starts_with("l2"));
}

#[test]
fn test_starts_with_no_match() {
    let qn = QualifiedName::from_dotted("l2.x.start");
    assert!(!qn.starts_with("l1"));
    assert!(!qn.starts_with("x"));
}

#[test]
fn test_starts_with_empty() {
    let qn = QualifiedName::new();
    assert!(!qn.starts_with("anything"));
}

#[test]
fn test_strip_prefix_success() {
    let qn = QualifiedName::from_dotted("l2.x.start");
    let stripped = qn.strip_prefix("l2").unwrap();
    assert_eq!(stripped.to_flat_string(), "x.start");
}

#[test]
fn test_strip_prefix_no_match() {
    let qn = QualifiedName::from_dotted("l2.x.start");
    assert!(qn.strip_prefix("l1").is_none());
}

#[test]
fn test_strip_prefix_single_part() {
    // Cannot strip if only one part remains
    let qn = QualifiedName::from_dotted("x");
    assert!(qn.strip_prefix("x").is_none());
}

#[test]
fn test_strip_prefix_preserves_subscripts() {
    // Ensure subscripts on remaining parts are preserved
    let mut qn = QualifiedName::new();
    qn.push("comp".to_string(), vec![]);
    qn.push("array".to_string(), vec![1, 2]);
    qn.push("x".to_string(), vec![]);

    let stripped = qn.strip_prefix("comp").unwrap();
    assert_eq!(stripped.parts.len(), 2);
    assert_eq!(stripped.parts[0].0, "array");
    assert_eq!(stripped.parts[0].1, vec![1, 2]);
    assert_eq!(stripped.to_flat_string(), "array[1,2].x");
}

#[test]
fn test_to_component_path_preserves_structured_subscripts() {
    let mut qn = QualifiedName::new();
    qn.push("sys".to_string(), vec![]);
    qn.push("arr".to_string(), vec![1, 2]);
    qn.push("state".to_string(), vec![]);

    let path = qn.to_component_path();
    assert_eq!(
        path.parts(),
        &[
            "sys".to_string(),
            "arr[1,2]".to_string(),
            "state".to_string(),
        ]
    );
    assert_eq!(path.to_flat_string(), "sys.arr[1,2].state");
}

#[test]
fn test_starts_with_component_path_matches_structured_subscripts() {
    let mut qn = QualifiedName::new();
    qn.push("sys".to_string(), vec![]);
    qn.push("arr".to_string(), vec![1, 2]);
    qn.push("state".to_string(), vec![]);

    let prefix = ComponentPath::from_flat_path("sys.arr[1,2]");

    assert!(qn.starts_with_component_path(&prefix));
}

#[test]
fn test_starts_with_component_path_rejects_subscript_mismatch() {
    let mut qn = QualifiedName::new();
    qn.push("sys".to_string(), vec![]);
    qn.push("arr".to_string(), vec![1, 2]);
    qn.push("state".to_string(), vec![]);

    let prefix = ComponentPath::from_flat_path("sys.arr[1,3]");

    assert!(!qn.starts_with_component_path(&prefix));
}

#[test]
fn test_subscripted_part_match_uses_canonical_integer_text() {
    assert!(subscripted_part_matches_rendered("arr", &[0], "arr[0]"));
    assert!(subscripted_part_matches_rendered("arr", &[-2], "arr[-2]"));
    assert!(!subscripted_part_matches_rendered("arr", &[1], "arr[01]"));
    assert!(!subscripted_part_matches_rendered("arr", &[0], "arr[-0]"));
}

#[test]
fn test_first_name() {
    let qn = QualifiedName::from_dotted("a.b.c");
    assert_eq!(qn.first_name(), Some("a"));

    let empty = QualifiedName::new();
    assert_eq!(empty.first_name(), None);
}

#[test]
fn test_child() {
    let qn = QualifiedName::from_ident("x");
    let child = qn.child("start");
    assert_eq!(child.to_flat_string(), "x.start");
}

#[test]
fn test_parent_join_use_structured_parts() {
    let qn = QualifiedName::from_dotted("system.medium.nXi");
    assert_eq!(qn.parent().unwrap().to_flat_string(), "system.medium");
    assert_eq!(
        QualifiedName::from_dotted("system").join(&QualifiedName::from_dotted("medium.nXi")),
        qn
    );
}

#[test]
fn test_display_with_subscripts() {
    let mut qn = QualifiedName::new();
    qn.push("matrix".to_string(), vec![1, 2]);
    qn.push("element".to_string(), vec![]);
    assert_eq!(format!("{}", qn), "matrix[1,2].element");
}

/// Helper to create a distinguishable expression for testing.
/// Uses ComponentReference with a marker name to identify values.
fn test_expr(marker: &str) -> Expression {
    Expression::ComponentReference(ComponentReference {
        local: false,
        span: rumoca_core::Span::DUMMY,
        qualified_display_name: None,
        parts: vec![ComponentRefPart {
            ident: Token {
                text: std::sync::Arc::from(marker),
                location: Location::default(),
                token_number: 0,
                token_type: 0,
            },
            subs: None,
            def_id: None,
        }],
    })
}

/// Check if an expression matches our test marker.
fn is_test_expr(expr: &Expression, marker: &str) -> bool {
    match expr {
        Expression::ComponentReference(cr) => {
            cr.parts.first().map(|p| &*p.ident.text) == Some(marker)
        }
        _ => false,
    }
}

#[test]
fn test_mod_env_add_and_get() {
    let mut env = ModificationEnvironment::new();
    let path = QualifiedName::from_dotted("x.start");
    let value = ModificationValue::simple(test_expr("value_1"), 1);

    env.add(path.clone(), value);

    let retrieved = env.get(&path);
    assert!(retrieved.is_some());
    assert!(is_test_expr(&retrieved.unwrap().value, "value_1"));
}

#[test]
fn test_mod_env_outer_precedence() {
    // MLS §7.2.4: Outer modifications take precedence
    let mut env = ModificationEnvironment::new();
    let path = QualifiedName::from_dotted("x.start");

    // First add (simulating outer modification)
    let outer_value = ModificationValue::simple(test_expr("outer_10"), 1);
    env.add(path.clone(), outer_value);

    // Second add (simulating inner modification) - should NOT overwrite
    let inner_value = ModificationValue::simple(test_expr("inner_5"), 1);
    env.add(path.clone(), inner_value);

    // Should still have the outer value
    let retrieved = env.get(&path).unwrap();
    assert!(is_test_expr(&retrieved.value, "outer_10"));
}

#[test]
fn test_mod_env_get_attr() {
    let mut env = ModificationEnvironment::new();

    // Add x.start modification
    let path = QualifiedName::from_ident("x").child("start");
    let value = ModificationValue::simple(test_expr("start_42"), 1);
    env.add(path, value);

    // Look up via get_attr
    let start = env.get_attr("x", "start");
    assert!(start.is_some());
    assert!(is_test_expr(start.unwrap(), "start_42"));

    // Non-existent attribute
    assert!(env.get_attr("x", "min").is_none());
    assert!(env.get_attr("y", "start").is_none());
}

#[test]
fn test_mod_env_remove_with_prefix() {
    let mut env = ModificationEnvironment::new();

    // Add modifications for different components
    env.add(
        QualifiedName::from_dotted("comp1.x.start"),
        ModificationValue::simple(test_expr("c1_x"), 1),
    );
    env.add(
        QualifiedName::from_dotted("comp1.y.start"),
        ModificationValue::simple(test_expr("c1_y"), 1),
    );
    env.add(
        QualifiedName::from_dotted("comp2.x.start"),
        ModificationValue::simple(test_expr("c2_x"), 1),
    );

    assert_eq!(env.active.len(), 3);

    env.remove_with_prefix("comp1");

    assert_eq!(env.active.len(), 1);
    assert!(
        env.get(&QualifiedName::from_dotted("comp2.x.start"))
            .is_some()
    );
    assert!(
        env.get(&QualifiedName::from_dotted("comp1.x.start"))
            .is_none()
    );
}

#[test]
fn test_modification_value_simple() {
    let value = ModificationValue::simple(
        Expression::Empty {
            span: rumoca_core::Span::DUMMY,
        },
        1,
    );
    assert!(!value.each);
    assert!(!value.final_);
    assert!(matches!(value.value, Expression::Empty { .. }));
}

#[test]
fn test_instance_overlay_component_lookup_by_instance_id() {
    let mut overlay = InstanceOverlay::new();
    let id_a = overlay.alloc_id();
    let id_b = overlay.alloc_id();

    overlay.add_component(InstanceData {
        instance_id: id_a,
        qualified_name: QualifiedName::from_dotted("a"),
        ..Default::default()
    });
    overlay.add_component(InstanceData {
        instance_id: id_b,
        qualified_name: QualifiedName::from_dotted("b"),
        ..Default::default()
    });

    let component_a = overlay
        .get_component(id_a)
        .expect("component for id_a should exist");
    let component_b = overlay
        .get_component(id_b)
        .expect("component for id_b should exist");

    assert_eq!(component_a.qualified_name.to_flat_string(), "a");
    assert_eq!(component_b.qualified_name.to_flat_string(), "b");
}

#[test]
fn allocated_occurrence_identities_are_one_based_and_never_unset() {
    let mut overlay = InstanceOverlay::new();

    let first = overlay.alloc_id();
    let second = overlay.alloc_id();

    assert!(
        !first.is_unset(),
        "the reserved identity is not allocatable"
    );
    assert!(!second.is_unset());
    assert_eq!(first, InstanceId::new(1));
    assert_eq!(second, InstanceId::new(2));
    assert_eq!(overlay.allocated_instance_count(), 2);
}
