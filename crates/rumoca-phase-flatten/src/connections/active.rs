//! The scalar view shared by virtual graphs and connection sets (MLS §4.8,
//! §5.4, §9.4). Families stay compact in the overlay. Only a redirected
//! endpoint needs a copy of an ordinary connection.
use std::{borrow::Cow, ops::Range};

use rumoca_core::ComponentPath;
use rumoca_ir_ast as ast;

use super::{FlattenError, connection_involves_disabled};

type Connection<'a> = Cow<'a, ast::InstanceConnection>;
type Redirects = ast::AstIndexMap<ComponentPath, ComponentPath>;

pub(crate) fn active_connections(
    overlay: &ast::InstanceOverlay,
) -> impl Iterator<Item = Result<Connection<'_>, FlattenError>> {
    overlay
        .classes
        .values()
        .filter(|class| {
            !crate::is_in_disabled_component(&class.qualified_name, &overlay.disabled_components)
        })
        .flat_map(|class| rumoca_eval_ast::connection::scalar_connection_view(&class.connections))
        .filter_map(|member| match member {
            Err(error) => Some(Err(crate::structured_connection_error(error))),
            Ok(conn) if connection_involves_disabled(&conn, &overlay.disabled_components) => None,
            Ok(conn) => Some(Ok(redirect(conn, overlay))),
        })
}

// A matching inner has the same identifier in an enclosing scope. Removing
// only the intervening scopes preserves both ancestor and member subscripts.
fn scopes_to_remove(
    name: &ast::QualifiedName,
    redirects: &Redirects,
    bridge_scope: Option<&str>,
) -> Option<Range<usize>> {
    if redirects.is_empty() {
        return None;
    }
    let mut path = name.to_component_path();
    while let Some(parent) = path.parent() {
        if let Some(inner) = redirects.get(&path)
            && bridge_scope.is_none_or(|scope| parent.as_str() == scope)
            && !inner.is_root()
            && inner.len() < path.len()
        {
            return Some(inner.len() - 1..path.len() - 1);
        }
        path = parent;
    }
    None
}

fn redirect<'a>(mut conn: Connection<'a>, overlay: &ast::InstanceOverlay) -> Connection<'a> {
    // An inner outer is an outer in its own scope and an inner for children.
    for (redirects, bridge) in [
        (&overlay.outer_prefix_to_inner, false),
        (&overlay.inner_outer_to_parent_inner, true),
    ] {
        let scope = bridge.then_some(conn.scope.as_str());
        let a = scopes_to_remove(&conn.a, redirects, scope);
        let b = scopes_to_remove(&conn.b, redirects, scope);
        if a.is_none() && b.is_none() {
            continue;
        }
        let edge = conn.to_mut();
        if let Some(range) = a {
            edge.a.parts.drain(range);
        }
        if let Some(range) = b {
            edge.b.parts.drain(range);
        }
        edge.scope.clear();
        break;
    }
    conn
}

#[cfg(test)]
mod tests {
    use super::*;

    fn conn(a: &str, b: &str, scope: &str) -> ast::InstanceConnection {
        ast::InstanceConnection {
            a: ast::QualifiedName::from_dotted(a),
            b: ast::QualifiedName::from_dotted(b),
            connector_type: None,
            span: rumoca_core::Span::DUMMY,
            scope: scope.to_string(),
            family: None,
        }
    }

    #[test]
    fn redirects_only_intervening_scopes_keeping_subscripts_and_lexical_owner() {
        let mut overlay = ast::InstanceOverlay::default();
        let mut edge = conn(
            "plant.link.world.port.R",
            "plant.link.b.R",
            "plant[2].link[3]",
        );
        edge.a.parts[0].1.push(2);
        edge.a.parts[1].1.push(3);
        edge.a.parts[3].1.extend([4, 1]);
        edge.b.parts[0].1.push(2);
        edge.b.parts[1].1.push(3);
        overlay.outer_prefix_to_inner.insert(
            ComponentPath::from_flat_path("plant[2].link[3].world"),
            ComponentPath::from_flat_path("plant[2].world"),
        );

        let resolved = redirect(Cow::Borrowed(&edge), &overlay);
        assert_eq!(resolved.a.to_flat_string(), "plant[2].world.port[4,1].R");
        assert_eq!(resolved.a.parts[2].1, [4, 1]);
        assert_eq!(resolved.b, edge.b);
        assert!(resolved.scope.is_empty());
        assert_eq!(edge.a.parts.len(), 5);
    }

    #[test]
    fn disabled_scopes_and_endpoints_are_excluded_before_dispatch() {
        let mut overlay = ast::InstanceOverlay::default();
        overlay
            .disabled_components
            .insert(ComponentPath::from_flat_path("off"));
        for (id, prefix) in [(1, "on"), (2, "off")] {
            overlay.classes.insert(
                rumoca_core::InstanceId::new(id),
                ast::ClassInstanceData {
                    qualified_name: ast::QualifiedName::from_ident(prefix),
                    connections: vec![
                        conn("world.port", "off.a", prefix),
                        conn("world.port", "on.a", prefix),
                    ],
                    ..Default::default()
                },
            );
        }
        let edges = active_connections(&overlay)
            .collect::<Result<Vec<_>, _>>()
            .unwrap();
        assert_eq!(edges.len(), 1);
        assert_eq!(edges[0].scope, "on");
        assert!(matches!(edges[0], Cow::Borrowed(_)));
    }

    fn overlay_with_inner_outer_bridge() -> ast::InstanceOverlay {
        let mut overlay = ast::InstanceOverlay::default();
        overlay.inner_outer_to_parent_inner.insert(
            rumoca_core::ComponentPath::from_flat_path("tankController.makeProduct.stateGraphRoot"),
            rumoca_core::ComponentPath::from_flat_path("stateGraphRoot"),
        );
        overlay
    }

    #[test]
    fn inner_outer_bridge_redirects_same_scope_connection_to_parent_inner() {
        let overlay = overlay_with_inner_outer_bridge();
        let input = conn(
            "tankController.makeProduct.outerState.subgraphStatePort",
            "tankController.makeProduct.stateGraphRoot.subgraphStatePort",
            "tankController.makeProduct",
        );

        let redirected = redirect(Cow::Borrowed(&input), &overlay);

        assert_eq!(
            redirected.a.to_flat_string(),
            "tankController.makeProduct.outerState.subgraphStatePort"
        );
        assert_eq!(
            redirected.b.to_flat_string(),
            "stateGraphRoot.subgraphStatePort"
        );
        assert_eq!(redirected.scope, "");
    }

    #[test]
    fn inner_outer_bridge_keeps_child_scope_connection_on_local_inner() {
        let overlay = overlay_with_inner_outer_bridge();
        let input = conn(
            "tankController.makeProduct.fillTank1.outerStatePort.subgraphStatePort",
            "tankController.makeProduct.stateGraphRoot.subgraphStatePort",
            "tankController.makeProduct.fillTank1",
        );

        let redirected = redirect(Cow::Borrowed(&input), &overlay);

        assert_eq!(
            redirected.a.to_flat_string(),
            "tankController.makeProduct.fillTank1.outerStatePort.subgraphStatePort"
        );
        assert_eq!(
            redirected.b.to_flat_string(),
            "tankController.makeProduct.stateGraphRoot.subgraphStatePort"
        );
        assert_eq!(redirected.scope, "tankController.makeProduct.fillTank1");
    }
}
