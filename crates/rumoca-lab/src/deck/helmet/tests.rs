use super::*;

#[test]
fn contact_rules_follow_team_lock_and_inventory_in_both_views() {
    let mut observer = Observer {
        seat: 1,
        team: 1,
        target: Some(0),
        lock: 0.99,
        missiles: 1,
        armed: true,
        cockpit: true,
    };
    assert!(!observer.contact(1, 1, 100, 0.).marker);
    assert!(!observer.contact(0, 2, 0, 123.).marker);
    assert!(!observer.contact(0, 2, 100, f64::NAN).marker);
    let target = observer.contact(0, 2, 100, 123.);
    assert!(target.marker && !target.label);
    assert_eq!(target.symbol, Symbol::Tracking);
    observer.lock = 1.;
    assert_eq!(observer.contact(0, 2, 100, 123.).symbol, Symbol::Locked);
    assert_eq!(observer.contact(0, 1, 100, 123.).symbol, Symbol::Friendly);
    assert_eq!(observer.contact(2, 2, 100, 123.).symbol, Symbol::Other);
    observer.missiles = 0;
    assert_eq!(observer.contact(0, 2, 100, 123.).symbol, Symbol::Tracking);
    observer.cockpit = false;
    let target = observer.contact(0, 2, 100, 123.);
    let other = observer.contact(2, 2, 100, 123.);
    assert!(target.label && target.marker && other.label && !other.marker);
    assert!(target.lift > other.lift);
    observer.armed = false;
    let unarmed = observer.contact(0, 2, 100, 123.);
    assert!(unarmed.label && !unarmed.marker);
    assert_eq!(unarmed.lift, other.lift);
}

fn view() -> View {
    View {
        size: [1280., 720.],
        dock: Some([512., 620.]),
        heading_deg: 355.,
        look_deg: 0.,
        flight: Some([132., 2385.]),
    }
}

fn contact(symbol: Symbol) -> Contact {
    Contact {
        clip: [0.5, 0.25, 1.],
        symbol,
        distance_m: 2250.,
    }
}

#[test]
fn flight_data_fades_in_off_axis_and_clears_when_unavailable() {
    let mut overlay = Overlay::default();
    let mut view = view();
    overlay.update(view, &[]);
    assert!(overlay.strokes.is_empty());
    view.look_deg = (VISOR.fadeStart + VISOR.fadeEnd) / 2.;
    overlay.update(view, &[]);
    assert!(!overlay.strokes.is_empty());
    assert!(overlay.strokes.iter().all(|s| s.opacity == 0.5));
    for s in &overlay.strokes {
        assert!((s.edge_width - s.width - HEAD.outlineWidth).abs() < 1e-5);
        assert_eq!(s.edge_opacity, 0.5 * HEAD.outlineOpacity);
    }
    view.look_deg = 80.;
    overlay.update(view, &[]);
    assert!(overlay.strokes.iter().all(|s| s.opacity == 1.));
    view.flight = None;
    overlay.update(view, &[]);
    assert!(overlay.strokes.is_empty());
}

#[test]
fn selected_symbol_stays_registered_and_changes_color_and_shape() {
    let mut overlay = Overlay::default();
    overlay.update(view(), &[contact(Symbol::Tracking)]);
    let n = overlay.strokes.len();
    assert_eq!(overlay.markers[0].center, [960., 270.]);
    assert!(overlay.strokes.iter().all(|s| s.color == panel::TRACKCOLOR));
    overlay.update(view(), &[contact(Symbol::Locked)]);
    assert_eq!(overlay.markers[0].center, [960., 270.]);
    assert!(overlay.strokes.len() > n);
    assert!(overlay.strokes.iter().all(|s| s.color == panel::LOCKCOLOR));
    let mut image = Image::new([1280, 720]);
    overlay.paint(&mut image);
    assert!(
        image
            .rgba
            .chunks_exact(4)
            .any(|pixel| pixel == ink(panel::LOCKCOLOR))
    );
}

#[test]
fn pointers_avoid_dock_and_friendlies_do_not_generate_arrows() {
    let mut overlay = Overlay::default();
    let mut p = contact(Symbol::Other);
    p.clip = [-1., -1., 0.25];
    let q = Contact {
        symbol: Symbol::Friendly,
        ..p
    };
    overlay.update(view(), &[p, q]);
    assert_eq!(overlay.markers.len(), 1);
    assert!(overlay.markers[0].arrow.is_some());
    assert!(overlay.markers[0].center[1] < 620.);
    assert_eq!(overlay.labels.len(), 1);
    assert!(overlay.labels[0].y < 620.);
    p.clip = [0., 0., -1.];
    overlay.update(view(), &[p]);
    assert_eq!(overlay.markers[0].arrow, Some(std::f32::consts::FRAC_PI_2));
}

#[test]
fn label_priority_and_missing_contacts() {
    let mut overlay = Overlay::default();
    let p = contact(Symbol::Other);
    let q = contact(Symbol::Locked);
    overlay.update(view(), &[p, q]);
    assert_eq!(overlay.markers[0].contact.symbol, Symbol::Locked);
    assert_eq!(overlay.labels.len(), 2);
    assert_ne!(overlay.labels[0].y, overlay.labels[1].y);
    overlay.update(
        view(),
        &[Contact {
            distance_m: f32::NAN,
            ..p
        }],
    );
    assert!(overlay.strokes.is_empty());
    assert!(overlay.labels.is_empty());
}
