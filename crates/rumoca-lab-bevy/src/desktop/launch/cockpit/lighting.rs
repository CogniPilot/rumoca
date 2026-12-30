//! Pack camera-relative lamps after the airframe lights in the Earth frame.
use super::{Instruments, Runtime, SimulationCamera};
use bevy::prelude::*;
use rumoca_lab::deck::COCKPIT;
use rumoca_lab_bevy::earth::EarthView;

fn tint(hex: &str, power: f32) -> Vec3 {
    let rgb = LinearRgba::from(Srgba::hex(hex).expect("Modelica cockpit light color"));
    Vec3::new(rgb.red, rgb.green, rgb.blue) * power
}

fn append(view: &mut EarthView, camera: &Transform, [flood, lamp]: [f32; 2]) {
    if lamp > 0. {
        let core = COCKPIT.lampAngle * (1. - COCKPIT.lampPenumbra);
        view.push_beam(
            camera.translation.extend(COCKPIT.lampRange),
            camera.forward().extend(COCKPIT.lampAngle.cos()),
            tint(COCKPIT.lampColor, lamp).extend(core.cos()),
        );
    }
    if flood > 0. {
        view.push_beam(
            camera.translation.extend(COCKPIT.floodRange),
            -Vec4::W,
            tint(COCKPIT.floodColor, flood).extend(-1.),
        );
    }
}

pub(super) fn update(
    state: Res<Instruments>,
    runtime: Res<Runtime>,
    camera: Single<&Transform, With<SimulationCamera>>,
    mut view: ResMut<EarthView>,
) {
    let levels = state.light_levels();
    if levels != [0.; 2]
        && view.frame[1].w > 0.
        && runtime.read("crashTime").is_some_and(|t| t < 0.)
    {
        append(&mut view, &camera, levels);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_lab::deck::Deck;
    use rumoca_lab_bevy::earth::{BODY_BEAMS, FLEET_ROWS};

    #[test]
    fn cockpit_lights_follow_the_camera_without_displacing_airframe_or_fleet() {
        let mut view = EarthView::default();
        for _ in 0..BODY_BEAMS {
            view.push_beam(Vec4::ONE, Vec4::X, Vec4::Y);
        }
        let camera = Transform::from_xyz(11., 7., -3.).looking_to(Vec3::X, Vec3::Y);
        let mut controls = Deck::default();
        append(&mut view, &camera, controls.light_levels());
        assert_eq!(view.frame[7].z, 4.);
        controls.activate(69);
        controls.activate(70);
        assert_eq!(
            controls.light_levels(),
            [COCKPIT.floodIntensity, COCKPIT.lampIntensity]
        );
        let prior = view.frame;
        append(&mut view, &camera, controls.light_levels());
        assert_eq!(view.frame[7].z, 6.);
        assert_eq!(&view.frame[8..FLEET_ROWS], &prior[8..FLEET_ROWS]);
        let lights = &view.frame[FLEET_ROWS..];
        assert_eq!(lights[0], camera.translation.extend(COCKPIT.lampRange));
        assert!(lights[1].truncate().abs_diff_eq(Vec3::X, 1e-5));
        assert!(lights[2].w > lights[1].w && lights[1].w > 0.);
        assert_eq!(lights[3], camera.translation.extend(COCKPIT.floodRange));
        assert_eq!(lights[4], -Vec4::W);
        assert!(lights[5].y > lights[5].x && lights[5].y > lights[5].z);
    }
}
