//! Mesh identifiers projected from a committed formation record.
pub use crate::deck::instruments::FleetEmitter::Input as FleetEmitter;
evaluator!(fleet_mount);
evaluator!(fleet_piece);

pub fn mounted(
    entity_id: f64,
    rack: u8,
    port: u8,
    starboard: u8,
) -> impl Iterator<Item = &'static str> {
    let visible = fleet_mount::sample([
        ("entityId", entity_id),
        ("rack", rack.into()),
        ("portHealth", port.into()),
        ("starboardHealth", starboard.into()),
    ])
    .expect("finite carried pose and rack");
    ["Pylon", "AIM9X"]
        .into_iter()
        .filter(move |name| visible(name) > 0.)
}

pub fn airborne(missile: bool, tracer: bool) -> impl Iterator<Item = &'static str> {
    let visible = fleet_piece::sample([("missile", missile.into()), ("tracer", tracer.into())])
        .expect("committed projectile flags");
    ["AIM9X", "CannonRound", "Tracer"]
        .into_iter()
        .filter(move |name| visible(name) > 0.)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn occupied_tips_and_released_or_detached_inner_mounts() {
        let ids = |id| mounted(id, 0b001001, 0, 65).collect::<Vec<_>>();
        assert!(ids(0.).is_empty());
        assert_eq!(ids(2.), ["AIM9X"]);
        assert!(ids(4.).is_empty());
        assert_eq!(ids(5.), ["Pylon", "AIM9X"]);
        assert_eq!(ids(7.), ["Pylon"]);
        assert!(ids(8.).is_empty());
    }

    #[test]
    fn only_cannon_rounds_carry_tracers() {
        let names = |m, t| airborne(m, t).collect::<Vec<_>>();
        assert_eq!(names(true, false), ["AIM9X"]);
        assert_eq!(names(true, true), ["AIM9X"]);
        assert_eq!(names(false, true), ["CannonRound", "Tracer"]);
        assert_eq!(names(false, false), ["CannonRound"]);
    }
}
