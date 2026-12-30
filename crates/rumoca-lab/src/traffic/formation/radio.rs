//! COM2 arbitration uses listener seconds, including while a clip owns the receiver.
use super::RadioSample;
use crate::deck::RadioRule;
pub use crate::deck::instruments::{
    MatchDamage::Input as MatchDamage, MatchStatus::Input as MatchStatus,
    RadioClip::Input as RadioClip, RadioContact::Input as RadioContact,
    RadioCycle::Input as RadioCycle, RadioDraw::Input as RadioDraw,
    RadioListener::Input as RadioListener, RadioPick::Input as RadioPick,
    RadioReply::Input as RadioReply, RadioRequest::Input as RadioRequest,
    RadioRoster::Input as RadioRoster, SoundBurst::Input as SoundBurst,
    SoundEvent::Input as SoundEvent, SoundFrame::Input as SoundFrame,
    SoundShot::Input as SoundShot,
};

macro_rules! radio_kernel {
    ($name:ident) => {
        #[allow(dead_code, non_snake_case, unused_variables)]
        mod $name {
            include!(concat!(
                env!("OUT_DIR"),
                "/crates/rumoca-lab/src/traffic/generated/",
                stringify!($name),
                ".rs"
            ));
        }
    };
}
radio_kernel!(radio_admission);
radio_kernel!(radio_validity);

/// Bank slot and whether its recording includes this pilot's callsign.
pub fn assignments(teams: &[u8], capacity: usize) -> Vec<Option<(usize, bool)>> {
    let blue = teams.iter().filter(|&&team| team == 1).count() as f64;
    let mut before = 0.;
    teams
        .iter()
        .enumerate()
        .map(|(seat, &team)| {
            let slot = RadioRoster {
                seat: seat as f64,
                team: team.into(),
                total: teams.len() as f64,
                capacity: capacity as f64,
                blue,
                blueBefore: before,
                home: teams[0].into(),
                lead: 0.,
            }
            .project();
            before = slot.nextBlue;
            (slot.valid > 0.).then_some((slot.index as usize, slot.named > 0.))
        })
        .collect()
}

/// A zero preference does not qualify for a reply. Queued reports start at priority zero.
pub fn pick(
    scores: impl Iterator<Item = f64>,
    mut best: f64,
    except: Option<usize>,
) -> Option<usize> {
    let mut seat = None;
    for (i, score) in scores.enumerate() {
        let step = RadioPick {
            score,
            best,
            excluded: (Some(i) == except).into(),
        }
        .project();
        if step.replace > 0. {
            best = score;
            seat = Some(i);
        }
    }
    seat
}

pub struct Attempt {
    pub next: f64,
    pub deadline: f64,
}

impl RadioSample {
    pub fn attempt(
        self,
        rule: RadioRule,
        team: u8,
        receiver: u8,
        pending: bool,
        now: f64,
        available: f64,
    ) -> Option<Attempt> {
        let inputs = [
            f64::from(team),
            f64::from(receiver),
            f64::from(self.health),
            f64::from(pending),
            now,
            available,
            rule.cooldown,
            rule.life,
        ];
        let mut y = [0.; radio_admission::Y_LEN];
        radio_admission::refresh_algebraics(0., &mut y, &inputs).expect("RadioAdmission inputs");
        let value = |name| y[radio_admission::y_slot(name).expect("RadioAdmission output")];
        (value("eligible") > 0.).then(|| Attempt {
            next: value("nextAttempt"),
            deadline: value("deadline"),
        })
    }

    pub fn still_relevant(
        self,
        rule: RadioRule,
        subject: Option<Self>,
        now: f64,
        deadline: f64,
    ) -> bool {
        let about = subject.unwrap_or_default();
        let inputs = [
            now,
            deadline,
            f64::from(self.health),
            f64::from(self.tracking),
            f64::from(self.contact),
            f64::from(self.incoming),
            f64::from(about.health),
            f64::from(about.incoming),
            f64::from(about.terrain),
        ];
        let mut y = [0.; radio_validity::Y_LEN];
        radio_validity::refresh_algebraics(0., &mut y, &inputs).expect("RadioValidity inputs");
        y[radio_validity::y_slot(rule.gate).expect("RadioCall gate")] > 0.
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::deck::radio_rule;

    #[test]
    fn reserve_the_last_unpaired_take_after_named_pilots() {
        assert_eq!(
            assignments(&[2, 2, 2, 2, 1], 5),
            [
                Some((2, true)),
                Some((3, true)),
                Some((1, false)),
                Some((4, false)),
                Some((0, true))
            ]
        );
        assert!(assignments(&[1, 2], 1).into_iter().all(|a| a.is_none()));
    }

    #[test]
    fn eligibility_uses_listener_time_and_the_latest_committed_observation() {
        let p = RadioSample {
            health: 100,
            tracking: true,
            ..Default::default()
        };
        let rule = radio_rule("tracking").unwrap();
        let check = |team, pending, now| p.attempt(rule, team, 1, pending, now, 10.);
        assert!(check(2, false, 10.).is_none());
        assert!(check(1, true, 10.).is_none());
        assert!(check(1, false, 9.999).is_none());
        let window = check(1, false, 10.).unwrap();
        assert_eq!(window.next, 10. + rule.cooldown);
        assert!(p.still_relevant(rule, None, 10., window.deadline));
        assert!(!p.still_relevant(rule, None, window.deadline, window.deadline));
        let lost = RadioSample {
            tracking: false,
            ..p
        };
        assert!(!lost.still_relevant(rule, None, 10., window.deadline));
        let recovery = radio_rule("close").unwrap();
        assert!(p.still_relevant(recovery, Some(p), 10., window.deadline));
        let unsafe_again = RadioSample { terrain: true, ..p };
        assert!(!p.still_relevant(recovery, Some(unsafe_again), 10., window.deadline));
    }
}
