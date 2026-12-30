//! Spatial audio uses the same readouts as the live instruments.
use crate::Readout;
use serde::Serialize;

macro_rules! audio_kernel {
    ($name:ident) => {
        #[allow(dead_code, non_snake_case, unused_variables)]
        mod $name {
            include!(concat!(
                env!("OUT_DIR"),
                "/crates/rumoca-lab/src/audio/generated/",
                stringify!($name),
                ".rs"
            ));

            pub(super) fn sample<const N: usize>(
                fields: [(&str, f64); P_LEN],
                names: [&str; N],
            ) -> Option<[f64; N]> {
                let mut p = [0.; P_LEN];
                for (name, value) in fields {
                    p[p_slot(name).expect("audio input")] = value;
                }
                let mut y = [0.; Y_LEN];
                refresh_algebraics(0., &mut y, &p).ok()?;
                Some(names.map(|name| y[y_slot(name).expect("audio output")]))
            }
        }
    };
}
audio_kernel!(cue_curve);

#[cfg(any(test, all(feature = "audio", not(target_arch = "wasm32"))))]
mod cues;
#[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
pub use cues::{event_gains, listener_projection};

#[cfg(any(feature = "scene", feature = "audio"))]
pub mod music;
#[cfg(any(test, feature = "scene", feature = "audio"))]
pub mod radio;

#[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
mod clip;
#[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
mod landscape;
#[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
pub use landscape::Ambience;
#[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
mod mixer;
#[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
mod output;
#[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
pub mod playback;
#[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
pub use output::{Output, Track};

// Native binaries can open a source-only pack without writing audio back into it.
#[cfg(any(test, all(feature = "audio", not(target_arch = "wasm32"))))]
fn embedded_clip(path: &std::path::Path) -> Option<&'static [u8]> {
    const EFFECTS: &[(&str, &[u8])] = include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/audio/generated.rs"
    ));
    #[cfg(feature = "audio")]
    const RECORDINGS: &[(&str, &[u8])] = include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/audio/generated/recordings.rs"
    ));
    #[cfg(not(feature = "audio"))]
    const RECORDINGS: &[(&str, &[u8])] = &[];
    EFFECTS
        .iter()
        .chain(RECORDINGS)
        .find_map(|(suffix, bytes)| path.ends_with(suffix).then_some(*bytes))
}

/// A clip in the active entity, or in the shared effects of a mounted pack.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ClipPath<'a> {
    Entity(&'a str),
    Shared { package: &'a str, file: &'a str },
}

impl<'a> ClipPath<'a> {
    /// Resolve a validated URI against the active pack tree and its owning model.
    #[cfg(any(test, all(feature = "audio", not(target_arch = "wasm32"))))]
    pub fn resolve(self, packs: &std::path::Path, local: &std::path::Path) -> std::path::PathBuf {
        match self {
            Self::Entity(file) => local.join(file),
            Self::Shared { package, file } => packs
                .join(package)
                .join("Resources/Audio/Effects")
                .join(file),
        }
    }

    pub fn parse(clip: &'a str) -> Option<Self> {
        let valid = |file: &str| {
            file.split('/').all(|part| {
                !part.starts_with('.')
                    && !part.is_empty()
                    && part
                        .bytes()
                        .all(|c| c.is_ascii_alphanumeric() || b"._-".contains(&c))
            })
        };
        if let Some(file) = clip.strip_prefix("audio/") {
            return valid(file).then_some(Self::Entity(file));
        }
        let (package, file) = clip
            .strip_prefix("modelica://")?
            .split_once("/Resources/Audio/Effects/")?;
        (valid(package) && !package.contains('/') && valid(file))
            .then_some(Self::Shared { package, file })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub enum Mode {
    Loop,
    Once,
    Rising,
}

#[derive(Clone, Copy, Debug, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Emitter {
    pub clip: &'static str,
    pub output: &'static str,
    pub gate: &'static str,
    pub mute_after: &'static str,
    pub mode: Mode,
    pub voice: bool,
    pub curve: &'static [[f64; 3]],
    pub propagate: bool,
    pub reference_distance: f64,
    pub max_distance: f64,
    pub bandpass: f64,
    pub attack: f64,
    pub cabin_radius: f64,
    pub cabin_gain: f64,
    pub cabin_cutoff: f64,
    pub cabin_open: &'static str,
}

impl Emitter {
    pub fn playback(&self, value: f64) -> [f64; 2] {
        if !value.is_finite() || self.curve.is_empty() {
            return [1., 0.];
        }
        let x = value.abs();
        let i = self.curve.partition_point(|p| p[0] < x);
        let end = self.curve[i.min(self.curve.len() - 1)];
        let [lower, lower_rate, lower_gain] = if i == 0 { end } else { self.curve[i - 1] };
        let [upper, upper_rate, upper_gain] = end;
        cue_curve::sample(
            [
                ("magnitude", x),
                ("lower", lower),
                ("lowerRate", lower_rate),
                ("lowerGain", lower_gain),
                ("upper", upper),
                ("upperRate", upper_rate),
                ("upperGain", upper_gain),
            ],
            ["speed", "volume"],
        )
        .unwrap_or([1., 0.])
    }

    pub(crate) fn validate(&self, readouts: &[Readout]) -> Result<(), String> {
        for name in [self.output, self.gate, self.mute_after, self.cabin_open] {
            if !name.is_empty() && !readouts.iter().any(|r| r.output_name == name) {
                return Err(format!("{} needs the audio observation {name}", self.clip));
            }
        }
        if self.output.is_empty()
            || ClipPath::parse(self.clip).is_none()
            || !self.reference_distance.is_finite()
            || !self.max_distance.is_finite()
            || !self.bandpass.is_finite()
            || self.reference_distance <= 0.
            || self.max_distance <= 0.
            || self.bandpass < 0.
            || [
                self.attack,
                self.cabin_radius,
                self.cabin_gain,
                self.cabin_cutoff,
            ]
            .iter()
            .any(|v| !v.is_finite() || *v < 0.)
            || (self.cabin_cutoff > 0. && self.bandpass > 0.)
            || self.curve.is_empty()
            || self.curve.windows(2).any(|rows| rows[0][0] >= rows[1][0])
            || self.curve.iter().any(|&[x, rate, gain]| {
                !x.is_finite()
                    || !rate.is_finite()
                    || x < 0.
                    || rate <= 0.
                    || !(0.0..=1.0).contains(&gain)
            })
        {
            return Err(format!("Invalid sound emitter for {}", self.clip));
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::ClipPath;

    #[test]
    fn every_emitter_targets_a_packaged_clip_and_an_observation() {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs");
        let declared: &[&str] = include!(concat!(
            env!("OUT_DIR"),
            "/crates/rumoca-lab/src/audio/generated/recording_paths.rs"
        ));
        let effects: &[&str] = include!(concat!(
            env!("OUT_DIR"),
            "/crates/rumoca-lab/src/audio/generated/effect_paths.rs"
        ));
        for &id in crate::generated::ENTITIES {
            let panel = crate::Panel::for_entity(id).unwrap();
            for sound in panel.audio {
                let local = root
                    .join("RumPakStd/Entities")
                    .join(id)
                    .join("Resources/Audio");
                let file = ClipPath::parse(sound.clip).unwrap().resolve(&root, &local);
                let source_only = !cfg!(feature = "audio")
                    && declared
                        .iter()
                        .chain(effects)
                        .any(|path| file == root.join("RumPakStd").join(path));
                assert!(
                    file.is_file() || super::embedded_clip(&file).is_some() || source_only,
                    "{id} missing {}",
                    file.display()
                );
                assert!(panel.readouts.iter().any(|r| r.output_name == sound.output));
            }
        }
    }

    #[test]
    fn motion_effects_follow_their_own_committed_readings() {
        for (id, output, moving) in [
            ("Cubs2", "throttle", 0.8),
            ("Rdd2", "thrust", 19.62),
            ("HerringGull", "speed", 8.),
            ("Microduck", "servoSpeed", 1.),
            ("Piccard", "thrusterRPM", 900.),
            ("ScubaDiver", "speed", 0.9),
            ("GreatWhite", "speed", 3.),
            ("MantaRay", "speed", 1.),
            ("Humpback", "speed", 2.),
        ] {
            let panel = crate::Panel::for_entity(id).unwrap();
            let source = panel.audio.iter().find(|s| s.output == output).unwrap();
            assert_eq!(source.mode, super::Mode::Loop, "{id}");
            assert_eq!(source.playback(0.)[1], 0., "{id} stopped");
            assert!(source.playback(moving)[1] > 0., "{id} moving");
        }
    }

    #[test]
    fn footfalls_are_distinct_non_silent_one_shots() {
        for (id, file) in [
            ("Actor", "shoe-step.opus"),
            ("UnitreeG1", "robot-step.opus"),
            ("AgibotA3Ultra", "robot-step.opus"),
        ] {
            let panel = crate::Panel::for_entity(id).unwrap();
            let foot = panel.audio.iter().find(|s| s.output == "steps").unwrap();
            assert_eq!(foot.mode, super::Mode::Once);
            assert!(foot.clip.ends_with(file));
            #[cfg(all(feature = "audio", not(target_arch = "wasm32")))]
            {
                let path = std::path::Path::new("RumPakStd/Resources/Audio/Effects").join(file);
                let clip = super::clip::Clip::load(&path).unwrap();
                assert!(clip.samples.iter().any(|x| x.abs() > 0.01));
                assert!(
                    clip.samples.len() < 48_000 / 6,
                    "contact must finish before the next stride"
                );
                assert!(
                    clip.samples.last().unwrap().abs() < 0.02,
                    "missing contact fade"
                );
            }
        }
    }

    #[test]
    fn sailing_has_water_at_rest_and_wind_and_spray_under_way() {
        for boat in ["Hobie16", "PilothouseSloop"] {
            let panel = crate::Panel::for_entity(boat).unwrap();
            let count = |drive, speed| {
                panel
                    .audio
                    .iter()
                    .filter(|source| source.output == drive && source.playback(speed)[1] > 0.)
                    .count()
            };
            assert!(count("speed", 0.) > 0, "{boat} at rest");
            assert!(count("speed", 7.) >= 2, "{boat} under way");
            assert!(count("apparent", 7.) > 0, "{boat} wind");
        }
    }

    #[test]
    fn audio_locations_must_be_relative_to_a_mounted_asset_root() {
        let base = "modelica://Example/Resources/Audio/Effects/";
        for bad in [
            "..",
            "...",
            "%2e%2e/secret",
            "/root",
            "path/../other",
            "a?b",
            "c:d",
            "a#b",
            r"a\b",
        ] {
            assert!(ClipPath::parse(&format!("{base}{bad}")).is_none());
            assert!(ClipPath::parse(&format!("audio/{bad}")).is_none());
        }
        assert!(ClipPath::parse("file:///secret.wav").is_none());
        assert!(ClipPath::parse("modelica://../Resources/Audio/Effects/clip.wav").is_none());
        assert_eq!(
            ClipPath::parse("audio/tire-roll.opus"),
            Some(ClipPath::Entity("tire-roll.opus"))
        );
        assert_eq!(
            ClipPath::parse(&format!("{base}alerts/test.opus")),
            Some(ClipPath::Shared {
                package: "Example",
                file: "alerts/test.opus"
            })
        );
    }
}
