//! The model owns the body and articulated poses. A read samples all fields at one time.
use super::{Panel, Readout};

pub struct Outputs {
    pub wake: Option<crate::water::Source>,
    paths: &'static [crate::paths::Set],
    sets: &'static [crate::instances::Set],
    names: Vec<String>,
    readouts: &'static [Readout],
    available: usize,
    count: Option<&'static str>,
}

pub struct Sample<'a> {
    pub pose: &'a [f64; 7],
    pub readouts: &'a [f64],
    pub links: &'a [[f64; 7]],
}

impl Panel {
    pub fn outputs(&self, preset: bool, links: usize) -> Outputs {
        let slot = if preset {
            "render.entities[1]"
        } else {
            "system.rendered"
        };
        let names = (1..=3)
            .map(|i| format!("{slot}.pose.r[{i}]"))
            .chain((1..=4).map(|i| format!("{slot}.pose.q[{i}]")))
            .chain(self.readouts.iter().map(|r| r.output_name.to_owned()))
            .chain(
                (1..=links).flat_map(|k| (1..=7).map(move |j| format!("{slot}.linkPose[{k},{j}]"))),
            )
            .collect();
        let count = (!preset && links > 0).then_some("system.rendered.nLinks");
        Outputs {
            wake: if preset { self.wake } else { None },
            sets: self.instances,
            paths: if preset { self.paths } else { &[] },
            names,
            readouts: self.readouts,
            available: links,
            count,
        }
    }

    pub fn sample<'a>(&self, values: &'a [f64]) -> Result<Sample<'a>, &'static str> {
        let (pose, rest) = values.split_first_chunk::<7>().ok_or("Missing pose")?;
        let (readouts, parts) = rest
            .split_at_checked(self.readouts.len())
            .ok_or("Missing readouts")?;
        let (links, extra) = parts.as_chunks::<7>();
        if !extra.is_empty() {
            return Err("Incomplete link pose");
        }
        Ok(Sample {
            pose,
            readouts,
            links,
        })
    }
}

impl Outputs {
    /// A standalone system can expose fewer link poses than its visual asset.
    pub fn link_count_query(&self) -> Option<&'static str> {
        self.count
    }

    pub fn bind(self, count: Option<f64>) -> Result<Vec<String>, &'static str> {
        Ok(self.query(count)?.names)
    }

    pub fn query(self, count: Option<f64>) -> Result<OutputQuery, &'static str> {
        self.for_inputs(count, &[])
    }

    pub fn for_inputs(
        mut self,
        count: Option<f64>,
        inputs: &[String],
    ) -> Result<OutputQuery, &'static str> {
        if self.count.is_some() {
            let n = count
                .filter(|n| n.fract() == 0. && *n >= 0.)
                .ok_or("Invalid rendered link count")?;
            self.names
                .truncate(7 + self.readouts.len() + 7 * self.available.min(n as usize));
        }
        for path in self.paths {
            path.bind(&mut self.names)?;
        }
        let mut instances = crate::instances::Instances::default();
        instances.bind(&mut self.names, self.sets, inputs)?;
        Ok(OutputQuery {
            paths: self.paths,
            instances,
            names: self.names,
            readouts: self.readouts,
        })
    }
}

/// Missing optional instruments can use a Modelica default. Invalid samples never can.
pub struct OutputQuery {
    pub(crate) paths: &'static [crate::paths::Set],
    pub(crate) instances: crate::instances::Instances,
    pub names: Vec<String>,
    readouts: &'static [Readout],
}

pub(super) fn respawn_at(readouts: &[Readout], values: &[f64]) -> Option<f64> {
    readouts.iter().zip(values).find_map(|(item, &stamp)| {
        (item.respawn_delay > 0. && stamp.is_finite() && stamp >= 0.)
            .then_some(stamp + item.respawn_delay)
    })
}

impl OutputQuery {
    /// Stop stepping as soon as the submitted frame enters a respawn countdown.
    /// Request the ECS render rows for carried entities after the primary pose.
    pub fn observe_carried(&mut self, count: usize) {
        for i in 1..=count {
            self.names.push(format!("carried.id[{i}]"));
            for j in 1..=7 {
                self.names.push(format!("carried.pose[{i},{j}]"));
            }
        }
    }

    pub fn is_terminal(&self, values: &[f64]) -> bool {
        values
            .get(7..)
            .and_then(|v| respawn_at(self.readouts, v))
            .is_some()
    }

    pub fn decode(
        &self,
        values: impl IntoIterator<Item = Option<f64>>,
    ) -> Result<Vec<f64>, String> {
        let mut values = values.into_iter();
        self.names
            .iter()
            .enumerate()
            .map(|(i, name)| {
                let value = values
                    .next()
                    .ok_or_else(|| format!("Truncated frame at {name}"))?;
                value
                    .or_else(|| self.readouts.get(i.checked_sub(7)?)?.fallback)
                    .filter(|value| value.is_finite())
                    .ok_or_else(|| format!("Missing or nonfinite output {name}"))
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn missing_ils_does_not_mask_invalid_aircraft_state() {
        let panel = Panel::for_entity("F16").unwrap();
        let query = panel.outputs(true, 1).query(None).unwrap();
        let index = |id| query.names.iter().position(|n| n == id).unwrap();
        let mut values = vec![Some(1.); query.names.len()];
        values[index("runwayDistance")] = None;
        values[index("localizerVisible")] = None;
        let read = query.decode(values.iter().copied()).unwrap();
        assert_eq!(read[index("runwayDistance")], -1.);
        assert_eq!(read[index("localizerVisible")], 0.);
        values[index("runwayDistance")] = Some(f64::NAN);
        assert!(query.decode(values.iter().copied()).is_err());
        values[index("runwayDistance")] = Some(0.);
        values[index("airspeed")] = None;
        assert!(query.decode(values).is_err());
    }

    #[test]
    fn terminal_frame_and_panel_use_the_same_countdown() {
        let panel = Panel::for_entity("F16").unwrap();
        let fields = panel.outputs(true, 1).query(None).unwrap();
        let mut row = vec![-1.; fields.names.len()];
        assert!(!fields.is_terminal(&row));
        let hit = fields.names.iter().position(|n| n == "crashTime").unwrap();
        row[hit] = 2.;
        assert!(fields.is_terminal(&row));
        let sample = panel.sample(&row).unwrap();
        assert_eq!(panel.respawn_at(sample.readouts), Some(5.));
        assert!(!panel.message(sample.readouts, 4.99).1);
        assert!(panel.message(sample.readouts, 5.).1);
    }

    #[test]
    fn telemetry_stays_between_body_and_bounded_links() {
        let p = Panel::for_entity("Actor").unwrap();
        let layout = p.outputs(false, 3);
        assert_eq!(layout.link_count_query(), Some("system.rendered.nLinks"));
        let names = layout.bind(Some(1.)).unwrap();
        let n = 7 + p.readouts.len();
        assert_eq!(names.len(), n + 7);
        assert_eq!(names[n], "system.rendered.linkPose[1,1]");
        let values = vec![1.; names.len()];
        let frame = p.sample(&values).unwrap();
        assert_eq!(frame.readouts.len(), p.readouts.len());
        assert_eq!(frame.links.len(), 1);
        assert!(p.sample(&values[1..]).is_err());
        assert!(p.outputs(false, 3).bind(Some(0.5)).is_err());
        assert!(p.outputs(false, 3).bind(None).is_err());
        assert_eq!(p.outputs(false, 2).bind(Some(5.)).unwrap().len(), n + 14);
        assert_eq!(p.outputs(true, 3).bind(None).unwrap().len(), n + 21);
    }
}
