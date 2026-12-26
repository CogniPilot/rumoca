//! The model owns the body and articulated poses. A read samples all fields at one time.
use super::Panel;

pub struct Outputs {
    names: Vec<String>,
    fixed: usize,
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
        let fixed = 7 + self.readouts.len();
        let names = (1..=3)
            .map(|i| format!("{slot}.pose.r[{i}]"))
            .chain((1..=4).map(|i| format!("{slot}.pose.q[{i}]")))
            .chain(self.readouts.iter().map(|r| r.output_name.clone()))
            .chain(
                (1..=links).flat_map(|k| (1..=7).map(move |j| format!("{slot}.linkPose[{k},{j}]"))),
            )
            .collect();
        let count = (!preset && links > 0).then_some("system.rendered.nLinks");
        Outputs {
            names,
            fixed,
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

    pub fn bind(mut self, count: Option<f64>) -> Result<Vec<String>, &'static str> {
        if self.count.is_some() {
            let n = count
                .filter(|n| n.fract() == 0. && *n >= 0.)
                .ok_or("Invalid rendered link count")?;
            self.names
                .truncate(self.fixed + 7 * self.available.min(n as usize));
        }
        Ok(self.names)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn telemetry_stays_between_body_and_bounded_links() {
        let p = Panel::from_json(include_bytes!(
            "../../../packages/sim/viewer/gui-actor.json"
        ))
        .unwrap();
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
