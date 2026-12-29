//! Project connected ENU observations onto any world's navigation chart.
use crate::{Panel, Readout};
use serde::Serialize;

#[derive(Default, Clone)]
pub(crate) struct Plot {
    names: &'static [&'static str],
    values: [f64; 4],
    status: &'static str,
    hint: &'static str,
}

impl Plot {
    pub(crate) fn new(
        names: &'static [&'static str],
        status: &'static str,
        hint: &'static str,
    ) -> Self {
        Self {
            names,
            status,
            hint,
            ..Self::default()
        }
    }

    pub(crate) fn connect(&mut self, inputs: &[String]) -> Result<(), String> {
        let count = self
            .names
            .iter()
            .filter(|&&k| inputs.iter().any(|i| i == k))
            .count();
        if count == 0 {
            *self = Self::default();
        } else if count != self.values.len() {
            return Err("Incomplete chart command inputs".into());
        }
        Ok(())
    }

    pub(crate) fn reset(&mut self) {
        self.values.fill(0.);
    }

    pub(crate) fn inputs(&self) -> impl Iterator<Item = (String, f64)> + '_ {
        self.names
            .iter()
            .zip(self.values)
            .map(|(&k, v)| (k.to_owned(), v))
    }
}

pub(crate) struct Point {
    pub tool: usize,
    pub offset: [f32; 2],
    pub tool_label: &'static str,
    pub key: &'static str,
    pub visible_when: &'static str,
    pub from: &'static str,
    pub label: &'static str,
    pub color: u32,
    pub show_with: &'static str,
}

#[derive(Clone, Copy, Serialize)]
pub struct Symbol {
    pub tool: usize,
    pub offset: [f32; 2],
    pub tool_label: &'static str,
    pub label: &'static str,
    pub color: u32,
    /// East and north are a consecutive pair in the regular instrument frame.
    pub index: usize,
    pub from: Option<usize>,
    pub visible_when: Option<usize>,
    pub subject: bool,
}

impl Symbol {
    pub fn visible(&self, values: &[f64]) -> bool {
        self.visible_when
            .is_none_or(|i| values.get(i).is_some_and(|&value| value > 0.))
    }
}

impl Readout {
    pub(crate) const fn coordinate(output_name: &'static str) -> Self {
        Self {
            output_name,
            format: None,
            bank: "",
            fallback: Some(0.),
            label: "",
            hide_when_zero: false,
            annunciator: false,
            precision: 0,
            respawn_delay: 0.,
            rotation: None,
            factor: 1.,
            display_unit: "m",
        }
    }
}

impl Panel {
    pub fn chart_hint(&self) -> &'static str {
        self.plot.hint
    }

    pub(crate) fn chart_gauge(&self) -> Option<usize> {
        self.gauges()
            .position(|g| self.readouts[g.index].output_name == self.plot.status)
    }

    pub fn chart_message(&self, values: &[f64]) -> Option<String> {
        let gauge = self.gauges().nth(self.chart_gauge()?)?;
        Some(gauge.text(*values.get(gauge.index)?))
    }

    pub fn place_point(&mut self, tool: usize, east: f64, north: f64) -> Result<(), String> {
        if tool == 0
            || !east.is_finite()
            || !north.is_finite()
            || self.symbols().iter().all(|s| s.tool != tool)
        {
            return Err("Unavailable chart action or invalid coordinates".into());
        }
        self.plot.values = [self.plot.values[0] + 1., tool as f64, east, north];
        Ok(())
    }

    pub(crate) fn validate_points(&self) -> Result<(), String> {
        if !self.plot.status.is_empty()
            && !self
                .readouts
                .iter()
                .any(|r| r.output_name == self.plot.status && !r.bank.is_empty())
        {
            return Err("Chart status must name an indicator".into());
        }
        let fields = self.plot.names;
        if !fields.is_empty()
            && (fields.len() != 4
                || fields.iter().enumerate().any(|(i, &k)| {
                    k.is_empty()
                        || fields[..i].contains(&k)
                        || self.controls.iter().any(|c| c.id == k)
                }))
        {
            return Err("Invalid chart command inputs".into());
        }
        for (index, p) in self.points.iter().enumerate() {
            if p.key.is_empty()
                || p.key == "subject"
                || (p.tool == 0) != p.tool_label.is_empty()
                || (p.tool != 0 && self.points[..index].iter().any(|q| q.tool == p.tool))
                || self.points[..index].iter().any(|q| q.key == p.key)
            {
                return Err(format!("Invalid or duplicate chart point {}", p.key));
            }
            if !p.visible_when.is_empty()
                && !self
                    .readouts
                    .iter()
                    .any(|r| r.output_name == p.visible_when)
            {
                return Err(format!(
                    "Missing chart visibility signal {}",
                    p.visible_when
                ));
            }
            if !matches!(p.from, "" | "subject")
                && !self.points.iter().any(|q| {
                    q.key == p.from
                        && q.key != p.key
                        && (q.visible_when.is_empty() || q.visible_when == p.visible_when)
                        && (q.show_with.is_empty() || q.show_with == p.show_with)
                })
            {
                return Err(format!("Missing chart origin {} for {}", p.from, p.key));
            }
        }
        Ok(())
    }

    pub fn symbols(&self) -> Vec<Symbol> {
        let base = self.readouts.len() - self.points.len() * 2;
        let offset = |i: usize| base + 2 * i;
        self.points
            .iter()
            .enumerate()
            .filter(|(_, p)| {
                p.show_with.is_empty() || self.controls.iter().any(|c| c.id == p.show_with)
            })
            .map(|(i, p)| Symbol {
                tool: if self.plot.names.is_empty() {
                    0
                } else {
                    p.tool
                },
                tool_label: p.tool_label,
                label: p.label,
                offset: p.offset,
                color: p.color,
                index: offset(i),
                visible_when: self
                    .readouts
                    .iter()
                    .position(|r| !p.visible_when.is_empty() && r.output_name == p.visible_when),
                from: self.points.iter().position(|q| q.key == p.from).map(offset),
                subject: p.from == "subject",
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use crate::Panel;

    #[test]
    fn plotting_is_atomic_and_optional() {
        let mut panel = Panel::for_entity("Hobie16").unwrap();
        let all = panel
            .inputs()
            .into_iter()
            .map(|(k, _)| k)
            .collect::<Vec<_>>();
        let fields = |p: &Panel| p.plot.inputs().map(|(_, v)| v).collect::<Vec<_>>();
        panel.connect(&all).unwrap();
        assert!(panel.place_point(0, 1., 5.).is_err());
        assert!(panel.place_point(2, f64::INFINITY, 5.).is_err());
        assert_eq!(fields(&panel), [0.; 4]);
        let mut values = vec![0.; panel.readouts.len()];
        let status = panel.gauges().nth(panel.chart_gauge().unwrap()).unwrap();
        values[status.index] = 2.;
        assert_eq!(panel.chart_message(&values).as_deref(), Some("Too shallow"));
        panel.place_point(2, -6., 8.).unwrap();
        assert_eq!(fields(&panel), [1., 2., -6., 8.]);
        panel.place_point(2, -6., 8.).unwrap();
        assert_eq!(fields(&panel), [2., 2., -6., 8.]);
        panel.reset();
        assert_eq!(fields(&panel), [0.; 4]);
        let subset = all
            .into_iter()
            .filter(|k| k != "layEast")
            .collect::<Vec<_>>();
        assert!(panel.connect(&subset).is_err());
        let legacy = subset
            .into_iter()
            .filter(|k| !k.starts_with("lay"))
            .collect::<Vec<_>>();
        panel.connect(&legacy).unwrap();
        assert!(panel.symbols().iter().all(|s| s.tool == 0));
        assert!(panel.place_point(2, 1., 5.).is_err());
        assert!(fields(&panel).is_empty());
    }

    #[test]
    fn symbols_address_the_same_layout_as_the_instruments() {
        let mut panel = Panel::for_entity("Hobie16").unwrap();
        let symbols = panel.symbols();
        let mark = symbols.iter().find(|p| p.label == "1").unwrap();
        assert!(mark.visible(&[]));
        let opponent = symbols.iter().find(|p| p.label == "A").unwrap();
        let mut snapshot = vec![0.; panel.readouts.len()];
        assert!(!opponent.visible(&snapshot));
        assert!(!opponent.visible(&[]));
        snapshot[opponent.visible_when.unwrap()] = 2.;
        assert!(opponent.visible(&snapshot));
        assert!(
            !symbols
                .iter()
                .find(|p| p.label == "B")
                .unwrap()
                .visible(&snapshot)
        );
        assert_eq!(panel.readouts[mark.index].output_name, "race.markEast[1]");
        assert_eq!(
            panel.readouts[mark.index + 1].output_name,
            "race.markNorth[1]"
        );
        assert_eq!(
            panel.readouts[mark.from.unwrap()].output_name,
            "race.gateCenter[1]"
        );
        let keys = panel
            .inputs()
            .into_iter()
            .map(|(k, _)| k)
            .filter(|k| !matches!(k.as_str(), "startSignal" | "fleetSize"))
            .collect::<Vec<_>>();
        panel.connect(&keys).unwrap();
        assert!(panel.symbols().is_empty());
    }
}
