//! Body-local sampled paths. Solver rows remain in Modelica order until the renderer reads them.
mod rig;
use serde::Serialize;

#[derive(Clone, Copy, Debug, Serialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct Set {
    pub path: &'static str,
    pub replaces: &'static str,
    pub first: usize,
    pub layout: &'static str,
    pub surface: &'static str,
    pub anchors: &'static str,
    pub anchor_gate: &'static str,
    pub layer: &'static str,
    pub caption: &'static str,
    pub names: &'static str,
    pub readings: &'static str,
    pub display_unit: &'static str,
    pub strips: usize,
    pub knots: usize,
    pub radius: f32,
    pub color: u32,
    pub alternate: u32,
    pub ribbon: bool,
}

/// Render paths are plain catalog tokens, without quotes or subscripts.
/// Validate the whole binding before using its owner as a folder name.
pub(crate) fn render_owner(field: &str) -> Option<&str> {
    if field.is_empty()
        || field.starts_with('.')
        || field.ends_with('.')
        || field.contains("..")
        || !field.bytes().all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'.'))
    {
        return None;
    }
    Some(&field[..field.find('.').unwrap_or(field.len())])
}

impl Set {
    /// Number of scalars in this set, including any per-strip readings after the points.
    pub fn width(&self) -> usize {
        self.strips * (self.knots * 3 + usize::from(!self.readings.is_empty()))
            + usize::from(!self.anchor_gate.is_empty())
    }

    fn valid_field(field: &str) -> bool {
        render_owner(field).is_some()
    }

    fn valid_anchors(&self) -> bool {
        let count = match self.layout {
            "frames" if self.knots == 2 && self.layer.is_empty() => self.strips,
            "axes" if self.knots == 3 && self.layer.is_empty() => self.strips,
            "frames" | "axes" => return false,
            "vertices" if !self.anchors.is_empty() => self.knots,
            _ => return self.anchors.is_empty(),
        };
        self.anchors.split(',').count() == count && !self.anchors.split(',').any(str::is_empty)
    }

    pub(super) fn bind(&self, names: &mut Vec<String>) -> Result<(), &'static str> {
        if !Self::valid_field(self.path)
            || (!self.readings.is_empty()
                && (self.layer.is_empty()
                    || !self.anchors.is_empty()
                    || !Self::valid_field(self.readings)))
            || (!self.display_unit.is_empty() && self.readings.is_empty())
            || (!self.names.is_empty()
                && (self.names.split(',').count() != self.strips
                    || self.names.split(',').any(str::is_empty)))
            || self.first == 0
            || self.first > 65536
            || self.knots == 0
            || (self.knots == 1 && self.anchors.is_empty())
            || (!self.anchor_gate.is_empty()
                && (self.anchors.is_empty() || !Self::valid_field(self.anchor_gate)))
            || !matches!(
                self.layout,
                "strips"
                    | "grid"
                    | "segments"
                    | "vertices"
                    | "vectors"
                    | "frames"
                    | "axes"
                    | "mast"
                    | "sheet"
            )
            || (self.layout == "segments" && self.knots != 2)
            || (self.layout == "grid" && self.strips < 2)
            || (self.layout == "vertices" && self.strips != 1)
            || (!self.surface.is_empty() && !matches!(self.layout, "grid" | "vertices" | "mast"))
            || !self.valid_projection()
            || !self.valid_anchors()
            || (self.layout == "vertices" && self.surface.is_empty() == self.anchors.is_empty())
            || (self.layer.is_empty() != self.caption.is_empty())
            || self.strips == 0
            || self.strips.saturating_mul(self.knots) > 65536
            || self.radius <= 0.
            || !self.radius.is_finite()
            || self.color > 0xffffff
            || self.alternate > 0xffffff
        {
            return Err("Invalid sampled path descriptor");
        }
        for i in self.first..self.first + self.strips {
            for j in 1..=self.source_knots() {
                for k in 1..=3 {
                    let field = match self.layout {
                        "grid" | "vertices" | "mast" => {
                            let point = self.first + (i - self.first) * self.knots + (j - 1);
                            format!("{}[{point},{k}]", self.path)
                        }
                        "segments" => format!("{}[{i},{}]", self.path, 3 * (j - 1) + k),
                        _ => format!("{}[{i},{j},{k}]", self.path),
                    };
                    names.push(field);
                }
            }
        }
        if !self.readings.is_empty() {
            for i in self.first..self.first + self.strips {
                names.push(format!("{}[{i}]", self.readings));
            }
        }
        if !self.anchor_gate.is_empty() {
            names.push(self.anchor_gate.to_owned());
        }
        Ok(())
    }
}

impl crate::OutputQuery {
    pub fn paths(&self) -> &[Set] {
        self.paths
    }
    /// Expand sparse paths after secondary instances, using the committed body attitude.
    pub fn split_paths(&self, values: &mut Vec<f64>) -> Result<Vec<f32>, &'static str> {
        let count: usize = self.paths.iter().map(Set::source_width).sum();
        let start = values
            .len()
            .checked_sub(count)
            .ok_or("Missing path observations")?;
        let attitude = values[..start]
            .get(3..7)
            .ok_or("Missing body orientation")?;
        let mut points = Vec::with_capacity(self.paths.iter().map(Set::width).sum());
        let mut offset = start;
        for set in self.paths {
            let end = offset + set.source_width();
            set.project(&values[offset..end], attitude, &mut points)?;
            offset = end;
        }
        values.truncate(start);
        Ok(points)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    const SET: Set = Set {
        path: "system.lines",
        replaces: "",
        first: 1,
        layout: "strips",
        layer: "",
        surface: "",
        anchors: "",
        anchor_gate: "",
        caption: "",
        names: "",
        readings: "",
        display_unit: "",
        strips: 2,
        knots: 3,
        radius: 0.005,
        color: 0,
        alternate: 0xffffff,
        ribbon: false,
    };

    #[test]
    fn frames_pair_each_attachment_with_a_point_and_normal() {
        let set = Set {
            layout: "frames",
            anchors: "A,B",
            strips: 2,
            knots: 2,
            ..SET
        };
        let mut names = Vec::new();
        set.bind(&mut names).unwrap();
        assert_eq!(names.len(), set.width());
        assert_eq!(names.len(), 12);
        assert_eq!(names[9], "system.lines[2,2,1]");
        for invalid in [
            Set {
                anchors: "A",
                ..set
            },
            Set { anchors: "", ..set },
            Set { knots: 3, ..set },
            Set {
                surface: "cloth",
                ..set
            },
        ] {
            assert!(invalid.bind(&mut Vec::new()).is_err());
        }
    }

    #[test]
    fn a_single_moving_marker_binds_its_own_visibility() {
        let set = Set {
            layout: "vertices",
            anchors: "Centre",
            anchor_gate: "shown",
            strips: 1,
            knots: 1,
            ..SET
        };
        let mut names = Vec::new();
        set.bind(&mut names).unwrap();
        assert_eq!(names.len(), set.width());
        assert_eq!(
            names,
            [
                "system.lines[1,1]",
                "system.lines[1,2]",
                "system.lines[1,3]",
                "shown"
            ]
        );
        assert!(
            Set {
                anchor_gate: "oops",
                ..SET
            }
            .bind(&mut names)
            .is_err()
        );
    }

    #[test]
    fn flat_grids_and_segment_ranges_retain_modelica_order() {
        let mut names = vec![];
        Set {
            layout: "grid",
            first: 41,
            ..SET
        }
        .bind(&mut names)
        .unwrap();
        assert_eq!(names[0], "system.lines[41,1]");
        assert_eq!(names[17], "system.lines[46,3]");
        names.clear();
        Set {
            layout: "segments",
            first: 8,
            knots: 2,
            ..SET
        }
        .bind(&mut names)
        .unwrap();
        assert_eq!(names[0], "system.lines[8,1]");
        assert_eq!(names[11], "system.lines[9,6]");
        assert!(Set { first: 0, ..SET }.bind(&mut names).is_err());
    }

    #[test]
    fn measured_paths_keep_values_after_the_points_and_respect_first() {
        let mut fields = Vec::new();
        let measured = Set {
            first: 3,
            layout: "vectors",
            layer: "showLoads",
            caption: "Moments",
            names: "Port,Starboard",
            readings: "system.torque",
            display_unit: "N m",
            ..SET
        };
        measured.bind(&mut fields).unwrap();
        assert_eq!(fields.len(), measured.width());
        assert_eq!(
            &fields[17..],
            [
                "system.lines[4,3,3]",
                "system.torque[3]",
                "system.torque[4]"
            ]
        );
        for invalid in [
            Set {
                names: "Port",
                ..measured
            },
            Set {
                readings: "system..load",
                ..measured
            },
            Set {
                layer: "",
                caption: "",
                ..measured
            },
        ] {
            assert!(invalid.bind(&mut vec![]).is_err());
        }
    }

    #[test]
    fn segmented_geometry_does_not_overwrite_the_pose_or_readouts() {
        let panel = crate::Panel {
            paths: &[SET],
            ..Default::default()
        };
        let fields = panel.outputs(true, 1).query(None).unwrap();
        assert_eq!(fields.names.len(), 14 + 18);
        assert_eq!(fields.names[14], "system.lines[1,1,1]");
        assert_eq!(fields.names[31], "system.lines[2,3,3]");
        let mut row: Vec<f64> = (0..32).map(f64::from).collect();
        assert_eq!(fields.split_paths(&mut row).unwrap()[17], 31.);
        assert_eq!(row.len(), 14);
        let standalone = panel.outputs(false, 0).query(None).unwrap();
        assert_eq!(standalone.names.len(), 7);
        assert!(Set { knots: 1, ..SET }.bind(&mut vec![]).is_err());
    }
}
