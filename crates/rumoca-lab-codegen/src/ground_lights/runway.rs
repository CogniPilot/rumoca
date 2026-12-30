//! Project the chart's runway edge and approach equipment onto the terrain.
use super::{Survey, scene::Terrain};
use anyhow::{Context, Result, ensure};
use rumoca_core::{Expression, Literal, Subscript, VarName};
use rumoca_ir_flat::Model;

const FOOT: f64 = 0.3048;
const WHITE: u32 = 0xfff5dd;
const AMBER: u32 = 0xffbd25;
const GREEN: u32 = 0x28ff80;
const RED: u32 = 0xff2830;

pub(super) struct Runway<'a> {
    pavement: [f64; 5],
    inset: [f64; 2],
    edges: &'a str,
    approach: [&'a str; 2],
}

pub(crate) fn row<const N: usize>(expr: &Expression) -> Result<[f64; N]> {
    let mut expr = expr;
    if let Expression::Index {
        base, subscripts, ..
    } = expr
    {
        let (Expression::Array { elements, .. }, Some(Subscript::Index { value, .. })) =
            (base.as_ref(), subscripts.first())
        else {
            anyhow::bail!("Expected runway survey row")
        };
        let index = usize::try_from(*value)?
            .checked_sub(1)
            .context("Invalid survey row")?;
        expr = elements.get(index).context("No such survey row")?;
    }
    let Expression::Array { elements, .. } = expr else {
        anyhow::bail!("Expected survey array")
    };
    ensure!(elements.len() == N, "Expected {N} survey coordinates");
    let mut result = [0.; N];
    for (number, cell) in result.iter_mut().zip(elements) {
        *number = match cell {
            Expression::Literal {
                value: Literal::Real(value),
                ..
            } => *value,
            Expression::Literal {
                value: Literal::Integer(value),
                ..
            } => *value as f64,
            _ => anyhow::bail!("Expected a numeric survey coordinate"),
        };
        ensure!(number.is_finite(), "Non-finite survey coordinate");
    }
    Ok(result)
}

pub(super) fn on_chart<'a>(charts: &'a Model, model: &str) -> Result<Vec<Runway<'a>>> {
    let mut runways = Vec::new();
    for name in charts.variables.keys() {
        let Some(prefix) = name.as_str().strip_suffix(".onChart") else {
            continue;
        };
        let field = |key: &str| {
            let key = format!("{prefix}.{key}");
            charts
                .variables
                .get(&VarName::new(&key))
                .and_then(|v| v.binding.as_ref())
                .with_context(|| format!("Missing runway binding {key}"))
        };
        let text = |key: &str| match field(key)? {
            Expression::Literal {
                value: Literal::String(value),
                ..
            } => Ok(value.as_str()),
            _ => anyhow::bail!("Expected text in {prefix}.{key}"),
        };
        if text("onChart")? == model {
            let pavement = row(field("pavement")?)?;
            ensure!(
                pavement[3] > 0. && pavement[4] > 0.,
                "Invalid runway dimensions"
            );
            runways.push(Runway {
                pavement,
                inset: row(field("inset")?)?,
                edges: text("edges")?,
                approach: [text("firstApproach")?, text("farApproach")?],
            });
        }
    }
    Ok(runways)
}

impl Runway<'_> {
    fn covers(&self, x: f64, y: f64) -> bool {
        let [east, north, a, length, width] = self.pavement;
        let (s, c) = a.sin_cos();
        let along = (x - east) * c + (y - north) * s;
        let across = (y - north) * c - (x - east) * s;
        (0. ..=length).contains(&along) && across.abs() <= width * 0.5 + 1.
    }

    fn ends(&self, i: usize, emit: &mut Emit<'_>) -> Result<()> {
        let [_, _, _, length, width] = self.pavement;
        let (sign, end) = if i == 0 { (1., 0.) } else { (-1., length) };
        let threshold = end + sign * self.inset[i];
        for side in [-1., 1.] {
            for k in 0..4 {
                let y = side * (width / 2. - 3. * f64::from(k));
                emit(end, y, RED, sign, 1., 0)?;
                emit(threshold, y, GREEN, -sign, 1., 0)?;
            }
            if self.approach[i] == "REIL" {
                emit(threshold, side * (width / 2. + 12.), WHITE, -sign, 1.6, 1)?;
            }
        }
        if self.approach[i] != "MALSR" {
            return Ok(());
        }
        let stations = (width / 1.52).round() as i32;
        for k in 7..=stations - 7 {
            let y = width * (f64::from(k) / f64::from(stations) - 0.5);
            emit(threshold, y, GREEN, -sign, 1., 0)?;
        }
        for j in 1..=12 {
            let d = threshold - sign * f64::from(j) * 200. * FOOT;
            if j > 7 {
                emit(d, 0., WHITE, -sign, 1.75, 14 - j)?;
                continue;
            }
            let offsets: &[f64] = if j == 5 { &[-9., 0., 9.] } else { &[0.] };
            approach_bars(emit, d, sign, offsets)?;
        }
        Ok(())
    }

    fn edges(&self, emit: &mut Emit<'_>) -> Result<()> {
        if self.edges.is_empty() {
            return Ok(());
        }
        let [_, _, _, length, width] = self.pavement;
        let count = (length / (200. * FOOT)).ceil() as u32;
        let (caution, power) = if self.edges == "HIRL" {
            ((2000. * FOOT).min(length * 0.5), 1.)
        } else {
            (0., 0.67)
        };
        let color = |d, inset| {
            if d < inset {
                RED
            } else if d > length - caution {
                AMBER
            } else {
                WHITE
            }
        };
        for i in 1..count {
            let d = length * f64::from(i) / f64::from(count);
            let forward = color(d, self.inset[0]);
            let reverse = color(length - d, self.inset[1]);
            edge_pair(emit, d, width, forward, reverse, power)?;
        }
        Ok(())
    }
}

type Emit<'a> = dyn FnMut(f64, f64, u32, f64, f64, i8) -> Result<()> + 'a;

fn approach_bars(emit: &mut Emit<'_>, d: f64, sign: f64, offsets: &[f64]) -> Result<()> {
    for y in offsets {
        for k in -2..=2 {
            emit(d, y + f64::from(k) * 1.5, WHITE, -sign, 0.88, 0)?;
        }
    }
    Ok(())
}

fn edge_pair(
    emit: &mut Emit<'_>,
    d: f64,
    width: f64,
    forward: u32,
    reverse: u32,
    power: f64,
) -> Result<()> {
    for side in [-1., 1.] {
        let y = side * (width * 0.5 + 1.4);
        if forward == reverse {
            emit(d, y, forward, 0., power, 0)?;
        } else {
            emit(d, y, forward, -1., power, 0)?;
            emit(d, y, reverse, 1., power, 0)?;
        }
    }
    Ok(())
}

pub(super) fn place(lights: &mut Survey, runways: &[Runway<'_>], terrain: &Terrain) -> Result<()> {
    for (index, runway) in runways.iter().enumerate() {
        let [east, north, angle, ..] = runway.pavement;
        let (s, c) = angle.sin_cos();
        let mut emit = |d: f64, y: f64, rgb, face: f64, power, flash| {
            let x = east + d * c - y * s;
            let z = -(north + d * s + y * c);
            if runways
                .iter()
                .enumerate()
                .any(|(i, rw)| i != index && rw.covers(x, -z))
            {
                return Ok(());
            }
            let height = terrain
                .height(x, z)
                .context("No surface under runway light")?;
            lights.push(
                [x, height + 0.36, z],
                rgb,
                [c * face, -s * face],
                power,
                flash,
            )
        };
        runway.edges(&mut emit)?;
        runway.ends(0, &mut emit)?;
        runway.ends(1, &mut emit)?;
    }
    Ok(())
}
