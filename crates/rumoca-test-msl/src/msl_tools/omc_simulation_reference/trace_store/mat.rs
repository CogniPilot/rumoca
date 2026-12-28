//! OMC's transposed Atrajectory 1.1 representation. Unlike its CSV writer,
//! the MAT writer includes continuous variables aliased to parameters.
//! Retain every trajectory and the parameter aliases named in the timed
//! trace. The comparator checks the complete shared inventory on admission.

#[cfg(test)]
mod tests;

use super::{Header, LIMITS, RowBuilder, RowNormalizer, TraceStore};
use anyhow::{Context, Result, bail, ensure};
use rumoca_mat::level4::Matrix;
use std::collections::{BTreeMap, BTreeSet};
use std::fs::File;
use std::io::{BufReader, Read, Seek};
use std::path::Path;

fn check_class(input: &mut (impl Read + Seek)) -> Result<()> {
    let mut class = Matrix::open(input, "Aclass")?;
    // Level 4 stores these four fixed-width strings by column.
    let expected = [
        b"Atrajectory",
        b"1.1\0\0\0\0\0\0\0\0",
        &[0; 11],
        b"binTrans\0\0\0",
    ];
    ensure!(
        (class.rows(), class.cols()) == (4, 11),
        "invalid OMC Aclass shape"
    );
    for i in 0..class.cols() {
        ensure!(
            class.read_text_column()? == expected.map(|s| s[i]),
            "unsupported OMC MAT layout"
        );
    }
    Ok(())
}

fn names(input: &mut (impl Read + Seek)) -> Result<Vec<String>> {
    let mut matrix = Matrix::open(input, "name")?;
    let mut names = Vec::new();
    for _ in 0..matrix.cols() {
        let bytes = matrix.read_text_column()?;
        let name = std::str::from_utf8(bytes)?.trim_end_matches([' ', '\0']);
        ensure!(
            !name.is_empty() && !name.contains('\0'),
            "invalid MAT signal name"
        );
        names.push(name.to_owned());
    }
    Ok(names)
}

fn parameters(input: &mut (impl Read + Seek)) -> Result<Vec<f64>> {
    let mut data = Matrix::open(input, "data_1")?;
    ensure!(
        data.cols() == 2 && data.rows() > 0,
        "invalid OMC parameter block"
    );
    let mut start = vec![0.0; data.rows()];
    let mut end = vec![0.0; data.rows()];
    data.read_numeric_column(&mut start)?;
    data.read_numeric_column(&mut end)?;
    // The first row holds the experiment endpoints.
    ensure!(
        start[1..]
            .iter()
            .zip(&end[1..])
            .all(|(a, b)| a.to_bits() == b.to_bits()),
        "OMC parameter changed in data_1"
    );
    Ok(start)
}

#[derive(Clone, Copy)]
enum Channel {
    Constant(f64),
    Variable { index: usize, negative: bool },
}

impl Channel {
    fn decode(info: [f64; 4], params: &[f64]) -> Result<Self> {
        let [dataset, row, 0.0, 0.0] = info else {
            bail!("unsupported OMC dataInfo entry");
        };
        let index = row.abs() as usize;
        ensure!(
            index > 0 && index as f64 == row.abs(),
            "invalid MAT row index"
        );
        let index = index - 1;
        let negative = row < 0.0;
        match dataset {
            1.0 if index != 0 => {
                let &value = params.get(index).context("unknown OMC parameter")?;
                Ok(Self::Constant(if negative { -value } else { value }))
            }
            2.0 => Ok(Self::Variable { index, negative }),
            _ => bail!("unknown OMC dataInfo dataset"),
        }
    }

    fn sample(self, values: &[f64]) -> Option<f64> {
        let value = match self {
            Self::Constant(v) => v,
            Self::Variable {
                index,
                negative: true,
            } => -values[index],
            Self::Variable {
                index,
                negative: false,
            } => values[index],
        };
        value.is_finite().then_some(value)
    }
}

fn channels(
    input: &mut (impl Read + Seek),
    requested: &[String],
) -> Result<(Vec<String>, Vec<Channel>)> {
    let names = names(input)?;
    let params = parameters(input)?;
    let mut layout = Matrix::open(input, "dataInfo")?;
    ensure!(
        layout.rows() == 4 && layout.cols() == names.len(),
        "invalid OMC dataInfo shape"
    );
    let mut columns = BTreeMap::new();
    for name in names {
        let mut info = [0.0; 4];
        layout.read_numeric_column(&mut info)?;
        ensure!(columns.insert(name, info).is_none(), "duplicate OMC signal");
    }
    ensure!(
        columns.remove("time") == Some([0.0, 1.0, 0.0, -1.0]),
        "missing OMC time row"
    );
    let mut outputs: Vec<_> = requested
        .iter()
        .filter(|n| columns.contains_key(*n))
        .cloned()
        .collect();
    ensure!(
        !outputs.is_empty(),
        "OMC result contains none of the timed signals"
    );
    // A different symbolic elimination can introduce derivative outputs of
    // its own. Keep them alongside every signal both compilations emitted.
    let timed: BTreeSet<_> = requested.iter().collect();
    outputs.extend(
        columns
            .iter()
            .filter(|(name, info)| info[0] != 1.0 && !timed.contains(*name))
            .map(|(name, _)| name.clone()),
    );
    let channels = outputs
        .iter()
        .map(|name| {
            let info = columns
                .remove(name)
                .with_context(|| format!("missing timed signal `{name}`"))?;
            Channel::decode(info, &params).with_context(|| format!("invalid signal `{name}`"))
        })
        .collect::<Result<_>>()?;
    Ok((outputs, channels))
}

impl TraceStore {
    pub(in super::super) fn from_omc_mat(
        model: &str,
        path: &Path,
        requested: &[String],
        spill_dir: &Path,
    ) -> Result<Self> {
        ensure!(!requested.is_empty(), "no timed channels requested");
        let mut input = BufReader::new(File::open(path)?);
        check_class(&mut input)?;
        let (names, channels) = channels(&mut input, requested)?;
        let mut data = Matrix::open(input, "data_2")?;
        ensure!(data.rows() > 0 && data.cols() > 0, "empty OMC trajectory");
        for channel in &channels {
            if let Channel::Variable { index, .. } = channel {
                ensure!(*index < data.rows(), "OMC dataInfo points outside data_2");
            }
        }
        let mut builder = RowBuilder::new(channels.len(), spill_dir, LIMITS)?;
        let mut normalizer = RowNormalizer::default();
        let mut values = vec![0.0; data.rows()];
        let mut row = vec![None; channels.len()];
        for _ in 0..data.cols() {
            data.read_numeric_column(&mut values)?;
            let time = values[0];
            ensure!(time.is_finite(), "nonfinite OMC output time");
            for (sample, channel) in row.iter_mut().zip(&channels) {
                *sample = channel.sample(&values);
            }
            builder.push_kept_row(&mut normalizer, time, &row)?;
        }
        builder.finish(Header::omc(model, names))
    }
}
