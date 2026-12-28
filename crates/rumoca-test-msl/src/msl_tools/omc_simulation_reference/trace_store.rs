//! Traces too large to hold: samples on disk, channels read back in batches.
//!
//! An OpenModelica result for a model with a fine output grid can hold
//! billions of samples (a 150k-row, 2,857-channel CSV is 5.7 GB of text and
//! took 18.3 GB to load whole). Every step that turns such a result into a
//! verdict therefore works through a [`TraceStore`]: the time grid, channel
//! names and metadata stay in memory, the samples go to an unlinked spill file
//! in the results directory, and a step reads back the channels it needs, a
//! bounded batch at a time. Every sample is kept: nothing is decimated, and
//! each batch is a whole set of channels as the full trace holds them.
//!
//! The spill file is created already unlinked, so it is removed when the
//! store is dropped, on every path including errors and panics, and never
//! outlives the process. Before each block is written the free space under
//! the results directory is checked, so a trace too large for the runner's
//! disk fails with that reason rather than filling the disk.

mod mat;
#[cfg(test)]
mod tests;

use std::collections::BTreeMap;
use std::fs::File;
use std::io::{BufRead, BufReader, BufWriter, Write};
use std::path::Path;

use anyhow::{Context, Result, bail, ensure};
use rumoca_sim::sim_trace_compare::{
    ModelDeviationMetric, SimTrace, SimTraceVariableMeta, TraceCertificationProfile,
    TraceCompareError, TraceExperiment, TraceTermination, array_group_floors, compare_trace_batch,
    comparison_batches, finish_model_comparison, missing_required_channels,
    reference_excursion_channels, scoring_window, validate_trace_shape,
};
use rumoca_solver::timeline::sample_time_match_with_tol;
use serde::de::{self, DeserializeSeed, IgnoredAny, MapAccess, SeqAccess, Visitor};
use serde::ser::{SerializeSeq, SerializeStruct};
use serde::{Deserializer, Serialize, Serializer};

use super::{parse_csv_row, parse_finite_f64};

/// The bytes one batch of channels may occupy once read back, across every
/// trace it is read from (a sample read back is an `Option<f64>`, 16 bytes).
pub(super) const BATCH_BYTES: u64 = 256 << 20;
/// The rows of a CSV transposed in memory at once, as bytes of samples.
const BLOCK_BYTES: usize = 64 << 20;
/// Disk left free under the results directory whatever a spill needs.
const DISK_RESERVE_BYTES: u64 = 1 << 30;
/// The bytes of one sample read back into a [`SimTrace`].
const SAMPLE_BYTES_IN_MEMORY: u64 = 16;
/// How large a block is and how much disk a spill leaves free.
#[derive(Clone, Copy, Debug)]
pub(super) struct Limits {
    pub block_bytes: usize,
    pub disk_reserve: u64,
}

/// The limits every run uses.
pub(super) const LIMITS: Limits = Limits {
    block_bytes: BLOCK_BYTES,
    disk_reserve: DISK_RESERVE_BYTES,
};

/// The spill's marker for a missing sample: a NaN no reader produces (the CSV
/// reader keeps only finite values and JSON cannot hold a NaN).
const MISSING_BITS: u64 = 0x7ff8_dead_0000_0001;

/// A trace whose samples are spilled to disk; see the module docs.
pub(super) struct TraceStore {
    pub model_name: Option<String>,
    pub times: Vec<f64>,
    pub names: Vec<String>,
    pub variable_meta: Option<Vec<SimTraceVariableMeta>>,
    pub certification_profile: Option<TraceCertificationProfile>,
    pub experiment: Option<TraceExperiment>,
    pub termination: Option<TraceTermination>,
    pub required_channels: Vec<String>,
    /// Each channel's samples, in order, as runs of the spill file.
    columns: Vec<Vec<Segment>>,
    spill: File,
}

/// A run of consecutive samples of one channel in the spill file.
#[derive(Clone, Copy, Debug)]
struct Segment {
    /// Offset in samples from the start of the spill file.
    offset: u64,
    len: u64,
}

/// The spill file while a store is being built: samples are appended.
struct SpillWriter {
    file: BufWriter<File>,
    /// Samples written so far.
    written: u64,
    /// Samples the last disk check covered.
    checked: u64,
    dir: std::path::PathBuf,
    limits: Limits,
}

impl SpillWriter {
    fn new(spill_dir: &Path, limits: Limits) -> Result<Self> {
        std::fs::create_dir_all(spill_dir)
            .with_context(|| format!("failed to create '{}'", spill_dir.display()))?;
        let file = tempfile::tempfile_in(spill_dir).with_context(|| {
            format!(
                "failed to create a trace spill in '{}'",
                spill_dir.display()
            )
        })?;
        Ok(Self {
            file: BufWriter::with_capacity(1 << 20, file),
            written: 0,
            checked: 0,
            dir: spill_dir.to_path_buf(),
            limits,
        })
    }

    /// Fail unless the disk under the spill holds `samples` more samples
    /// with the reserve left free.
    fn ensure_room(&mut self, samples: u64) -> Result<()> {
        if self.written + samples <= self.checked {
            return Ok(());
        }
        let need = samples.max((self.limits.block_bytes / 8) as u64) * 8;
        let Some(free) = free_bytes(&self.dir)? else {
            // No free-space query on this platform: a full disk fails the
            // write itself, with the system's error.
            self.checked = self.written + need / 8;
            return Ok(());
        };
        let reserve = self.limits.disk_reserve;
        if free < need.saturating_add(reserve) {
            bail!(
                "trace too large for this runner's disk: its spill has {} MB written and needs {} MB more, \
                 with {} MB free under '{}' ({} MB kept in reserve)",
                (self.written * 8) >> 20,
                need >> 20,
                free >> 20,
                self.dir.display(),
                reserve >> 20
            );
        }
        self.checked = self.written + need / 8;
        Ok(())
    }

    fn push(&mut self, value: Option<f64>) -> Result<()> {
        let bits = match value {
            Some(value) => {
                let bits = value.to_bits();
                ensure!(
                    bits != MISSING_BITS,
                    "a sample collides with the spill's missing marker"
                );
                bits
            }
            None => MISSING_BITS,
        };
        self.ensure_room(1)?;
        self.file.write_all(&bits.to_le_bytes())?;
        self.written += 1;
        Ok(())
    }

    fn finish(self) -> Result<File> {
        Ok(self.file.into_inner().map_err(|error| error.into_error())?)
    }
}

/// Fill `buffer` from `file` at byte `offset`, without a shared cursor.
#[cfg(unix)]
fn read_exact_at(file: &File, buffer: &mut [u8], offset: u64) -> std::io::Result<()> {
    std::os::unix::fs::FileExt::read_exact_at(file, buffer, offset)
}

/// Fill `buffer` from `file` at byte `offset`. Windows' positional read
/// may return short, so it loops; the store never reads through the cursor
/// it moves.
#[cfg(windows)]
fn read_exact_at(file: &File, buffer: &mut [u8], offset: u64) -> std::io::Result<()> {
    use std::os::windows::fs::FileExt;
    let mut done = 0;
    while done < buffer.len() {
        match file.seek_read(&mut buffer[done..], offset + done as u64)? {
            0 => return Err(std::io::ErrorKind::UnexpectedEof.into()),
            read => done += read,
        }
    }
    Ok(())
}

/// Bytes free to this process under `dir`, where the platform can say.
#[cfg(unix)]
fn free_bytes(dir: &Path) -> Result<Option<u64>> {
    let stats = nix::sys::statvfs::statvfs(dir)
        .with_context(|| format!("failed to read free space under '{}'", dir.display()))?;
    // Block counts and the fragment size are u64 on Linux but narrower on
    // other targets, so the conversions stay.
    #[allow(clippy::useless_conversion)]
    let free = u64::from(stats.blocks_available()) * u64::from(stats.fragment_size());
    Ok(Some(free))
}

#[cfg(not(unix))]
fn free_bytes(_dir: &Path) -> Result<Option<u64>> {
    Ok(None)
}

impl TraceStore {
    /// Read an OpenModelica result CSV, applying SPEC_0050's producer-boundary
    /// row rule (see [`RowNormalizer`]) as the rows stream past.
    pub(super) fn from_omc_csv(
        model_name: &str,
        csv_path: &Path,
        spill_dir: &Path,
    ) -> Result<Self> {
        Self::from_omc_csv_with(model_name, csv_path, spill_dir, LIMITS)
    }

    pub(super) fn from_omc_csv_with(
        model_name: &str,
        csv_path: &Path,
        spill_dir: &Path,
        limits: Limits,
    ) -> Result<Self> {
        let file = File::open(csv_path)
            .with_context(|| format!("failed to read '{}'", csv_path.display()))?;
        let mut lines = BufReader::with_capacity(1 << 20, file).lines();
        let Some(header_row) = lines.next().transpose()? else {
            bail!("empty CSV header");
        };
        let headers = parse_csv_row(&header_row);
        let Some(time_index) = headers
            .iter()
            .position(|name| name.eq_ignore_ascii_case("time"))
        else {
            bail!("CSV has no 'time' column");
        };
        let value_indices = (0..headers.len())
            .filter(|index| *index != time_index)
            .collect::<Vec<_>>();
        let names = value_indices
            .iter()
            .map(|index| headers[*index].to_string())
            .collect::<Vec<_>>();
        let mut builder = RowBuilder::new(names.len(), spill_dir, limits)?;
        let mut normalizer = RowNormalizer::default();
        let mut read_any = false;
        for line in lines {
            let line = line.with_context(|| format!("failed to read '{}'", csv_path.display()))?;
            let values = parse_csv_row(&line);
            let Some(time) = values.get(time_index).and_then(|raw| parse_finite_f64(raw)) else {
                continue;
            };
            read_any = true;
            let row = value_indices
                .iter()
                .map(|index| values.get(*index).and_then(|raw| parse_finite_f64(raw)))
                .collect::<Vec<_>>();
            builder.push_kept_row(&mut normalizer, time, &row)?;
        }
        if !read_any {
            bail!("no numeric rows in CSV trace");
        }
        builder.finish(Header::omc(model_name, names))
    }

    /// Read a trace JSON (a serialized [`SimTrace`]) without holding it: each
    /// data column streams into the spill as it is parsed.
    pub(super) fn from_trace_json(path: &Path, spill_dir: &Path) -> Result<Self> {
        let file =
            File::open(path).with_context(|| format!("failed to read '{}'", path.display()))?;
        let mut spill = SpillWriter::new(spill_dir, LIMITS)?;
        let mut deserializer =
            serde_json::Deserializer::from_reader(BufReader::with_capacity(1 << 20, file));
        let parsed = JsonTraceSeed { spill: &mut spill }
            .deserialize(&mut deserializer)
            .and_then(|parsed| deserializer.end().map(|()| parsed))
            .with_context(|| format!("failed to parse trace JSON '{}'", path.display()))?;
        Ok(Self {
            model_name: parsed.header.model_name,
            times: parsed.times,
            names: parsed.header.names,
            variable_meta: parsed.header.variable_meta,
            certification_profile: parsed.header.certification_profile,
            experiment: parsed.header.experiment,
            termination: parsed.header.termination,
            required_channels: parsed.header.required_channels,
            columns: parsed.columns,
            spill: spill.finish()?,
        })
    }

    /// The number of samples of each channel.
    fn column_lens(&self) -> Vec<usize> {
        self.columns
            .iter()
            .map(|segments| segments.iter().map(|segment| segment.len as usize).sum())
            .collect()
    }

    /// The samples of channel `index`.
    fn column(&self, index: usize) -> Result<Vec<Option<f64>>> {
        let segments = &self.columns[index];
        let len = segments.iter().map(|segment| segment.len as usize).sum();
        let mut values = Vec::with_capacity(len);
        for segment in segments {
            self.read_segment(*segment, &mut values)?;
        }
        Ok(values)
    }

    fn read_segment(&self, segment: Segment, values: &mut Vec<Option<f64>>) -> Result<()> {
        const CHUNK: u64 = 1 << 16;
        let mut bytes = vec![0_u8; (segment.len.min(CHUNK) * 8) as usize];
        let mut done = 0;
        while done < segment.len {
            let take = (segment.len - done).min(CHUNK);
            let buffer = &mut bytes[..(take * 8) as usize];
            read_exact_at(&self.spill, buffer, (segment.offset + done) * 8)
                .context("failed to read the trace spill")?;
            values.extend(buffer.as_chunks::<8>().0.iter().map(|&raw| {
                let bits = u64::from_le_bytes(raw);
                (bits != MISSING_BITS).then(|| f64::from_bits(bits))
            }));
            done += take;
        }
        Ok(())
    }

    /// Every requested time has a separate observation. Extra event
    /// samples are retained and must also be finite in every channel.
    pub(super) fn check_finite_grid(
        &self,
        settings: &super::omc_session::OmcSimSettings,
    ) -> Result<()> {
        let mut times = self.times.iter().copied();
        for time in settings.output_grid(self.times.len())? {
            ensure!(
                times.any(|observed| sample_time_match_with_tol(observed, time)),
                "missing nominal OMC sample at {time}"
            );
        }
        for (index, name) in self.names.iter().enumerate() {
            let samples = self.column(index)?;
            ensure!(
                samples.len() == self.times.len()
                    && samples.into_iter().all(|x| x.is_some_and(f64::is_finite)),
                "incomplete OMC channel `{name}`"
            );
        }
        Ok(())
    }

    /// The channels `names` (each must be one of this store's) as a
    /// [`SimTrace`] with the full time grid, every sample, and the metadata
    /// of exactly those channels in the store's order.
    pub(super) fn project(&self, names: &[String]) -> Result<SimTrace> {
        let positions = self
            .names
            .iter()
            .enumerate()
            .map(|(index, name)| (name.as_str(), index))
            .collect::<BTreeMap<_, _>>();
        let mut data = Vec::with_capacity(names.len());
        for name in names {
            let index = *positions
                .get(name.as_str())
                .with_context(|| format!("trace has no channel `{name}`"))?;
            data.push(self.column(index)?);
        }
        let wanted = names
            .iter()
            .map(String::as_str)
            .collect::<std::collections::BTreeSet<_>>();
        let variable_meta = self.variable_meta.as_ref().map(|meta| {
            meta.iter()
                .filter(|entry| wanted.contains(entry.name.as_str()))
                .cloned()
                .collect()
        });
        Ok(SimTrace {
            experiment: self.experiment,
            termination: self.termination.clone(),
            required_channels: missing_required_channels(&self.required_channels, &self.names),
            model_name: self.model_name.clone(),
            times: self.times.clone(),
            names: names.to_vec(),
            data,
            variable_meta,
            certification_profile: self.certification_profile.clone(),
        })
    }

    /// The store with SPEC_0050's row rule applied, or `None` when the rule
    /// drops no row. Rows are read back a block at a time.
    pub(super) fn normalized(&self, spill_dir: &Path) -> Result<Option<Self>> {
        self.normalized_with(spill_dir, LIMITS)
    }

    pub(super) fn normalized_with(&self, spill_dir: &Path, limits: Limits) -> Result<Option<Self>> {
        let lens = self.column_lens();
        ensure!(
            lens.iter().all(|len| *len == self.times.len()),
            "OMC trace data columns are not rectangular"
        );
        if self.times.windows(2).all(|pair| pair[1] >= pair[0]) {
            return Ok(None);
        }
        let mut builder = RowBuilder::new(self.names.len(), spill_dir, limits)?;
        let mut normalizer = RowNormalizer::default();
        let rows_per_block = block_rows(self.names.len(), limits.block_bytes);
        let mut start = 0;
        while start < self.times.len() {
            let end = (start + rows_per_block).min(self.times.len());
            let block = (0..self.names.len())
                .map(|index| self.column_range(index, start, end))
                .collect::<Result<Vec<_>>>()?;
            for row_index in start..end {
                let row = block
                    .iter()
                    .map(|column| column[row_index - start])
                    .collect::<Vec<_>>();
                builder.push_kept_row(&mut normalizer, self.times[row_index], &row)?;
            }
            start = end;
        }
        builder
            .finish(Header {
                model_name: self.model_name.clone(),
                names: self.names.clone(),
                variable_meta: self.variable_meta.clone(),
                certification_profile: self.certification_profile.clone(),
                experiment: self.experiment,
                termination: self.termination.clone(),
                required_channels: self.required_channels.clone(),
            })
            .map(Some)
    }

    /// Samples `start..end` of channel `index`.
    fn column_range(&self, index: usize, start: usize, end: usize) -> Result<Vec<Option<f64>>> {
        let mut values = Vec::with_capacity(end - start);
        let mut position = 0_u64;
        for segment in &self.columns[index] {
            let (from, to) = (position, position + segment.len);
            position = to;
            let (lo, hi) = ((start as u64).max(from), (end as u64).min(to));
            if lo < hi {
                let part = Segment {
                    offset: segment.offset + (lo - from),
                    len: hi - lo,
                };
                self.read_segment(part, &mut values)?;
            }
        }
        Ok(values)
    }

    /// Emit compact [`SimTrace`] JSON one channel at a time. Indentation at
    /// every sample competes with the spill needed to score the same trace.
    pub(super) fn write_trace_json(&self, path: &Path) -> Result<()> {
        crate::msl_tools::common::write_compact_json(path, self)
    }
}

/// Compare a Rumoca trace with its OMC reference, a batch of channels at a
/// time: the verdict [`compare_model_traces`] gives for the whole traces, in
/// memory bounded by [`BATCH_BYTES`] rather than by the traces' size.
///
/// The outer error is a failure to read a spill; the inner one is the
/// comparator's, exactly as the whole comparison returns it.
///
/// [`compare_model_traces`]: rumoca_sim::sim_trace_compare::compare_model_traces
pub(super) fn compare_stored_traces(
    model_name: &str,
    rumoca: &TraceStore,
    omc: &TraceStore,
    omc_tight: Option<&TraceStore>,
    budget: u64,
) -> Result<std::result::Result<ModelDeviationMetric, TraceCompareError>> {
    if rumoca.times.is_empty() || omc.times.is_empty() {
        return Ok(Err(TraceCompareError::MissingTimes));
    }
    let traces = [
        ("Rumoca", Some(rumoca)),
        ("OMC", Some(omc)),
        ("OMC (tight tolerance)", omc_tight),
    ];
    for (label, store) in traces {
        if let Some(store) = store
            && let Err(error) =
                validate_trace_shape(label, &store.times, &store.names, &store.column_lens())
        {
            return Ok(Err(error));
        }
    }
    let rows = |store: &TraceStore| store.times.len() as u64;
    let tight_names = omc_tight
        .map(|tight| {
            tight
                .names
                .iter()
                .map(String::as_str)
                .collect::<std::collections::BTreeSet<_>>()
        })
        .unwrap_or_default();
    let cost = |name: &str| {
        let tight = omc_tight
            .filter(|_| tight_names.contains(name))
            .map_or(0, rows);
        (rows(rumoca) + rows(omc) + tight) * SAMPLE_BYTES_IN_MEMORY
    };
    let batches = match comparison_batches(
        &rumoca.names,
        rumoca.variable_meta.as_deref(),
        &omc.names,
        cost,
        budget,
    ) {
        Ok(batches) => batches,
        Err(error) => return Ok(Err(error)),
    };
    let omc_positions = omc
        .names
        .iter()
        .enumerate()
        .map(|(index, name)| (name.as_str(), index))
        .collect::<BTreeMap<_, _>>();
    let floors = array_group_floors(
        (
            &rumoca.times,
            &rumoca.names,
            rumoca.variable_meta.as_deref(),
        ),
        (&omc.times, &omc.names, omc.variable_meta.as_deref()),
        scoring_window(
            (&rumoca.times, rumoca.experiment),
            (&omc.times, omc.experiment),
        ),
        |name| {
            omc_positions
                .get(name)
                .map(|index| omc.column(*index))
                .transpose()
        },
    )?;
    let mut parts = Vec::with_capacity(batches.len());
    for batch in batches {
        let rumoca_batch = rumoca.project(&batch)?;
        let omc_batch = omc.project(&batch)?;
        let tight_batch = omc_tight
            .map(|tight| {
                let present = batch
                    .iter()
                    .filter(|name| tight_names.contains(name.as_str()))
                    .cloned()
                    .collect::<Vec<_>>();
                tight.project(&present)
            })
            .transpose()?;
        match compare_trace_batch(
            &rumoca_batch,
            &omc_batch,
            tight_batch.as_ref(),
            Some(&floors),
        ) {
            Ok(part) => parts.push(part),
            Err(error) => return Ok(Err(error)),
        }
    }
    Ok(finish_model_comparison(model_name, parts))
}

/// Whether any channel of `reference` has an excursion the comparator would
/// classify ([`reference_excursion_channels`]), read a bounded batch at a time.
pub(super) fn stored_reference_has_excursion(reference: &TraceStore, budget: u64) -> Result<bool> {
    let per_channel = (reference.times.len() as u64).max(1) * SAMPLE_BYTES_IN_MEMORY;
    let batch_len = (budget / per_channel).max(1) as usize;
    for names in reference.names.chunks(batch_len) {
        if !reference_excursion_channels(&reference.project(names)?).is_empty() {
            return Ok(true);
        }
    }
    Ok(false)
}

/// SPEC_0050 at the OMC producer boundary: a row whose time regresses is
/// dropped when it repeats the settled same-instant row before it (a
/// redundant, roundoff-regressed copy of that evidence), and is an error
/// otherwise. The settled row itself is kept unchanged.
#[derive(Default)]
struct RowNormalizer {
    last: Option<(f64, Vec<Option<f64>>)>,
    preceding_row_is_settled: bool,
}

impl RowNormalizer {
    /// Whether to keep the row at `time` with `values`.
    fn keep(&mut self, time: f64, values: &[Option<f64>]) -> Result<bool> {
        let Some((previous_time, previous)) = &self.last else {
            self.last = Some((time, values.to_vec()));
            return Ok(true);
        };
        let previous_time = *previous_time;
        if time < previous_time {
            if self.preceding_row_is_settled
                && sample_time_match_with_tol(previous_time, time)
                && previous.as_slice() == values
            {
                return Ok(false);
            }
            bail!(
                "OMC trace time regressed from {previous_time} to {time} without a proven settled same-instant row"
            );
        }
        self.preceding_row_is_settled = previous_time.to_bits() == time.to_bits();
        self.last = Some((time, values.to_vec()));
        Ok(true)
    }
}

/// The rows of a block of `block_bytes` for `channels` channels (a block holds
/// each sample as an `Option<f64>`).
fn block_rows(channels: usize, block_bytes: usize) -> usize {
    (block_bytes / SAMPLE_BYTES_IN_MEMORY as usize / channels.max(1)).max(1)
}

/// The header of a trace: everything but its time grid and samples.
struct Header {
    model_name: Option<String>,
    names: Vec<String>,
    variable_meta: Option<Vec<SimTraceVariableMeta>>,
    certification_profile: Option<TraceCertificationProfile>,
    experiment: Option<TraceExperiment>,
    termination: Option<TraceTermination>,
    required_channels: Vec<String>,
}

impl Header {
    fn omc(model: &str, names: Vec<String>) -> Self {
        Self {
            model_name: Some(model.to_owned()),
            names,
            variable_meta: None,
            certification_profile: None,
            experiment: None,
            termination: None,
            required_channels: Vec::new(),
        }
    }
}

/// A store built row by row: rows are transposed a block at a time and each
/// block is written channel by channel.
struct RowBuilder {
    spill: SpillWriter,
    times: Vec<f64>,
    block: Vec<Vec<Option<f64>>>,
    block_rows: usize,
    columns: Vec<Vec<Segment>>,
}

impl RowBuilder {
    fn new(channels: usize, spill_dir: &Path, limits: Limits) -> Result<Self> {
        let block_rows = block_rows(channels, limits.block_bytes);
        Ok(Self {
            spill: SpillWriter::new(spill_dir, limits)?,
            times: Vec::new(),
            block: (0..channels)
                .map(|_| Vec::with_capacity(block_rows))
                .collect(),
            block_rows,
            columns: vec![Vec::new(); channels],
        })
    }

    /// Append the row unless `normalizer` drops it.
    fn push_kept_row(
        &mut self,
        normalizer: &mut RowNormalizer,
        time: f64,
        values: &[Option<f64>],
    ) -> Result<()> {
        if normalizer.keep(time, values)? {
            self.push_row(time, values)?;
        }
        Ok(())
    }

    fn push_row(&mut self, time: f64, values: &[Option<f64>]) -> Result<()> {
        self.times.push(time);
        for (column, value) in self.block.iter_mut().zip(values) {
            column.push(*value);
        }
        if self
            .block
            .first()
            .is_some_and(|column| column.len() >= self.block_rows)
        {
            self.flush()?;
        }
        Ok(())
    }

    fn flush(&mut self) -> Result<()> {
        let rows = self.block.first().map_or(0, Vec::len) as u64;
        if rows == 0 {
            return Ok(());
        }
        self.spill.ensure_room(rows * self.block.len() as u64)?;
        for (column, segments) in self.block.iter_mut().zip(&mut self.columns) {
            segments.push(Segment {
                offset: self.spill.written,
                len: rows,
            });
            for value in column.drain(..) {
                self.spill.push(value)?;
            }
        }
        Ok(())
    }

    fn finish(mut self, header: Header) -> Result<TraceStore> {
        self.flush()?;
        Ok(TraceStore {
            model_name: header.model_name,
            times: self.times,
            names: header.names,
            variable_meta: header.variable_meta,
            certification_profile: header.certification_profile,
            experiment: header.experiment,
            termination: header.termination,
            required_channels: header.required_channels,
            columns: self.columns,
            spill: self.spill.finish()?,
        })
    }
}

/// What reading a trace JSON gives besides the spilled samples.
struct ParsedJson {
    header: Header,
    times: Vec<f64>,
    columns: Vec<Vec<Segment>>,
}

/// Reads a serialized [`SimTrace`] as its derived `Deserialize` would, except
/// that `data` streams into the spill.
struct JsonTraceSeed<'a> {
    spill: &'a mut SpillWriter,
}

const SIM_TRACE_FIELDS: &[&str] = &[
    "model_name",
    "times",
    "names",
    "data",
    "variable_meta",
    "certification_profile",
    "experiment",
    "termination",
    "required_channels",
];

impl<'de> DeserializeSeed<'de> for JsonTraceSeed<'_> {
    type Value = ParsedJson;

    fn deserialize<D: Deserializer<'de>>(self, deserializer: D) -> Result<ParsedJson, D::Error> {
        deserializer.deserialize_struct("SimTrace", SIM_TRACE_FIELDS, self)
    }
}

impl<'de> Visitor<'de> for JsonTraceSeed<'_> {
    type Value = ParsedJson;

    fn expecting(&self, formatter: &mut std::fmt::Formatter) -> std::fmt::Result {
        formatter.write_str("struct SimTrace")
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<ParsedJson, A::Error> {
        let mut model_name: Option<Option<String>> = None;
        let mut times: Option<Vec<f64>> = None;
        let mut names: Option<Vec<String>> = None;
        let mut columns: Option<Vec<Vec<Segment>>> = None;
        let mut variable_meta: Option<Option<Vec<SimTraceVariableMeta>>> = None;
        let mut certification_profile: Option<Option<TraceCertificationProfile>> = None;
        let mut experiment: Option<Option<TraceExperiment>> = None;
        let mut termination: Option<Option<TraceTermination>> = None;
        let mut required_channels: Option<Vec<String>> = None;
        while let Some(key) = map.next_key::<String>()? {
            let duplicate = match key.as_str() {
                "model_name" => model_name.replace(map.next_value()?).is_some(),
                "times" => times.replace(map.next_value()?).is_some(),
                "names" => names.replace(map.next_value()?).is_some(),
                "data" => columns
                    .replace(map.next_value_seed(ColumnsSeed {
                        spill: &mut *self.spill,
                    })?)
                    .is_some(),
                "variable_meta" => variable_meta.replace(map.next_value()?).is_some(),
                "certification_profile" => {
                    certification_profile.replace(map.next_value()?).is_some()
                }
                "experiment" => experiment.replace(map.next_value()?).is_some(),
                "termination" => termination.replace(map.next_value()?).is_some(),
                "required_channels" => required_channels.replace(map.next_value()?).is_some(),
                _ => {
                    map.next_value::<IgnoredAny>()?;
                    false
                }
            };
            if duplicate {
                return Err(de::Error::custom(format_args!("duplicate field `{key}`")));
            }
        }
        Ok(ParsedJson {
            header: Header {
                model_name: model_name.unwrap_or_default(),
                names: names.ok_or_else(|| de::Error::missing_field("names"))?,
                variable_meta: variable_meta.unwrap_or_default(),
                certification_profile: certification_profile.unwrap_or_default(),
                experiment: experiment.unwrap_or_default(),
                termination: termination.unwrap_or_default(),
                required_channels: required_channels.unwrap_or_default(),
            },
            times: times.ok_or_else(|| de::Error::missing_field("times"))?,
            columns: columns.ok_or_else(|| de::Error::missing_field("data"))?,
        })
    }
}

/// `data`: a sequence of channels, each streamed into the spill.
struct ColumnsSeed<'a> {
    spill: &'a mut SpillWriter,
}

impl<'de> DeserializeSeed<'de> for ColumnsSeed<'_> {
    type Value = Vec<Vec<Segment>>;

    fn deserialize<D: Deserializer<'de>>(self, deserializer: D) -> Result<Self::Value, D::Error> {
        deserializer.deserialize_seq(self)
    }
}

impl<'de> Visitor<'de> for ColumnsSeed<'_> {
    type Value = Vec<Vec<Segment>>;

    fn expecting(&self, formatter: &mut std::fmt::Formatter) -> std::fmt::Result {
        formatter.write_str("a sequence of data columns")
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Self::Value, A::Error> {
        let mut columns = Vec::new();
        while let Some(segment) = seq.next_element_seed(ColumnSeed {
            spill: &mut *self.spill,
        })? {
            columns.push(vec![segment]);
        }
        Ok(columns)
    }
}

/// One channel's samples, appended to the spill as they are parsed.
struct ColumnSeed<'a> {
    spill: &'a mut SpillWriter,
}

impl<'de> DeserializeSeed<'de> for ColumnSeed<'_> {
    type Value = Segment;

    fn deserialize<D: Deserializer<'de>>(self, deserializer: D) -> Result<Segment, D::Error> {
        deserializer.deserialize_seq(self)
    }
}

impl<'de> Visitor<'de> for ColumnSeed<'_> {
    type Value = Segment;

    fn expecting(&self, formatter: &mut std::fmt::Formatter) -> std::fmt::Result {
        formatter.write_str("a data column")
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Segment, A::Error> {
        let offset = self.spill.written;
        while let Some(value) = seq.next_element::<Option<f64>>()? {
            self.spill.push(value).map_err(de::Error::custom)?;
        }
        Ok(Segment {
            offset,
            len: self.spill.written - offset,
        })
    }
}

/// Serializes exactly as the [`SimTrace`] the store holds does (same fields,
/// order and skips), reading one channel at a time.
impl Serialize for TraceStore {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let fields = 5
            + usize::from(self.certification_profile.is_some())
            + usize::from(self.experiment.is_some())
            + usize::from(self.termination.is_some())
            + usize::from(!self.required_channels.is_empty());
        let mut state = serializer.serialize_struct("SimTrace", fields)?;
        state.serialize_field("model_name", &self.model_name)?;
        state.serialize_field("times", &self.times)?;
        state.serialize_field("names", &self.names)?;
        state.serialize_field("data", &StoredColumns(self))?;
        state.serialize_field("variable_meta", &self.variable_meta)?;
        if let Some(profile) = &self.certification_profile {
            state.serialize_field("certification_profile", profile)?;
        } else {
            state.skip_field("certification_profile")?;
        }
        if let Some(experiment) = &self.experiment {
            state.serialize_field("experiment", experiment)?;
        } else {
            state.skip_field("experiment")?;
        }
        if let Some(termination) = &self.termination {
            state.serialize_field("termination", termination)?;
        } else {
            state.skip_field("termination")?;
        }
        if self.required_channels.is_empty() {
            state.skip_field("required_channels")?;
        } else {
            state.serialize_field("required_channels", &self.required_channels)?;
        }
        state.end()
    }
}

struct StoredColumns<'a>(&'a TraceStore);

impl Serialize for StoredColumns<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut seq = serializer.serialize_seq(Some(self.0.columns.len()))?;
        for index in 0..self.0.columns.len() {
            let column = self.0.column(index).map_err(serde::ser::Error::custom)?;
            seq.serialize_element(&column)?;
        }
        seq.end()
    }
}

/// Where a run's trace spills go: under its results directory.
pub(super) fn spill_dir(paths: &super::MslPaths) -> std::path::PathBuf {
    paths.results_dir.join("trace_spill")
}
