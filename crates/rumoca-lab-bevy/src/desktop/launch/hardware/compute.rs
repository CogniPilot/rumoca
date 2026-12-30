//! Small portable probes complement actual scene timings. Report end-to-end
//! wall time per dispatch, including submission and completion, on this device.
mod device;
mod double;
use super::{HARDWARE as H, inventory::size};
use bevy::render::renderer::{RenderDevice, RenderQueue};
use device::Device;
pub(super) use rumoca_lab::timing::probes::Observation;
use rumoca_lab::timing::probes::{Dispatch, TRANSFERS, cases, reference};

fn sample(gpu: &Device, data: &[u8], index: usize, case: &Dispatch) -> Option<Observation> {
    let transfer = &data[..case.row.bytes];
    let run = || match case.row.kind.as_str() {
        "upload" => gpu.upload(transfer),
        "readback" => gpu.transfer(transfer),
        _ => gpu.run(case),
    };
    if case.outputs > 0 {
        gpu.configure(index, case)?;
    }
    run()?;
    let error = if case.outputs > 0 {
        gpu.error(index, case)?
    } else {
        0.
    };
    let mut times = [[0.; 2]; H.samples];
    for time in &mut times {
        *time = run()?;
    }
    case.measured(&times, error)
}

pub(super) fn measure(device: Option<(RenderDevice, RenderQueue)>) -> Vec<Observation> {
    let Some((device, queue)) = device else {
        return Vec::new();
    };
    let Some(gpu) = Device::new(device, queue, u64::from(*TRANSFERS.last().unwrap())) else {
        return Vec::new();
    };
    let Some(input) = reference(0) else {
        return Vec::new();
    };
    let data = input
        .as_flattened()
        .repeat(*TRANSFERS.last().unwrap() as usize / 1024);
    cases()
        .iter()
        .chain(double::cases())
        .enumerate()
        .filter_map(|(i, job)| sample(&gpu, &data, i, job))
        .collect()
}

pub(super) fn details(rows: &[Observation]) -> Vec<String> {
    if rows.is_empty() {
        return vec![H.unavailable.into()];
    }
    let mut lines = vec![format!(
        "{} · {} · {} / {} / {}",
        H.transfers, H.size, H.host, H.total, H.jitter
    )];
    for row in rows.iter().filter(|row| row.threads == 0) {
        let label = if row.kind == "upload" {
            H.upload
        } else {
            H.readback
        };
        lines.push(format!(
            "{label} · {} · {:.3} / {:.3} / {:.3} {}",
            size(row.bytes),
            row.host_ms,
            row.ready_ms,
            row.p95_ms,
            H.units
        ));
    }
    lines.push(format!(
        "{} · {} · {} / {} · {} · {} / {}",
        H.kernels, H.size, H.layout, H.lanes, H.steps, H.total, H.jitter
    ));
    for row in rows.iter().filter(|row| row.kind == "compute") {
        lines.push(format!(
            "{} × {} · f{} · {} / {} · {} · {:.3} / {:.3} {}",
            size(row.bytes),
            row.stride,
            row.precision,
            row.threads,
            row.lanes,
            row.iterations,
            row.ready_ms,
            row.p95_ms,
            H.units
        ));
    }
    append_arithmetic(&mut lines, rows);
    lines
}

fn append_arithmetic(lines: &mut Vec<String>, rows: &[Observation]) {
    lines.push(format!(
        "{} · {} · {} / {} · {}",
        H.size, H.layout, H.total, H.jitter, H.checked
    ));
    for row in rows
        .iter()
        .filter(|row| row.threads > 0 && row.kind != "compute" && row.kind != "matmul")
    {
        let kind = match row.kind.as_str() {
            "reduce" => H.tree_reduction,
            "atomic" => H.atomic_reduction,
            other => other,
        };
        lines.push(format!(
            "{kind} · {} / {} / {} · {:.3} / {:.3} {} · {:.1e}",
            size(row.bytes),
            if row.precision == 0 {
                H.size.to_owned()
            } else {
                format!("f{}", row.precision)
            },
            row.threads,
            row.ready_ms,
            row.p95_ms,
            H.units,
            row.error
        ));
    }
    lines.push(format!(
        "{} · {} / {} / {} · {} / {}",
        H.matmul, H.precision, H.layout, H.tile, H.total, H.jitter
    ));
    for row in rows.iter().filter(|row| row.kind == "matmul") {
        lines.push(format!(
            "{}² · f{} / {} / {} · {:.3} / {:.3} {}",
            row.side, row.precision, row.threads, row.tile, row.ready_ms, row.p95_ms, H.units
        ));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[cfg(feature = "gpu-validation")]
    use bevy::render::{
        renderer::initialize_renderer,
        settings::{Backends, WgpuSettings},
    };

    #[test]
    fn dispatch_reports_medians_per_element_and_rejects_unavailable_times() {
        let job = cases()
            .iter()
            .find(|job| job.row.kind == "compute" && job.outputs == 64)
            .unwrap();
        let result = job
            .measured(&[[2., 3.], [3., 4.], [1., 2.], [10., 11.], [0.5, 1.5]], 0.)
            .unwrap();
        assert_eq!(
            [result.host_ms, result.ready_ms, result.p95_ms],
            [2., 3., 11.]
        );
        assert_eq!(result.ns, 3e6 / 64.);
        assert!(job.measured(&[], 0.).is_none());
        assert!(measure(None).is_empty());
    }

    #[cfg(feature = "gpu-validation")]
    #[test]
    fn portable_sweep_checks_every_supported_layout_and_transfer() {
        let settings = WgpuSettings::default();
        let adapter = bevy::tasks::block_on(initialize_renderer(
            settings.backends.unwrap_or(Backends::PRIMARY),
            None,
            &settings,
        ));
        let count = cases()
            .iter()
            .chain(double::cases())
            .filter(|case| device::supported(&adapter.0, case))
            .count();
        let results = measure(Some((adapter.0, adapter.1)));
        println!("{}", serde_json::to_string(&results).unwrap());
        assert_eq!(results.len(), count);
        assert!(
            results
                .iter()
                .all(|r| r.ready_ms >= r.host_ms && r.host_ms > 0. && r.ns.is_finite())
        );
    }
}
