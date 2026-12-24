// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

pub(super) struct Entry<'a> {
    pub key: &'a str,
    pub threads: u32,
}

fn cub_specialization(name: &str) -> Option<&str> {
    let suffix = name.strip_prefix("_ZN3cub")?;
    let version_offset = suffix.find(|c: char| !c.is_ascii_digit())?;
    let length: usize = suffix[..version_offset].parse().ok()?;
    let (version, suffix) = suffix.get(version_offset..)?.split_at_checked(length)?;
    version.starts_with("_V_300403_").then_some(suffix)
}

pub(super) fn entry(name: &str) -> Option<Entry<'_>> {
    for (width, symbol) in [("buffer fill i32", "IiE"), ("buffer fill i64", "IlE")] {
        if ["memtile_value_kernel", "rumoca_fill_value_kernel"]
            .iter()
            .any(|entry| {
                name.split_once(entry)
                    .is_some_and(|(_, signature)| signature.starts_with(symbol))
            })
        {
            return Some(Entry {
                key: width,
                threads: 256,
            });
        }
    }
    for symbol in [
        "init_record_indices_kernel",
        "make_counter_prefix_states_kernel",
        "scatter_counter_prefixes_kernel",
        "writeback_counter_totals_kernel",
        "validate_counter_replay_kernel",
    ] {
        if name.contains(symbol) {
            return Some(Entry {
                key: symbol,
                threads: 256,
            });
        }
    }
    for symbol in ["apply_binned_float_scalar", "apply_binned_float_component"] {
        if name.contains(symbol) {
            return Some(Entry {
                key: symbol,
                threads: 256,
            });
        }
    }
    let cub = cub_specialization(name)?;
    if cub.contains("radix_sort") {
        let threads = [
            ("DeviceRadixSortHistogramKernel", 128),
            ("DeviceRadixSortExclusiveSumKernel", 256),
            ("DeviceRadixSortOnesweepKernel", 384),
            ("DeviceRadixSortSingleTileKernel", 256),
        ]
        .iter()
        .find(|(kernel, _)| cub.contains(kernel))?
        .1;
        return Some(Entry { key: cub, threads });
    }
    let (key, threads) = if (cub.contains("cub_strided_iteratorIKi")
        || cub.contains("RumocaStridedIteratorIKi"))
        && cub.contains("plusIvE")
    {
        if cub.contains("DeviceScanInitKernel") {
            ("strided scan init", 128)
        } else if cub.contains("DeviceScanKernel") && cub.contains("InputValueI") {
            ("strided exclusive scan", 128)
        } else if cub.contains("DeviceScanKernel") {
            ("strided inclusive scan", 128)
        } else {
            return None;
        }
    } else if cub.contains("CounterPrefix") {
        if cub.contains("DeviceScanInitKernel") {
            ("counter scan init", 128)
        } else if cub.contains("DeviceScanKernel") {
            ("counter scan", 128)
        } else {
            return None;
        }
    } else if cub.contains("DeviceCompactInitKernel") && cub.contains("Binned") {
        ("binned init", 128)
    } else if cub.contains("DeviceReduceByKeyKernel") && cub.contains("BinnedAccumulatorAddOp") {
        if cub.contains("FloatToBinnedAccumulator") {
            ("binned scalar", 128)
        } else if cub.contains("ComponentToBinnedAccumulator") {
            ("binned component", 128)
        } else {
            return None;
        }
    } else {
        return None;
    };
    Some(Entry { key, threads })
}
