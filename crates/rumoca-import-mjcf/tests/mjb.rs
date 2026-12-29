// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use rumoca_import_mjcf::mjb::Model;

fn empty_mjb() -> Vec<u8> {
    let mut data: Vec<_> = [54321i32, 8, 98, 3017000, 485]
        .into_iter()
        .flat_map(i32::to_le_bytes)
        .collect();
    data.resize(20 + 98 * 8, 0);
    data[796..804].copy_from_slice(&63i64.to_le_bytes());
    data.extend(0.01f64.to_le_bytes());
    data.resize(1799, 0);
    data
}

#[test]
fn malformed_files_fail_before_table_extraction() {
    let mut data = empty_mjb();
    assert_eq!(Model::read(&data).unwrap().step, 0.01);
    for end in [0, 19, 20, 797, 804, 1107, 1740, 1798] {
        assert!(Model::read(&data[..end]).is_err());
    }
    for offset in [0, 4, 8, 12, 16, 20, 796] {
        data[offset] ^= 1;
        assert!(Model::read(&data).is_err());
        data[offset] ^= 1;
    }
    data.push(0);
    assert!(Model::read(&data).is_err());
    data.pop();
    for n in [-1, i64::MAX] {
        data[20..28].copy_from_slice(&n.to_le_bytes());
        assert!(Model::read(&data).is_err());
    }
}
