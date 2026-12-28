use super::*;
use rumoca_mat::level4_write::encode_level4_matrix;

fn text(name: &str, rows: usize, cols: usize, data: &[u8]) -> Vec<u8> {
    assert_eq!(rows * cols, data.len());
    let mut bytes = Vec::new();
    for value in [51, rows, cols, 0, name.len() + 1] {
        bytes.extend(u32::try_from(value).unwrap().to_le_bytes());
    }
    bytes.extend_from_slice(name.as_bytes());
    bytes.push(0);
    bytes.extend_from_slice(data);
    bytes
}

fn fixture(last: f64, index: f64) -> Vec<u8> {
    let class = b"A1\0bt.\0ir1\0na\0\0Tj\0\0re\0\0ac\0\0nt\0\0so\0\0\0r\0\0\0y\0\0\0";
    [
        text("Aclass", 4, 11, class),
        text("name", 4, 4, b"timev\0\0\0p   -v  "),
        encode_level4_matrix(
            "dataInfo",
            4,
            4,
            &[
                0., 2., 1., 2., 1., 2., -2., index, 0., 0., 0., 0., -1., 0., 0., 0.,
            ],
        )
        .unwrap(),
        encode_level4_matrix("data_1", 2, 2, &[0., 1., 5., last]).unwrap(),
        encode_level4_matrix("data_2", 2, 4, &[0., 0.5, 0.5, 1., 0., 4., -6., 8.]).unwrap(),
    ]
    .concat()
}

#[test]
fn parameter_aliases_signed_zero_and_both_event_sides_survive_mat_transport() {
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("signals.mat");
    std::fs::write(&file, fixture(5., -2.)).unwrap();
    let names = ["p", "-v", "v"].map(String::from);
    let trace = TraceStore::from_omc_mat("Test", &file, &names, dir.path()).unwrap();
    assert_eq!(trace.names, names);
    let read = trace.project(&names).unwrap();
    assert_eq!(read.times, [0., 0.5, 0.5, 1.]);
    assert_eq!(read.data[0], [Some(-5.); 4]);
    assert_eq!(read.data[1], [Some(-0.), Some(-4.), Some(6.), Some(-8.)]);
    assert!(read.data[1][0].unwrap().is_sign_negative());
    assert_eq!(read.data[2], [Some(0.), Some(4.), Some(-6.), Some(8.)]);
}

#[test]
fn a_missing_signal_bad_map_or_varying_parameter_cannot_supply_a_trace() {
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("signals.mat");
    for (bytes, name) in [
        (fixture(5., -2.), "missing"),
        (fixture(6., -2.), "p"),
        (fixture(5., -3.), "-v"),
        (fixture(5., 0.), "-v"),
        (fixture(5., -1.5), "-v"),
    ] {
        std::fs::write(&file, bytes).unwrap();
        assert!(TraceStore::from_omc_mat("Test", &file, &[name.to_string()], dir.path()).is_err());
    }
}
