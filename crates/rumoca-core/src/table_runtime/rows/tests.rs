use super::*;
use crate::table_runtime::TableQuantity;

fn table() -> ExternalTableData {
    ExternalTableData {
        id: 1,
        data: vec![
            vec![0.0, 1.0, 2.0],
            vec![1.0, 4.0, 6.0],
            vec![2.0, 3.0, 9.0],
            vec![4.0, 1.0, 12.0],
        ]
        .into(),
        columns: vec![2, 3],
        smoothness: 2,
        extrapolation: 2,
        ..Default::default()
    }
}

fn read(table: &ExternalTableData, quantity: TableQuantity) -> Result<f64, TableRuntimeError> {
    quantity.evaluate(table.id as f64, 1.0, 1.0, std::slice::from_ref(table))
}

#[test]
fn all_quantities_share_only_the_requested_physical_column() {
    let mut original = table();
    assert!(original.data.0.columns.get().is_none());
    assert_eq!(read(&original, TableQuantity::Value), Ok(4.0));
    let columns = original.data.0.columns.get().unwrap();
    let selected = columns[1].get().unwrap().as_ref();
    let copy = original.clone();
    for quantity in [TableQuantity::Slope, TableQuantity::Curvature] {
        read(&copy, quantity).unwrap();
        assert!(std::ptr::eq(selected, copy.akima_column(1).unwrap()));
    }
    assert!(columns[0].get().is_none());
    assert!(columns[2].get().is_none());
    original.columns.swap(0, 1);
    assert_eq!(read(&original, TableQuantity::Value), Ok(6.0));
    assert_eq!(read(&copy, TableQuantity::Value), Ok(4.0));
}

#[test]
fn editing_shared_and_unique_rows_invalidates_only_the_edited_table() {
    let original = table();
    assert_eq!(read(&original, TableQuantity::Value), Ok(4.0));
    let mut edited = original.clone();
    for sample in [8.0, -2.0] {
        edited.data[1][1] = sample;
        assert!(edited.data.0.columns.get().is_none());
        assert_eq!(read(&edited, TableQuantity::Value), Ok(sample));
        assert_eq!(read(&original, TableQuantity::Value), Ok(4.0));
    }
    edited.data = original.data.clone();
    assert_eq!(read(&edited, TableQuantity::Value), Ok(4.0));
}

#[test]
fn a_bad_row_outside_the_active_interval_fails_with_the_current_table_id() {
    let mut malformed = table();
    malformed.data[3].truncate(1);
    for id in [1, 42] {
        malformed.id = id;
        assert!(matches!(
            read(&malformed, TableQuantity::Value),
            Err(TableRuntimeError::InvalidDataShape { table_id, .. }) if table_id == id
        ));
    }
    malformed.data[3].push(1.0);
    assert_eq!(read(&malformed, TableQuantity::Value), Ok(4.0));
}

#[test]
fn wire_rows_remain_plain_values_and_rebuild_their_own_columns() {
    let original = table();
    let bytes = bincode::serialize(&*original.data).unwrap();
    let json = serde_json::to_value(&*original.data).unwrap();
    read(&original, TableQuantity::Slope).unwrap();
    assert_eq!(bincode::serialize(&original.data).unwrap(), bytes);
    assert_eq!(serde_json::to_value(&original.data).unwrap(), json);
    for data in [
        bincode::deserialize(&bytes).unwrap(),
        serde_json::from_value(json).unwrap(),
    ] {
        let replay = ExternalTableData {
            data,
            ..original.clone()
        };
        assert!(replay.data.0.columns.get().is_none());
        assert_eq!(
            read(&replay, TableQuantity::Slope),
            read(&original, TableQuantity::Slope)
        );
    }
}
