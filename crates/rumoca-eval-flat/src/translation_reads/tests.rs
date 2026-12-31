use std::path::{Path, PathBuf};

use super::*;

/// A scratch directory unique to one test.
fn scratch(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "rumoca-translation-reads-{}-{name}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir).expect("scratch directory");
    dir
}

/// A level 4 MAT file holding `[11 12; 21 22; 31 32]` as `Matrix_A`.
fn write_mat(path: &Path) {
    let mut bytes = Vec::new();
    for value in [0_u32, 3, 2, 0, 9] {
        bytes.extend(value.to_le_bytes());
    }
    bytes.extend(b"Matrix_A\0");
    for value in [11.0_f64, 21.0, 31.0, 12.0, 22.0, 32.0] {
        bytes.extend(value.to_le_bytes());
    }
    std::fs::write(path, bytes).expect("MAT file");
}

fn string(text: &str) -> Value {
    Value::String(text.to_string())
}

#[test]
fn modelica_uris_resolve_against_the_package_directory() {
    let mut roots = ResourceRoots::new();
    roots.insert("Lib", "/libs/Lib 1.0");
    roots.insert("Lib.Sub", "/libs/Lib 1.0/Sub");
    assert_eq!(
        roots.file_name("modelica://Lib/Resources/Data/a%20b.mat"),
        Ok(PathBuf::from("/libs/Lib 1.0/Resources/Data/a b.mat"))
    );
    assert_eq!(
        roots.file_name("MODELICA://Lib.Sub/c.txt"),
        Ok(PathBuf::from("/libs/Lib 1.0/Sub/c.txt"))
    );
    assert_eq!(
        roots.file_name("file:///tmp/x.mat"),
        Ok(PathBuf::from("/tmp/x.mat"))
    );
    assert_eq!(
        roots.file_name("file://localhost/tmp/x.mat"),
        Ok(PathBuf::from("/tmp/x.mat"))
    );
    assert_eq!(
        roots.file_name("data/x.mat"),
        Ok(PathBuf::from("data/x.mat"))
    );
    assert!(roots.file_name("modelica://Other/x").is_err());
    assert!(roots.file_name("modelica://Lib").is_err());
    assert!(roots.file_name("modelica://Lib/%zz").is_err());
}

#[test]
fn catalog_rows_are_identified_by_language_and_entry_point() {
    for read in [
        TranslationRead::FullPathName,
        TranslationRead::ReadLine,
        TranslationRead::ReadMatrixSizes,
        TranslationRead::ReadRealMatrix,
        TranslationRead::StringsCompare,
        TranslationRead::StringsLength,
        TranslationRead::StringsSubstring,
        TranslationRead::Scan(TextScan::Integer),
        TranslationRead::Scan(TextScan::Real),
        TranslationRead::Scan(TextScan::Identifier),
        TranslationRead::Scan(TextScan::String),
        TranslationRead::Scan(TextScan::SkipWhiteSpace),
    ] {
        assert_eq!(
            TranslationRead::from_external("C", read.entry_point()),
            Some(read)
        );
        assert_eq!(
            TranslationRead::from_external("FORTRAN 77", read.entry_point()),
            None
        );
        let outputs = read
            .interface()
            .iter()
            .filter(|argument| matches!(argument, ReadArgument::Output(..)))
            .count();
        let expected = match read {
            TranslationRead::Scan(
                TextScan::Integer | TextScan::Real | TextScan::Identifier | TextScan::String,
            )
            | TranslationRead::ReadLine => 2,
            _ => 1,
        };
        assert_eq!(outputs + usize::from(read.returns().is_some()), expected);
    }
}

#[test]
fn file_mutations_are_never_translation_reads() {
    for symbol in [
        "ModelicaIO_writeRealMatrix",
        "ModelicaInternal_print",
        "ModelicaInternal_mkdir",
        "ModelicaInternal_rmdir",
        "ModelicaInternal_removeFile",
        "ModelicaInternal_rename",
        "ModelicaInternal_copyFile",
    ] {
        assert_eq!(
            TranslationRead::from_external("C", symbol),
            None,
            "{symbol}"
        );
    }
}

#[test]
fn full_path_name_resolves_existing_and_missing_names() {
    use super::resources::path_name_text;
    let dir = scratch("full-path");
    let roots = ResourceRoots::new();
    let existing = dir.join("present.txt");
    std::fs::write(&existing, "x").expect("file");
    // Canonicalization yields a verbatim `\\?\D:\...` path on Windows; the
    // result is its Modelica path name.
    let canonical = std::fs::canonicalize(&existing).expect("canonical path");
    let name = existing.to_string_lossy().into_owned();
    let expected = path_name_text(&canonical);
    assert!(
        !expected.contains('\\') && !expected.starts_with("//?/"),
        "{expected}"
    );
    assert_eq!(
        TranslationRead::FullPathName.evaluate(&[string(&name)], &roots),
        Ok(vec![string(&expected)])
    );
    let cwd = std::env::current_dir().expect("current directory");
    assert_eq!(
        TranslationRead::FullPathName.evaluate(&[string("missing/name/")], &roots),
        Ok(vec![string(&format!(
            "{}/",
            path_name_text(&cwd.join("missing/name"))
        ))])
    );
}

#[test]
fn a_foreign_matrix_destination_has_the_exact_declared_storage() {
    let sizes = TranslationRead::ReadMatrixSizes;
    assert!(sizes.accepts_output_extents(&[], &[2]));
    assert!(!sizes.accepts_output_extents(&[], &[1]));
    let matrix = TranslationRead::ReadRealMatrix;
    let args = [
        string("file.mat"),
        string("A"),
        Value::Integer(3),
        Value::Integer(2),
        Value::Bool(false),
    ];
    assert!(matrix.accepts_output_extents(&args, &[3, 2]));
    assert!(!matrix.accepts_output_extents(&args, &[2, 3]));
    assert!(!matrix.accepts_output_extents(&args, &[6]));
}

#[test]
fn numbered_lines_share_one_snapshot_for_uri_and_full_name_per_translation() {
    let dir = scratch("lines");
    let mut roots = ResourceRoots::new();
    roots.insert("Pkg", &dir);
    std::fs::create_dir_all(dir.join("Resources")).unwrap();
    let file = dir.join("Resources/my data");
    std::fs::write(&file, "é\r\n\nlast").unwrap();
    let uri = string("modelica://Pkg/Resources/my%20data");
    let files = TextFiles::default();
    let full = TranslationRead::FullPathName
        .evaluate_with_files(std::slice::from_ref(&uri), Some((&roots, &files)))
        .unwrap()
        .remove(0);
    let read = |name: &Value, n| {
        TranslationRead::ReadLine
            .evaluate_with_files(&[name.clone(), Value::Integer(n)], Some((&roots, &files)))
    };
    assert_eq!(read(&full, 2), Ok(vec![Value::Bool(false), string("")]));
    std::fs::write(&file, "changed\n").unwrap();
    assert_eq!(read(&uri, 1), Ok(vec![Value::Bool(false), string("é")]));
    assert_eq!(read(&full, 3), Ok(vec![Value::Bool(false), string("last")]));
    assert_eq!(read(&uri, 4), Ok(vec![Value::Bool(true), string("")]));
    for n in [0, -1, i64::from(i32::MAX) + 1] {
        assert!(read(&uri, n).is_err());
    }
    let fresh = |n| TranslationRead::ReadLine.evaluate(&[uri.clone(), Value::Integer(n)], &roots);
    assert_eq!(fresh(1), Ok(vec![Value::Bool(false), string("changed")]));
    assert_eq!(fresh(2), Ok(vec![Value::Bool(true), string("")]));
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn a_pure_expression_cannot_access_files_even_with_a_known_path() {
    let dir = scratch("closed");
    let path = dir.join("m.mat");
    write_mat(&path);
    let file = string(path.to_str().unwrap());
    for (row, args) in [
        (
            TranslationRead::ReadLine,
            vec![file.clone(), Value::Integer(1)],
        ),
        (
            TranslationRead::ReadMatrixSizes,
            vec![file.clone(), string("Matrix_A")],
        ),
        (TranslationRead::FullPathName, vec![file]),
    ] {
        assert!(row.evaluate_with_files(&args, None).is_err());
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn line_inputs_require_a_loaded_package_resource_and_valid_text() {
    let dir = scratch("outside");
    let resources = dir.join("Resources");
    std::fs::create_dir_all(&resources).unwrap();
    let mut roots = ResourceRoots::new();
    roots.insert("Pkg", &dir);
    let outside = dir.join("outside");
    std::fs::write(&outside, "not an input").unwrap();
    std::fs::write(resources.join("nul"), b"a\0b").unwrap();
    std::fs::write(resources.join("binary"), [0xff]).unwrap();
    let read =
        |name: &str| TranslationRead::ReadLine.evaluate(&[string(name), Value::Integer(1)], &roots);
    for name in [
        outside.to_str().unwrap(),
        &format!("file://{}", outside.display()),
        "modelica://Missing/Resources/file",
        "modelica://Pkg/outside",
        "modelica://Pkg/Resources/%2e%2e/outside",
        "modelica://Pkg/Resources",
        "modelica://Pkg/Resources/nul",
        "modelica://Pkg/Resources/binary",
        "modelica://Pkg/Resources/missing",
    ] {
        assert!(read(name).is_err(), "{name}");
    }
    #[cfg(unix)]
    {
        std::os::unix::fs::symlink(&outside, resources.join("link")).unwrap();
        assert!(read("modelica://Pkg/Resources/link").is_err());
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn mat_readers_return_sizes_and_row_major_values() {
    let dir = scratch("mat");
    write_mat(&dir.join("m.mat"));
    let mut roots = ResourceRoots::new();
    roots.insert("Lib", &dir);
    let file = string("modelica://Lib/m.mat");
    assert_eq!(
        TranslationRead::ReadMatrixSizes.evaluate(&[file.clone(), string("Matrix_A")], &roots),
        Ok(vec![Value::Array(vec![
            Value::Integer(3),
            Value::Integer(2)
        ])])
    );
    let row = |values: [f64; 2]| Value::Array(values.map(Value::Real).to_vec());
    assert_eq!(
        TranslationRead::ReadRealMatrix.evaluate(
            &[
                file.clone(),
                string("Matrix_A"),
                Value::Integer(3),
                Value::Integer(2),
                Value::Bool(true),
            ],
            &roots,
        ),
        Ok(vec![Value::Array(vec![
            row([11.0, 12.0]),
            row([21.0, 22.0]),
            row([31.0, 32.0]),
        ])])
    );
    let rows_mismatch = TranslationRead::ReadRealMatrix
        .evaluate(
            &[
                file.clone(),
                string("Matrix_A"),
                Value::Integer(2),
                Value::Integer(2),
                Value::Bool(false),
            ],
            &roots,
        )
        .expect_err("a declared extent that differs from the file fails");
    assert!(rows_mismatch.to_string().contains("Cannot read 2 rows"));
    let missing = TranslationRead::ReadMatrixSizes
        .evaluate(&[file.clone(), string("Matrix_B")], &roots)
        .expect_err("an absent variable fails");
    assert!(missing.to_string().contains("not found"));
    let no_file = TranslationRead::ReadMatrixSizes
        .evaluate(
            &[string("modelica://Lib/absent.mat"), string("Matrix_A")],
            &roots,
        )
        .expect_err("an absent file fails");
    assert!(no_file.to_string().contains("Not possible to open file"));
    let field = TranslationRead::ReadMatrixSizes
        .evaluate(&[file, string("s.Matrix_A")], &roots)
        .expect_err("a struct field path is refused");
    assert!(field.to_string().contains("struct field path"));
}

#[test]
fn operands_outside_the_interface_are_mismatches() {
    let roots = ResourceRoots::new();
    assert_eq!(
        TranslationRead::ReadMatrixSizes.evaluate(&[string("a")], &roots),
        Err(TranslationReadError::OperandMismatch {
            read: TranslationRead::ReadMatrixSizes
        })
    );
    let message = TranslationReadError::OperandMismatch {
        read: TranslationRead::FullPathName,
    }
    .to_string();
    assert!(message.contains("ModelicaInternal_fullPathName"));
}

/// The ordinal `ModelicaStrings_compare` returns for two strings.
fn compared(
    left: &str,
    right: &str,
    case_sensitive: bool,
) -> Result<Vec<Value>, TranslationReadError> {
    TranslationRead::StringsCompare.evaluate(
        &[string(left), string(right), Value::Bool(case_sensitive)],
        &ResourceRoots::new(),
    )
}

#[test]
fn string_comparison_orders_bytes_as_strcmp_does() {
    let ordinal = |value: i64| Ok(vec![Value::Integer(value)]);
    assert_eq!(compared("CO2", "CO2", true), ordinal(2));
    assert_eq!(compared("", "", true), ordinal(2));
    assert_eq!(compared("CO", "CO2", true), ordinal(1));
    assert_eq!(compared("N2", "CO2", true), ordinal(3));
    // Upper-case letters sort before lower-case ones unless case is ignored.
    assert_eq!(compared("CO2", "co2", true), ordinal(1));
    assert_eq!(compared("CO2", "co2", false), ordinal(2));
    assert_eq!(compared("b", "A", false), ordinal(3));
    // A byte above 127 is unsigned and is not folded.
    assert_eq!(compared("é", "z", true), ordinal(3));
    assert_eq!(compared("É", "é", false), ordinal(1));
    assert_eq!(
        TranslationRead::StringsCompare.returns(),
        Some(ReadElement::Enumeration(&["Less", "Equal", "Greater"]))
    );
}

#[test]
fn text_scanners_return_byte_positions_and_original_spelling() {
    use TextScan::{Identifier, String as Quoted};
    for (kind, source, start, next, text) in [
        (Identifier, "é A9_z[", 3, 8, "A9_z"),
        (Identifier, " _abc", 1, 1, ""),
        (Identifier, " é", 3, 3, ""),
        (Identifier, "a\0b", 1, 2, "a"),
        (Quoted, " \"é\"", 1, 6, "é"),
        (Quoted, r#" "a\"b","#, 1, 8, r#"a\"b"#),
        (Quoted, " \"\"", 1, 1, ""),
        (Quoted, "  \"abc", 2, 2, ""),
    ] {
        let result = TranslationRead::Scan(kind)
            .evaluate_with_files(&[string(source), Value::Integer(start)], None);
        assert_eq!(
            result,
            Ok(vec![Value::Integer(next), string(text)]),
            "{source:?}"
        );
    }
}

#[test]
fn real_scanner_preserves_c_output_order_and_rounds_to_binary64() {
    let scan = |s, unsigned| {
        TranslationRead::Scan(TextScan::Real)
            .evaluate_with_files(&[string(s), Value::Integer(1), Value::Bool(unsigned)], None)
    };
    for (source, unsigned, next, expected) in [
        (" -1.5E-2;", false, 9, -0.015_f64),
        (" +4", true, 1, 0.0),
        (" 1e+", false, 1, 0.0),
        ("-0.", false, 4, -0.0),
        (".25\0e3", false, 4, 0.25),
        ("5e-324", false, 7, f64::from_bits(1)),
        ("9007199254740993", true, 17, 9007199254740992.0),
        ("1.7976931348623157e308", false, 23, f64::MAX),
    ] {
        let result = scan(source, unsigned).unwrap();
        let [Value::Integer(index), Value::Real(value)] = result.as_slice() else {
            panic!("{source}: unexpected output {result:?}");
        };
        assert_eq!(*index, next, "{source}");
        assert_eq!(value.to_bits(), expected.to_bits(), "{source}");
    }
    assert!(scan("1.7976931348623159e308", false).is_err());
}

#[test]
fn integer_scanner_consumes_a_complete_token_or_nothing() {
    let roots = ResourceRoots::new();
    let scan = |s: &str, start, unsigned| {
        TranslationRead::Scan(TextScan::Integer).evaluate(
            &[string(s), Value::Integer(start), Value::Bool(unsigned)],
            &roots,
        )
    };
    for (text, start, unsigned, next, number) in [
        ("é \t-42,", 3, false, 8, -42),
        ("  +4", 1, false, 5, 4),
        ("  +4", 1, true, 1, 0),
        ("43\0.4", 1, true, 3, 43),
        ("1 -3e", 2, false, 2, 0),
        ("  53.4", 1, false, 1, 0),
        ("42E+", 1, false, 1, 0),
        ("1", 2, false, 2, 0),
        ("", 1, false, 1, 0),
        ("2147483647", 1, true, 11, 2147483647),
        ("-2147483648", 1, false, 12, -2147483648),
    ] {
        assert_eq!(
            scan(text, start, unsigned),
            Ok(vec![Value::Integer(next), Value::Integer(number)]),
            "{text:?}"
        );
    }
    for (text, next) in [("0".repeat(99), 100), ("0".repeat(100), 1)] {
        assert_eq!(
            scan(&text, 1, false),
            Ok(vec![Value::Integer(next), Value::Integer(0)])
        );
    }
    for (text, start) in [("4", 0), ("4", 3), ("2147483648", 1), ("-2147483649", 1)] {
        assert!(scan(text, start, false).is_err());
    }
    assert_eq!(
        TranslationRead::Scan(TextScan::SkipWhiteSpace)
            .evaluate(&[string("\t\n\x0b\x0c\r \0"), Value::Integer(1)], &roots),
        Ok(vec![Value::Integer(7)])
    );
}

#[test]
fn substring_uses_inclusive_byte_positions_and_the_foreign_index_corrections() {
    let roots = ResourceRoots::new();
    let read = TranslationRead::StringsSubstring;
    let slice = |s: &str, first, last| {
        read.evaluate(
            &[string(s), Value::Integer(first), Value::Integer(last)],
            &roots,
        )
    };
    for (text, first, last, expected) in [
        ("Dy01", 2, 2, "y"),
        ("Dy01", 3, 9, "01"),
        ("Dy01", -2, 2, "Dy"),
        ("Dy01", 0, -1, "D"),
        ("Dy01", 2, -3, "y"),
        ("Dy01", 2, 1, ""),
        ("Dy01", 1, 0, ""),
        ("Dy01", 5, -1, ""),
        ("", 0, -1, ""),
        ("aéΩ", 2, 3, "é"),
        ("aéΩ", 4, 5, "Ω"),
        ("aéΩ", 3, 2, ""),
    ] {
        assert_eq!(slice(text, first, last), Ok(vec![string(expected)]));
    }
    assert!(matches!(
        slice("aé", 2, 2),
        Err(TranslationReadError::Failure { .. })
    ));
    assert!(matches!(
        slice("é", 2, 2),
        Err(TranslationReadError::Failure { .. })
    ));
    assert_eq!(
        slice("abc", i64::MAX, 1),
        Err(TranslationReadError::OperandMismatch { read })
    );
    assert_eq!(
        read.evaluate(&[string("x"), Value::Integer(1)], &roots),
        Err(TranslationReadError::OperandMismatch { read })
    );
}

#[test]
fn string_length_counts_bytes_as_strlen_does() {
    let roots = ResourceRoots::new();
    let length = |text: &str| TranslationRead::StringsLength.evaluate(&[string(text)], &roots);
    assert_eq!(length(""), Ok(vec![Value::Integer(0)]));
    assert_eq!(length("CO2"), Ok(vec![Value::Integer(3)]));
    assert_eq!(length("é"), Ok(vec![Value::Integer(2)]));
    assert_eq!(
        TranslationRead::StringsLength.evaluate(&[Value::Integer(3)], &roots),
        Err(TranslationReadError::OperandMismatch {
            read: TranslationRead::StringsLength
        })
    );
    assert_eq!(
        TranslationRead::StringsCompare.evaluate(&[string("a"), string("b")], &roots),
        Err(TranslationReadError::OperandMismatch {
            read: TranslationRead::StringsCompare
        })
    );
}

#[test]
fn verbatim_windows_prefixes_map_back_to_user_path_forms() {
    use super::resources::strip_verbatim_prefix;
    assert_eq!(
        strip_verbatim_prefix("//?/D:/dir/file".into()),
        "D:/dir/file"
    );
    assert_eq!(
        strip_verbatim_prefix("//?/UNC/host/share/x".into()),
        "//host/share/x"
    );
    assert_eq!(strip_verbatim_prefix("/usr/lib".into()), "/usr/lib");
    assert_eq!(strip_verbatim_prefix("D:/dir".into()), "D:/dir");
}
