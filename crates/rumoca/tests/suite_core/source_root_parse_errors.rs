//! A library file that does not parse is reported by its file and the token
//! that failed, when it is loaded through a source root.

use rumoca::Compiler;

#[test]
fn a_source_root_parse_error_names_the_file_and_the_token() {
    let temp = tempfile::tempdir().expect("tempdir");
    let lib = temp.path().join("lib");
    std::fs::create_dir_all(lib.join("P")).expect("mkdir");
    std::fs::write(
        lib.join("P").join("package.mo"),
        "package P\n  function outer\n    input Real x;\n    output Real y;\n  algorithm\n    y := x;\n  end outer;\n  function Matrix\n    input Real x;\n    output Real y;\n  algorithm\n    y := x;\n  end Matrix;\nend P;\n",
    )
    .expect("write package");
    let error = Compiler::new()
        .model("U")
        .source_root(lib.to_str().expect("UTF-8 path"))
        .compile_str("model U\n  Real z = P.Matrix(time);\nend U;\n", "U.mo")
        .err()
        .map(|error| format!("{error:?}"))
        .expect("the library does not parse");
    assert!(
        error.contains("package.mo") && error.contains("`outer`"),
        "{error}"
    );
}

/// One file, its package declaring a function named with a keyword: asking
/// for a class of that package reports the parse error, not only that the
/// package has no such class.
#[test]
fn a_class_lost_to_a_parse_error_reports_the_parse_error() {
    let source = "package P\n  function outer\n    input Real x;\n    output Real y;\n  algorithm\n    y := x;\n  end outer;\n  model Matrix\n    Real z = time;\n  end Matrix;\nend P;\n";
    let error = Compiler::new()
        .model("P.Matrix")
        .compile_str(source, "M.mo")
        .err()
        .map(|error| format!("{error:?}"))
        .expect("the file does not parse");
    assert!(error.contains("`outer`"), "{error}");
}

/// A mistyped model name is refused as missing, not led by the parse error of
/// a file that could not have declared it: package `P` cannot hold `Q.Matrix`.
#[test]
fn a_mistyped_name_is_not_led_by_an_unrelated_parse_error() {
    let source = "package P\n  function outer\n    input Real x;\n    output Real y;\n  algorithm\n    y := x;\n  end outer;\n  model Matrix\n    Real z = time;\n  end Matrix;\nend P;\n";
    let error = Compiler::new()
        .model("Q.Matrix")
        .compile_str(source, "M.mo")
        .err()
        .map(|error| format!("{error:?}"))
        .expect("Q.Matrix does not exist");
    assert!(error.contains("Q.Matrix"), "{error}");
    assert!(!error.contains("`outer`"), "{error}");
}
