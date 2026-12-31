//! Cataloged foreign file readers at translation (MLS 3.7 §12.9, §13.5;
//! SPEC_0040 FLAT-C06).
//!
//! `Modelica.Utilities.Examples.ReadRealMatrixFromFile` sizes a matrix from
//! `ModelicaIO_readMatrixSizes` and fills it from `ModelicaIO_readRealMatrix`,
//! both reading a MAT file named by a `modelica://` URI that
//! `ModelicaInternal_fullPathName` resolves. Their String operands exist only
//! at translation, so the readers execute there: the URI names the resource
//! under the loaded package's directory, and the matrix becomes a literal.

use std::path::PathBuf;

use rumoca::Compiler;
use rumoca_core::{Expression, Statement};
use rumoca_sim::{SimExecutionPolicy, SimOptions, simulate_dae, simulate_dae_with_diagnostics};

const PACKAGE: &str = r#"
package Lib
  impure function fullPathName
    input String name;
    output String fullName;
  external "C" fullName = ModelicaInternal_fullPathName(name);
  end fullPathName;
  function loadResource
    input String uri;
    output String fileReference;
  algorithm
    fileReference := fullPathName(uri);
  end loadResource;
  impure function readMatrixSize
    input String fileName;
    input String matrixName;
    output Integer dim[2];
  external "C" ModelicaIO_readMatrixSizes(fileName, matrixName, dim);
  end readMatrixSize;
  impure function readRealMatrix
    input String fileName;
    input String matrixName;
    input Integer nrow;
    input Integer ncol;
    input Boolean verboseRead = true;
    output Real matrix[nrow, ncol];
  external "C" ModelicaIO_readRealMatrix(fileName, matrixName, matrix,
    size(matrix, 1), size(matrix, 2), verboseRead);
  end readRealMatrix;
  impure function fetch
    input String path;
    input Integer index;
    output String text;
    output Boolean eof;
    external "C" text = ModelicaInternal_readLine(path,index,eof);
  end fetch;
  pure function scan
    input String text;
    input Integer first;
    input Boolean unsigned = false;
    output Integer next;
    output Integer value;
    external "C" ModelicaStrings_scanInteger(text,first,unsigned,next,value);
  end scan;
  function parse
    input String lines[:];
    input Integer count;
    output Integer words[count,2];
  protected
    Integer next;
  algorithm
    for i in 1:count loop
      (next,words[i,1]) := scan(lines[i],1);
      assert(next>1,"missing first word");
      (next,words[i,2]) := scan(lines[i],next);
    end for;
  end parse;
  function decode
    input String path;
    input Integer count;
    output Integer words[count,2];
  protected
    String line;
    Boolean eof;
    String lines[count];
  algorithm
    for i in 1:count loop
      lines[i] := fetch(path,i);
    end for;
    words := parse(lines,count);
    (line,eof) := fetch(path,count+1);
    assert(eof and line=="","unexpected extra row");
    (line,eof) := fetch(path,1);
    assert(not eof and line=="6 2","first row changed");
  end decode;
  model ReadWords
    parameter String file = loadResource("modelica://Lib/Resources/words%20here.txt");
    parameter Integer rows = 2;
    final parameter Integer words[rows,2] = decode(file,rows);
    Real y = 1000*words[1,1]+100*words[1,2]+10*words[2,1]+words[2,2];
  end ReadWords;
  model Store
    parameter String file=loadResource("modelica://Lib/Resources/a.txt");
    parameter Integer rows=2;
    parameter String lines[rows] = {fetch(file,i) for i in 1:rows};
    Integer data[rows,2](each start=0,each fixed=true);
    Integer selected[2](each start=0,each fixed=true);
  algorithm
    if initial() then
      data := parse(lines,rows);
    end if;
    if time>=0.5 then
      data[2,1:2] := {7,8};
    end if;
    selected := data[2,1:2];
  end Store;
  model FixedRows
    parameter String lines[2]={"6 2","1 4"};
    Integer data[2,2](each start=0,each fixed=true);
  algorithm
    if initial() then
      data := parse(lines,2);
    end if;
  end FixedRows;
  model Stores
    Store a(file=loadResource("modelica://Lib/Resources/a.txt"));
    Store b(file=loadResource("modelica://Lib/Resources/b.txt"));
  end Stores;
  model ReadMatrix
    parameter String file = loadResource("modelica://Lib/Resources/m.mat");
    final parameter Integer dim[2] = readMatrixSize(file, "Matrix_A");
    final parameter Real A[:, :] = readRealMatrix(file, "Matrix_A", dim[1], dim[2]);
    Real x(start = 1, fixed = true);
    Real n = 10*size(A, 1) + size(A, 2);
  equation
    der(x) = -(A[3, 2] - A[1, 1] - 20)*x;
  end ReadMatrix;
  package Data
    constant Integer offset = 0;
  end Data;
  model ReadNested
    parameter String file = loadResource("modelica://Lib.Data/m.mat");
    final parameter Integer dim[2] = readMatrixSize(file, "Matrix_A");
    final parameter Real A[:, :] = readRealMatrix(file, "Matrix_A", dim[1], dim[2]);
    Real n = 10*size(A, 1) + size(A, 2) + Data.offset;
  end ReadNested;
  model ReadThroughComprehension
    final parameter String files[2] =
      {loadResource("modelica://Lib/Resources/m.mat") for i in 1:2};
    final parameter Integer dim[2] = readMatrixSize(files[2], "Matrix_A");
    final parameter Real A[:, :] = readRealMatrix(files[2], "Matrix_A", dim[1], dim[2]);
    Real n = 10*size(A, 1) + size(A, 2);
  end ReadThroughComprehension;
  model MissingVariable
    parameter String file = loadResource("modelica://Lib/Resources/m.mat");
    final parameter Integer dim[2] = readMatrixSize(file, "Matrix_B");
    Real x[dim[1]](each start = 1, each fixed = true);
  equation
    der(x) = -x;
  end MissingVariable;
end Lib;
"#;

/// `Lib/package.mo` and the level 4 MAT files `Lib/Resources/m.mat` and
/// `Lib/Data/m.mat` (the resource directory of `Lib.Data`) holding
/// `Matrix_A = [11 12; 21 22; 31 32]`.
fn library(name: &str) -> PathBuf {
    let root = std::env::temp_dir().join(format!(
        "rumoca-translation-file-reads-{}-{name}",
        std::process::id()
    ));
    let resources = root.join("Lib").join("Resources");
    std::fs::create_dir_all(&resources).expect("library directory");
    std::fs::write(root.join("Lib").join("package.mo"), PACKAGE).expect("package file");
    let mut bytes = Vec::new();
    for value in [0_u32, 3, 2, 0, 9] {
        bytes.extend(value.to_le_bytes());
    }
    bytes.extend(b"Matrix_A\0");
    for value in [11.0_f64, 21.0, 31.0, 12.0, 22.0, 32.0] {
        bytes.extend(value.to_le_bytes());
    }
    std::fs::write(resources.join("m.mat"), &bytes).expect("MAT file");
    let data = root.join("Lib").join("Data");
    std::fs::create_dir_all(&data).expect("nested package directory");
    std::fs::write(data.join("m.mat"), bytes).expect("MAT file");
    root.join("Lib").join("package.mo")
}

#[test]
fn a_parameter_reader_can_select_text_or_both_outputs_of_a_numbered_line() {
    let package = library("words");
    let path = package.parent().unwrap().join("Resources/words here.txt");
    std::fs::write(&path, "6 2\r\n1\t4").unwrap();
    let compiled = Compiler::new()
        .model("Lib.ReadWords")
        .compile_file(&package.to_string_lossy())
        .unwrap_or_else(|error| panic!("ReadWords compiles: {error:?}"));
    std::fs::remove_file(path).unwrap();
    let result = simulate_dae(&compiled.dae, &SimOptions::default()).expect("ReadWords simulates");
    let y = result.names.iter().position(|n| n == "y").unwrap();
    assert_eq!(result.data[y].last(), Some(&6214.));
}

#[test]
fn parameter_reader_scans_named_fields_into_record_members() {
    let path =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/ParameterFields/package.mo");
    let compiled = Compiler::new()
        .model("ParameterFields.Data")
        .compile_file(&path.to_string_lossy())
        .expect("evaluate both named parameters");
    let options = SimOptions {
        t_end: 1.,
        dt: Some(0.125),
        ..SimOptions::default()
    };
    let result = simulate_dae(&compiled.dae, &options).unwrap();
    let y = result.names.iter().position(|n| n == "y").unwrap();
    assert!((result.data[y][0] + 0.015).abs() < 1e-12);
    assert!((result.data[y].last().unwrap() - 2.285).abs() < 1e-12);
}

#[test]
fn a_text_array_can_be_the_only_fixed_input_of_an_initializer() {
    let compiled = Compiler::new()
        .model("Lib.FixedRows")
        .compile_str(PACKAGE, "Lib.mo")
        .unwrap();
    let result = simulate_dae(&compiled.dae, &SimOptions::default()).unwrap();
    for (name, expected) in [
        ("data[1,1]", 6.),
        ("data[1,2]", 2.),
        ("data[2,1]", 1.),
        ("data[2,2]", 4.),
    ] {
        let column = result.names.iter().position(|n| n == name).unwrap();
        assert_eq!(result.data[column].first(), Some(&expected), "{name}");
    }
}

#[test]
fn fixed_text_initializes_each_array_once_and_preserves_later_discrete_writes() {
    let package = library("stores");
    let resources = package.parent().unwrap().join("Resources");
    std::fs::write(resources.join("a.txt"), "6 2\n1 4").unwrap();
    std::fs::write(resources.join("b.txt"), "6 2\n5 3\n").unwrap();
    let compiled = Compiler::new()
        .model("Lib.Stores")
        .compile_file(&package.to_string_lossy())
        .unwrap_or_else(|error| panic!("Stores compiles: {error:?}"));
    for execution_policy in [
        SimExecutionPolicy::Interpreter,
        SimExecutionPolicy::NativeRequired,
    ] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                execution_policy,
                t_end: 1.,
                dt: Some(0.125),
                ..SimOptions::default()
            },
        )
        .unwrap();
        assert_store(&result, "a", 1., 4.);
        assert_store(&result, "b", 5., 3.);
    }
}

fn assert_store(result: &rumoca_sim::SimResult, instance: &str, first: f64, second: f64) {
    assert!(result.times.first().is_some_and(|t| *t < 0.5));
    assert!(result.times.last().is_some_and(|t| *t > 0.5));
    for (field, before, after) in [
        ("data[1,1]", 6., 6.),
        ("data[1,2]", 2., 2.),
        ("data[2,1]", first, 7.),
        ("data[2,2]", second, 8.),
        ("selected[1]", first, 7.),
        ("selected[2]", second, 8.),
    ] {
        let name = format!("{instance}.{field}");
        let channel = result.names.iter().position(|n| n == &name).unwrap();
        assert_eq!(result.times.len(), result.data[channel].len());
        for (t, value) in result.times.iter().zip(&result.data[channel]) {
            assert_eq!(
                *value,
                if *t < 0.5 { before } else { after },
                "{name} at {t}"
            );
        }
    }
}

#[test]
fn guarded_decoder_requires_successful_reads_and_keeps_unsupported_calls_intact() {
    let package = library("guard");
    let resources = package.parent().unwrap().join("Resources");
    let valid = "6 2\n1 4";

    for (source, input) in [
        (PACKAGE.to_owned(), "6 2\n"),
        (PACKAGE.to_owned(), "6 2\nbad"),
        // A nested line read in the algorithm is still impure, even when
        // parameter evaluation has already seen that same file.
        (
            PACKAGE.replace("parse(lines,rows)", "decode(file,rows)"),
            valid,
        ),
        (PACKAGE.replace("if initial()", "if time>=0.0"), valid),
        (
            PACKAGE.replace("readLine(path,index,eof)", "readLine(path,index+1,eof)"),
            valid,
        ),
        (
            PACKAGE.replace("impure function fetch", "pure function fetch"),
            valid,
        ),
        (
            PACKAGE
                .replace("Integer rows=2;", "Integer rows=2; parameter Integer n=2;")
                .replace("parse(lines,rows)", "parse(lines,n)"),
            valid,
        ),
    ] {
        std::fs::write(resources.join("a.txt"), input).unwrap();
        let mut session = rumoca_compile::Session::default();
        session
            .add_document(&package.to_string_lossy(), &source)
            .unwrap();
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery("Lib.Store")
            .unwrap();
        let Statement::If { cond_blocks, .. } = &flat.algorithms[0].statements[0] else {
            panic!("the guard must remain");
        };
        assert!(
            matches!(
                &cond_blocks[0].stmts[0],
                Statement::Assignment {
                    value: Expression::FunctionCall { .. },
                    ..
                }
            ),
            "unsupported decoder must stay symbolic for {input:?}"
        );
    }
}

#[test]
fn a_matrix_is_sized_and_read_from_a_modelica_uri_at_translation() {
    let package = library("read");
    let compiled = Compiler::new()
        .model("Lib.ReadMatrix")
        .compile_file(&package.to_string_lossy())
        .unwrap_or_else(|error| panic!("ReadMatrix compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.25),
            ..SimOptions::default()
        },
    )
    .expect("ReadMatrix simulates");
    let last = |variable: &str| {
        let column = result
            .names
            .iter()
            .position(|name| name == variable)
            .unwrap_or_else(|| panic!("{variable} is recorded"));
        *result.data[column].last().expect("trace is nonempty")
    };
    assert_eq!(last("n"), 32.0, "the file stores a 3 x 2 matrix");
    let x = last("x");
    assert!(
        (x - (-1.0_f64).exp()).abs() < 1e-5,
        "A(3,2) - A(1,1) - 20 = 1 read row-major, x(1) = {x}"
    );
}

#[test]
fn a_variable_absent_from_the_file_is_not_given_a_size() {
    let package = library("missing");
    let error = Compiler::new()
        .model("Lib.MissingVariable")
        .compile_file(&package.to_string_lossy())
        .expect_err("an unreadable dimension is refused");
    let error = format!("{error:?}");
    assert!(
        error.contains("dim"),
        "the dimension stays unresolved: {error}"
    );
}

#[test]
fn a_nested_package_uri_names_the_subdirectory_of_its_name() {
    let package = library("nested");
    let compiled = Compiler::new()
        .model("Lib.ReadNested")
        .compile_file(&package.to_string_lossy())
        .unwrap_or_else(|error| panic!("ReadNested compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .expect("ReadNested simulates");
    let column = result
        .names
        .iter()
        .position(|name| name == "n")
        .expect("n is recorded");
    assert_eq!(result.data[column].last().copied(), Some(32.0));
}

#[test]
fn a_reader_inside_an_array_comprehension_runs_at_translation() {
    let package = library("comprehension");
    let compiled = Compiler::new()
        .model("Lib.ReadThroughComprehension")
        .compile_file(&package.to_string_lossy())
        .unwrap_or_else(|error| panic!("ReadThroughComprehension compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .expect("ReadThroughComprehension simulates");
    let column = result
        .names
        .iter()
        .position(|name| name == "n")
        .expect("n is recorded");
    assert_eq!(result.data[column].last().copied(), Some(32.0));
}

#[test]
fn external_output_extent_is_available_before_its_value() {
    let source = r#"
model ExternalExtent
  pure function sample
    input Integer rows;
    output Real values[rows];
    external "C" fill_buffer(values,size(values,1));
  end sample;
  Real values[2]=sample(2);
end ExternalExtent;
"#;
    Compiler::new()
        .model("ExternalExtent")
        .compile_str(source, "external_extent.mo")
        .expect("output extent reaches the DAE ABI");
    let invalid = source.replace("size(values,1)", "sum(values)");
    assert!(
        Compiler::new()
            .model("ExternalExtent")
            .compile_str(&invalid, "external_read.mo")
            .is_err(),
        "an external call cannot consume the unwritten output elements"
    );
}
