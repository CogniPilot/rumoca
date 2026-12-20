//! The C kernel declares each scalar function's register file from the
//! registers it emits. A pure call reads a parameter table where it already
//! is, so neither the table nor the load that would have copied it owns a
//! register, and every register the kernel names lies inside the file it
//! declares.

use rumoca::Compiler;

const PASSED_TABLES: &str = "
model PassedTables
  function weighted
    input Real u[:];
    input Real v[size(u, 1)];
    input Real s;
    output Real r;
  algorithm
    assert(s > -1e9, \"s is in range\");
    r := s * (u * v);
  end weighted;
  parameter Real a[400] = {i for i in 1:400};
  parameter Real b[400] = {1 / i for i in 1:400};
  Real x(start = 1, fixed = true);
  Real y;
equation
  y = weighted(a, b, x);
  der(x) = -1e-6 * y;
end PassedTables;";

/// Every emitted C translation unit of the fmi3 target.
fn fmi3_c(model: &str, source: &str) -> String {
    let compiled = match Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
    {
        Ok(compiled) => compiled,
        Err(error) => panic!("compile {model}: {error:#}"),
    };
    let files = match rumoca::render_target_files(&compiled, model, "fmi3", None) {
        Ok(files) => files,
        Err(error) => panic!("render {model}: {error:#}"),
    };
    files
        .into_iter()
        .filter(|file| file.path.starts_with("sources/") && file.path.ends_with(".c"))
        .map(|file| file.content)
        .collect::<Vec<_>>()
        .join("\n")
}

/// The literal index of each `r[...]` in `text`, skipping identifiers that
/// merely end in `r` and computed indices.
fn register_indices(text: &str) -> Vec<usize> {
    let bytes = text.as_bytes();
    let mut indices = Vec::new();
    let mut from = 0;
    while let Some(found) = text[from..].find("r[") {
        let at = from + found;
        from = at + 2;
        if at > 0 && (bytes[at - 1].is_ascii_alphanumeric() || bytes[at - 1] == b'_') {
            continue;
        }
        let digits: String = text[at + 2..]
            .chars()
            .take_while(char::is_ascii_digit)
            .collect();
        if !digits.is_empty() && text[at + 2 + digits.len()..].starts_with(']') {
            indices.push(digits.parse().expect("a register index"));
        }
    }
    indices
}

/// Each declared register file `double r[N]` with the registers its
/// function names: the text from the declaration to the next one.
fn register_files(source: &str) -> Vec<(usize, Vec<usize>)> {
    const DECLARATION: &str = "double r[";
    let starts: Vec<usize> = source
        .match_indices(DECLARATION)
        .map(|(at, _)| at)
        .collect();
    starts
        .iter()
        .enumerate()
        .map(|(i, &start)| {
            let rest = &source[start + DECLARATION.len()..];
            let width = rest[..rest.find(']').expect("a declared width")]
                .parse()
                .expect("a literal width");
            let end = starts.get(i + 1).copied().unwrap_or(source.len());
            let body = &source[start + DECLARATION.len()..end];
            let body = &body[body.find(']').expect("a declared width") + 1..];
            (width, register_indices(body))
        })
        .collect()
}

#[test]
fn every_register_the_c_kernel_names_lies_inside_its_declared_file() {
    let source = fmi3_c("PassedTables", PASSED_TABLES);
    let files = register_files(&source);
    assert!(!files.is_empty(), "no register file declared:\n{source}");
    assert!(
        files.iter().any(|(_, registers)| !registers.is_empty()),
        "no register named"
    );
    for (width, registers) in &files {
        let outside: Vec<_> = registers.iter().filter(|&&r| r >= *width).collect();
        assert!(outside.is_empty(), "r{outside:?} outside double r[{width}]");
        // The 400-entry tables are read in place, never copied into registers.
        assert!(*width < 400, "double r[{width}] holds a parameter table");
    }
}
