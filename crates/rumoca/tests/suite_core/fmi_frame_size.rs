//! The largest stack frame of the generated FMI 3 C, measured with GCC's
//! `-fstack-usage`, for a function whose array temporaries have a given
//! length. A WebAssembly guest gives the kernel a fixed stack, so a frame that
//! grows with the model's array lengths eventually traps there (#992).
//!
//! Today every array temporary of a function body stays live in its frame, so
//! the frame grows with the array length; the bounds below record that, so a
//! regression shows. When temporaries are reused by liveness and large ones
//! move off the frame (#993), the frame stops growing with the
//! length and these bounds tighten to one that does not depend on it.

use std::path::{Path, PathBuf};
use std::process::Command;

fn source(len: usize) -> String {
    format!(
        r#"
model Frames
  function spread
    input Real x[{len}];
    output Real y;
  protected
    Real a[{len}];
    Real b[{len}];
    Real c[{len}];
    Real d[{len}];
  algorithm
    a := x .* x;
    b := a + x;
    c := sin(b);
    d := c .* a - b;
    y := sum(d);
  end spread;
  Real u[{len}] = fill(time, {len});
  Real y = spread(u);
end Frames;
"#
    )
}

fn headers() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers")
}

/// The largest frame, in bytes, over every function of the rendered C, with
/// the function that has it.
fn largest_frame(work: &Path, len: usize) -> (usize, String) {
    let compiled = rumoca::Compiler::new()
        .model("Frames")
        .compile_str(&source(len), "Frames.mo")
        .unwrap_or_else(|error| panic!("compile Frames[{len}]: {error:#}"));
    let files = rumoca::render_target_files(&compiled, "Frames", "fmi3", None)
        .unwrap_or_else(|error| panic!("render Frames[{len}]: {error:#}"));
    let dir = work.join(format!("len{len}"));
    std::fs::create_dir_all(dir.join("sources")).expect("create the sources directory");
    let mut units = Vec::new();
    for file in files
        .iter()
        .filter(|file| file.path.starts_with("sources/"))
    {
        let path = dir.join(&file.path);
        std::fs::write(&path, &file.content).expect("write a rendered source");
        if file.path.ends_with(".c") {
            units.push(path);
        }
    }
    let mut largest = (0, String::new());
    for path in units {
        let object = path.with_extension("o");
        let output = Command::new("cc")
            .args(["-std=c11", "-O1", "-w", "-fstack-usage", "-c"])
            .arg(format!("-I{}", dir.join("sources").display()))
            .arg(format!("-I{}", headers().display()))
            .arg(&path)
            .arg("-o")
            .arg(&object)
            .output()
            .expect("start the C compiler");
        assert!(
            output.status.success(),
            "{} did not compile:\n{}",
            path.display(),
            String::from_utf8_lossy(&output.stderr)
        );
        let usage = std::fs::read_to_string(object.with_extension("su"))
            .expect("the compiler writes stack usage beside the object");
        for line in usage.lines() {
            // `file:line:column:function<TAB>bytes<TAB>kind`
            let mut fields = line.split('\t');
            let (Some(site), Some(bytes)) = (fields.next(), fields.next()) else {
                continue;
            };
            let bytes: usize = bytes.parse().expect("a frame size in bytes");
            if bytes > largest.0 {
                let function = site.rsplit(':').next().unwrap_or(site).to_string();
                largest = (bytes, function);
            }
        }
    }
    largest
}

#[test]
fn the_largest_generated_frame_is_reported_and_bounded() {
    let work = tempfile::tempdir().expect("a work directory");
    let (short, short_at) = largest_frame(work.path(), 256);
    let (long, long_at) = largest_frame(work.path(), 4096);
    eprintln!(
        "largest frame: {short} B at length 256 ({short_at}), {long} B at length 4096 ({long_at})"
    );
    // Recorded bounds (#992): the measured frames plus about a tenth, for
    // unrelated template changes. Each array temporary of the body is a frame
    // array, so the long frame is sixteen times the short one.
    assert!(
        short <= SHORT_BOUND,
        "the frame at length 256 grew: {short} B ({short_at})"
    );
    assert!(
        long <= LONG_BOUND,
        "the frame at length 4096 grew: {long} B ({long_at})"
    );
}

// Measured with GCC -O1 on x86-64 Linux: 30,848 B at length 256 and
// 491,648 B at length 4096, both in the function body's directional
// derivative. The ratio is the length ratio: the frame is linear in it.
const SHORT_BOUND: usize = 34_000;
const LONG_BOUND: usize = 540_000;
