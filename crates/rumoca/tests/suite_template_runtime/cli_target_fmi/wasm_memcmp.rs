//! WebAssembly's C library compares memory a byte at a time and the compiler
//! does not expand `memcmp` there, so the generated header routes the kernel's
//! bit-for-bit compares on `__wasm__` to the word compare the device unit
//! uses. A host build that defines `__wasm__` sees the same header.

use super::*;

const SOURCE: &str = r#"
model Decay
  Real x(start = 1, fixed = true);
equation
  der(x) = -x;
end Decay;
"#;

/// The header's `memcmp` under `__wasm__` is the word compare, and it orders
/// every pair of buffers as the C library does, aligned or not, whichever
/// byte differs.
#[test]
fn the_wasm_memcmp_is_the_word_compare_and_orders_buffers_as_the_c_library() {
    let compiled = rumoca::Compiler::new()
        .model("Decay")
        .compile_str(SOURCE, "Decay.mo")
        .expect("compile the decay model");
    let work = tempdir().unwrap();
    let fmu = build_named_fmu(work.path(), &compiled, "fmi3", "Decay");
    let header = fs::read_to_string(fmu.root.join("sources/model.h")).unwrap();
    assert_eq!(header.matches("#define memcmp rmc_wasm_memcmp").count(), 1);
    let driver = work.path().join("memcmp.c");
    fs::write(&driver, DRIVER).unwrap();
    let binary = work.path().join("memcmp");
    checked_output(
        Command::new("cc")
            .args([
                "-std=c11",
                "-O2",
                "-Wall",
                "-Wextra",
                "-Werror",
                "-D__wasm__=1",
            ])
            .arg("-I")
            .arg(
                workspace_root()
                    .join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"),
            )
            .arg("-I")
            .arg(fmu.root.join("sources"))
            .arg(&driver)
            .arg("-lm")
            .arg("-o")
            .arg(&binary),
        "compile the wasm memcmp harness",
    );
    let output = checked_output(&mut Command::new(&binary), "run the wasm memcmp harness");
    let stdout = String::from_utf8_lossy(&output.stdout);
    let mut counts = stdout.split_whitespace();
    assert_eq!(counts.next(), Some("0"), "{stdout}");
    assert!(counts.next().is_some_and(|cases| cases != "0"), "{stdout}");
}

const DRIVER: &str = r#"
#include "model.h"
#include <stdalign.h>
#include <stdio.h>

#if !defined(memcmp)
#error "the header does not route memcmp under __wasm__"
#endif
static int routed(const void* a, const void* b, size_t n) { return memcmp(a, b, n); }
#undef memcmp

int main(void) {
    alignas(8) unsigned char a[160], b[160];
    int bad = 0, cases = 0;
    for (size_t offset = 0; offset < 9; ++offset)
        for (size_t n = 0; n + offset <= 152; ++n)
            for (int at = -1; at < (int)n; ++at)
                for (int sign = -1; sign <= 1; sign += 2) {
                    for (size_t i = 0; i < 160; ++i) a[i] = b[i] = (unsigned char)(7 * i + 3);
                    if (at >= 0) b[offset + at] = (unsigned char)(a[offset + at] + sign);
                    int got = routed(a + offset, b + offset, n), want = memcmp(a + offset, b + offset, n);
                    bad += (got > 0) != (want > 0) || (got < 0) != (want < 0);
                    ++cases;
                }
    printf("%d %d\n", bad, cases);
    return 0;
}
"#;
