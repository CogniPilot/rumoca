//! Run one catalogue on native Rust and on a freestanding Wasm target.
//! No parsing, conversion from decimal, or dispatch inside the timed loop.
mod catalogue;
// SPEC_0021: Exception - generated procedures retain Modelica nesting and expression order.
#[allow(clippy::assign_op_pattern, clippy::double_parens, clippy::excessive_nesting)]
#[rustfmt::skip]
mod kernels;
#[cfg(not(target_arch = "wasm32"))]
mod native;

type Inputs = [u64; 3];

struct Operation {
    evaluate: fn(Inputs) -> u64,
    #[cfg(not(target_arch = "wasm32"))]
    info: native::Info,
}

// Keep the arguments and return value as bits across the JS boundary, including -0.
#[cfg(target_arch = "wasm32")]
#[allow(unsafe_code)]
#[unsafe(no_mangle)]
pub extern "C" fn evaluate(index: usize, a: u64, b: u64, c: u64) -> u64 {
    (catalogue::OPERATIONS[index].evaluate)([a, b, c])
}

#[cfg(target_arch = "wasm32")]
fn main() {}

#[cfg(not(target_arch = "wasm32"))]
fn main() -> Result<(), Box<dyn std::error::Error>> {
    native::run(catalogue::OPERATIONS)
}
