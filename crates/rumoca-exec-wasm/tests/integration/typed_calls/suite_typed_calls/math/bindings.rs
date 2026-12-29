//! Bind the same binary64 elementary functions as the production Wasm math ABI.
use super::*;
use rumoca_core::real_math;

type UnaryIntrinsic = (&'static str, fn(f64) -> f64);

pub(crate) fn bind<T: 'static>(linker: &mut Linker<T>) {
    let unary: [UnaryIntrinsic; 12] = [
        ("sin", real_math::sin),
        ("cos", real_math::cos),
        ("tan", real_math::tan),
        ("asin", real_math::asin),
        ("acos", real_math::acos),
        ("atan", real_math::atan),
        ("sinh", real_math::sinh),
        ("cosh", real_math::cosh),
        ("tanh", real_math::tanh),
        ("exp", real_math::exp),
        ("log", real_math::log),
        ("log10", real_math::log10),
    ];
    for (symbol, function) in unary {
        linker
            .func_wrap("env", symbol, move |value: f64| function(value))
            .unwrap();
    }
    linker.func_wrap("env", "atan2", real_math::atan2).unwrap();
    linker.func_wrap("env", "fma", real_math::fma).unwrap();
}
