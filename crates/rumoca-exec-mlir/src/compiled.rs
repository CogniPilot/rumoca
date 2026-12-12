use std::borrow::Cow;

use crate::error::MlirError;
use rumoca_ir_solve::SolveRealFormat;
use tempfile::TempDir;

// MLIR lowers each memref<?xR> arg to 5 LLVM params:
//   (alloc_ptr, aligned_ptr, offset: i64, size: i64, stride: i64)
// where R is the row arithmetic's issued real (f64 or f32). Time stays binary64
// on the host and in the signature; the module converts it per evaluation.
// @eval_derivative(y, p, t, out):  5 + 5 + 1 + 5 = 16 LLVM params.
pub(crate) type EvalFn<R> = unsafe extern "C" fn(
    *const R,
    *const R,
    i64,
    i64,
    i64, // y
    *const R,
    *const R,
    i64,
    i64,
    i64, // p
    f64, // t
    *mut R,
    *mut R,
    i64,
    i64,
    i64, // out
);

// @eval_jacobian_v(y, p, seed, t, out): 5 + 5 + 5 + 1 + 5 = 21 LLVM params.
pub(crate) type JvpFn<R> = unsafe extern "C" fn(
    *const R,
    *const R,
    i64,
    i64,
    i64, // y
    *const R,
    *const R,
    i64,
    i64,
    i64, // p
    *const R,
    *const R,
    i64,
    i64,
    i64, // seed
    f64, // t
    *mut R,
    *mut R,
    i64,
    i64,
    i64, // out
);

/// The entry points of one compiled module, typed by its row real.
pub(crate) struct RowFunctions<R> {
    pub(crate) eval: EvalFn<R>,
    pub(crate) implicit: Option<EvalFn<R>>,
    pub(crate) jvp: Option<JvpFn<R>>,
}

/// The entry points in the format the Solve problem issued for its rows.
pub(crate) enum IssuedFunctions {
    Binary64(RowFunctions<f64>),
    Binary32(RowFunctions<f32>),
}

impl IssuedFunctions {
    fn format(&self) -> SolveRealFormat {
        match self {
            Self::Binary64(_) => SolveRealFormat::Binary64,
            Self::Binary32(_) => SolveRealFormat::Binary32,
        }
    }
}

/// The slots of one storage column (`y` or `p`) that hold an Integer value,
/// each with its variable's name, as the Solve problem's layout declares them.
/// The driver reads this; it never decides which slots are Integer.
#[derive(Clone, Debug, Default)]
pub(crate) struct IntegerSlots(Vec<Option<String>>);

impl IntegerSlots {
    pub(crate) fn new(names: Vec<Option<String>>) -> Self {
        Self(names)
    }

    fn name(&self, index: usize) -> Option<&str> {
        self.0.get(index).and_then(Option::as_deref)
    }
}

/// The Integer slots of the `y` and `p` columns.
#[derive(Clone, Debug, Default)]
pub(crate) struct IntegerColumns {
    pub(crate) y: IntegerSlots,
    pub(crate) p: IntegerSlots,
}

/// A row real the host converts to and from at the module boundary. The host
/// API stays binary64; a binary32 module gets its inputs rounded once here and
/// its outputs widened exactly.
trait RowReal: Copy {
    /// The host values in this format, borrowed when they already are. Every
    /// value the module receives passes through here, so an Integer slot whose
    /// value this format cannot hold exactly is refused here, by name.
    fn stage<'a>(
        operation: &'static str,
        host: &'a [f64],
        integers: &IntegerSlots,
    ) -> Result<Cow<'a, [Self]>, MlirError>
    where
        [Self]: ToOwned<Owned = Vec<Self>>;
    /// Run `body` on `out` in this format, writing the results back widened.
    fn with_out(out: &mut [f64], body: impl FnOnce(&mut [Self]));
}

impl RowReal for f64 {
    fn stage<'a>(
        _: &'static str,
        host: &'a [f64],
        _: &IntegerSlots,
    ) -> Result<Cow<'a, [f64]>, MlirError> {
        Ok(Cow::Borrowed(host))
    }

    fn with_out(out: &mut [f64], body: impl FnOnce(&mut [f64])) {
        body(out);
    }
}

impl RowReal for f32 {
    fn stage<'a>(
        operation: &'static str,
        host: &'a [f64],
        integers: &IntegerSlots,
    ) -> Result<Cow<'a, [f32]>, MlirError> {
        host.iter()
            .enumerate()
            .map(|(index, &value)| {
                // Round to nearest, ties to even: the rule the module's
                // constants were issued with.
                #[allow(clippy::cast_possible_truncation)]
                let narrowed = value as f32;
                if value.is_finite() && !narrowed.is_finite() {
                    return Err(MlirError::InvalidInput {
                        operation,
                        message: format!(
                            "value {value:e} at index {index} overflows the Binary32 row arithmetic"
                        ),
                    });
                }
                // An Integer is never changed to a different Integer.
                if let Some(name) = integers.name(index)
                    && f64::from(narrowed) != value
                {
                    return Err(MlirError::InvalidInput {
                        operation,
                        message: format!(
                            "Integer variable {name} = {value} is not exact in the Binary32 row arithmetic (within ±2^24)"
                        ),
                    });
                }
                Ok(narrowed)
            })
            .collect::<Result<Vec<_>, _>>()
            .map(Cow::Owned)
    }

    fn with_out(out: &mut [f64], body: impl FnOnce(&mut [f32])) {
        let mut staged = vec![0.0_f32; out.len()];
        body(&mut staged);
        for (host, value) in out.iter_mut().zip(staged) {
            *host = f64::from(value);
        }
    }
}

/// `host` as a binary32 device buffer: rounded once, a finite overflow or an
/// Integer slot that is not exact refused by name. The GPU path stages through
/// the same check as the CPU module.
pub(crate) fn stage_binary32(
    operation: &'static str,
    host: &[f64],
    integers: &IntegerSlots,
) -> Result<Vec<f32>, MlirError> {
    <f32 as RowReal>::stage(operation, host, integers).map(Cow::into_owned)
}

fn call_eval<R: RowReal>(
    operation: &'static str,
    f: EvalFn<R>,
    integers: &IntegerColumns,
    y: &[f64],
    p: &[f64],
    t: f64,
    out: &mut [f64],
) -> Result<(), MlirError> {
    let y = R::stage(operation, y, &integers.y)?;
    let p = R::stage(operation, p, &integers.p)?;
    R::with_out(out, |out: &mut [R]| unsafe {
        f(
            y.as_ptr(),
            y.as_ptr(),
            0,
            y.len() as i64,
            1,
            p.as_ptr(),
            p.as_ptr(),
            0,
            p.len() as i64,
            1,
            t,
            out.as_mut_ptr(),
            out.as_mut_ptr(),
            0,
            out.len() as i64,
            1,
        );
    });
    Ok(())
}

fn call_jvp<R: RowReal>(
    f: JvpFn<R>,
    integers: &IntegerColumns,
    y: &[f64],
    p: &[f64],
    seed: &[f64],
    t: f64,
    out: &mut [f64],
) -> Result<(), MlirError> {
    let operation = "eval_jacobian_v";
    let y = R::stage(operation, y, &integers.y)?;
    let p = R::stage(operation, p, &integers.p)?;
    // A seed is a tangent direction, not stored values: no Integer slots.
    let seed = R::stage(operation, seed, &IntegerSlots::default())?;
    R::with_out(out, |out: &mut [R]| unsafe {
        f(
            y.as_ptr(),
            y.as_ptr(),
            0,
            y.len() as i64,
            1,
            p.as_ptr(),
            p.as_ptr(),
            0,
            p.len() as i64,
            1,
            seed.as_ptr(),
            seed.as_ptr(),
            0,
            seed.len() as i64,
            1,
            t,
            out.as_mut_ptr(),
            out.as_mut_ptr(),
            0,
            out.len() as i64,
            1,
        );
    });
    Ok(())
}

/// A compiled residual function loaded from an MLIR-generated shared library.
///
/// The underlying `.so` is kept alive in a `TempDir` that lives as long as
/// this struct. On Linux the kernel keeps the mapping alive even after the
/// file is deleted, but we hold the `TempDir` as a belt-and-suspenders
/// measure and to enable inspection in debug builds.
pub struct CompiledMlirResidual {
    _lib: libloading::Library,
    _tmpdir: TempDir,
    functions: IssuedFunctions,
    integers: IntegerColumns,
    rows: usize,
    /// Row count for the implicit residual (may differ from `rows`).
    implicit_rows: usize,
}

impl CompiledMlirResidual {
    pub(crate) fn new(
        lib: libloading::Library,
        tmpdir: TempDir,
        functions: IssuedFunctions,
        integers: IntegerColumns,
        rows: usize,
        implicit_rows: usize,
    ) -> Self {
        Self {
            _lib: lib,
            _tmpdir: tmpdir,
            functions,
            integers,
            rows,
            implicit_rows,
        }
    }

    /// The real format the module's rows were issued and compiled in. The host
    /// API is binary64 either way; a binary32 module is fed rounded inputs and
    /// returns its outputs widened.
    pub fn real_format(&self) -> SolveRealFormat {
        self.functions.format()
    }

    /// Evaluate the compiled derivative RHS: `out[i] = f_i(y, p, t)`.
    pub fn call(&self, y: &[f64], p: &[f64], t: f64, out: &mut [f64]) -> Result<(), MlirError> {
        let operation = "eval_derivative";
        validate_output_len(operation, self.rows, out.len())?;
        match &self.functions {
            IssuedFunctions::Binary64(f) => {
                call_eval(operation, f.eval, &self.integers, y, p, t, out)
            }
            IssuedFunctions::Binary32(f) => {
                call_eval(operation, f.eval, &self.integers, y, p, t, out)
            }
        }
    }

    /// Evaluate the implicit residual: `out[i] = g_i(y, p, t)`.
    ///
    /// Returns `None` if the library was compiled without an `@eval_implicit_rhs` function
    /// (i.e. `implicit_rhs` was empty).
    pub fn call_implicit_rhs(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        out: &mut [f64],
    ) -> Option<Result<(), MlirError>> {
        let operation = "eval_implicit_rhs";
        if !self.has_implicit_rhs() {
            return None;
        }
        if let Err(err) = validate_output_len(operation, self.implicit_rows, out.len()) {
            return Some(Err(err));
        }
        match &self.functions {
            IssuedFunctions::Binary64(f) => Some(call_eval(
                operation,
                f.implicit?,
                &self.integers,
                y,
                p,
                t,
                out,
            )),
            IssuedFunctions::Binary32(f) => Some(call_eval(
                operation,
                f.implicit?,
                &self.integers,
                y,
                p,
                t,
                out,
            )),
        }
    }

    /// Evaluate the Jacobian-vector product: `out[i] = sum_j (dg_i/dy_j) * seed[j]`.
    ///
    /// Returns `None` if the library was compiled without an `@eval_jacobian_v` function.
    pub fn call_jacobian_v(
        &self,
        y: &[f64],
        p: &[f64],
        seed: &[f64],
        t: f64,
        out: &mut [f64],
    ) -> Option<Result<(), MlirError>> {
        if !self.has_jacobian_v() {
            return None;
        }
        if let Err(err) = validate_output_len("eval_jacobian_v", self.implicit_rows, out.len()) {
            return Some(Err(err));
        }
        match &self.functions {
            IssuedFunctions::Binary64(f) => {
                Some(call_jvp(f.jvp?, &self.integers, y, p, seed, t, out))
            }
            IssuedFunctions::Binary32(f) => {
                Some(call_jvp(f.jvp?, &self.integers, y, p, seed, t, out))
            }
        }
    }

    fn has_implicit_rhs(&self) -> bool {
        match &self.functions {
            IssuedFunctions::Binary64(f) => f.implicit.is_some(),
            IssuedFunctions::Binary32(f) => f.implicit.is_some(),
        }
    }

    fn has_jacobian_v(&self) -> bool {
        match &self.functions {
            IssuedFunctions::Binary64(f) => f.jvp.is_some(),
            IssuedFunctions::Binary32(f) => f.jvp.is_some(),
        }
    }

    pub fn rows(&self) -> usize {
        self.rows
    }

    pub fn implicit_rows(&self) -> usize {
        self.implicit_rows
    }
}

fn validate_output_len(
    function: &'static str,
    expected: usize,
    actual: usize,
) -> Result<(), MlirError> {
    if actual != expected {
        return Err(MlirError::OutputLength {
            function,
            expected,
            actual,
        });
    }
    Ok(())
}
