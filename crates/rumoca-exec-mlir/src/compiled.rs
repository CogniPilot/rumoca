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
    ///
    /// Coverage exemption: it needs a module built and loaded by the MLIR CPU toolchain
    /// (clang-18, mlir-opt-18, llc-18), which the coverage run lacks; the `mlir-cpu`
    /// check of the "Nix flake checks (Linux)" job runs it (suite_mlir `cpu::`).
    #[cfg_attr(coverage_nightly, coverage(off))]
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

    /// Whether the module has an `eval_implicit_rhs` entry point.
    /// Coverage exemption: it needs a module built and loaded by the MLIR CPU toolchain
    /// (clang-18, mlir-opt-18, llc-18), which the coverage run lacks; the `mlir-cpu`
    /// check of the "Nix flake checks (Linux)" job runs it (suite_mlir `cpu::`).
    #[cfg_attr(coverage_nightly, coverage(off))]
    fn has_implicit_rhs(&self) -> bool {
        match &self.functions {
            IssuedFunctions::Binary64(f) => f.implicit.is_some(),
            IssuedFunctions::Binary32(f) => f.implicit.is_some(),
        }
    }

    /// Whether the module has an `eval_jacobian_v` entry point.
    /// Coverage exemption: it needs a module built and loaded by the MLIR CPU toolchain
    /// (clang-18, mlir-opt-18, llc-18), which the coverage run lacks; the `mlir-cpu`
    /// check of the "Nix flake checks (Linux)" job runs it (suite_mlir `cpu::`).
    #[cfg_attr(coverage_nightly, coverage(off))]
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

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{SourceId, Span};
    use rumoca_ir_solve::{
        ComputeBlock, LinearOp, ScalarProgramBlock, SolveProblem, SolveVariableStorageRole,
        SolveVariableStorageRun, SolveVariableValueKind, VarLayout, scalar_slot_p, scalar_slot_y,
    };

    /// A module entry point written in Rust with the memref ABI: `out[i] = 10 y[i] + p[0] + t`.
    unsafe extern "C" fn eval_stub<R: Copy + Into<f64> + FromF64>(
        _: *const R,
        y: *const R,
        _: i64,
        y_len: i64,
        _: i64,
        _: *const R,
        p: *const R,
        _: i64,
        p_len: i64,
        _: i64,
        t: f64,
        _: *mut R,
        out: *mut R,
        _: i64,
        out_len: i64,
        _: i64,
    ) {
        let (y, p, out) = unsafe {
            (
                std::slice::from_raw_parts(y, y_len as usize),
                std::slice::from_raw_parts(p, p_len as usize),
                std::slice::from_raw_parts_mut(out, out_len as usize),
            )
        };
        for (slot, value) in out.iter_mut().zip(y) {
            *slot = R::from_f64(10.0 * (*value).into() + p[0].into() + t);
        }
    }

    /// `out[i] = 2 seed[i] + y[0]`.
    unsafe extern "C" fn jvp_stub<R: Copy + Into<f64> + FromF64>(
        _: *const R,
        y: *const R,
        _: i64,
        _: i64,
        _: i64,
        _: *const R,
        _: *const R,
        _: i64,
        _: i64,
        _: i64,
        _: *const R,
        seed: *const R,
        _: i64,
        seed_len: i64,
        _: i64,
        _: f64,
        _: *mut R,
        out: *mut R,
        _: i64,
        out_len: i64,
        _: i64,
    ) {
        let (y0, seed, out) = unsafe {
            (
                (*y).into(),
                std::slice::from_raw_parts(seed, seed_len as usize),
                std::slice::from_raw_parts_mut(out, out_len as usize),
            )
        };
        for (slot, value) in out.iter_mut().zip(seed) {
            *slot = R::from_f64(2.0 * (*value).into() + y0);
        }
    }

    trait FromF64 {
        fn from_f64(value: f64) -> Self;
    }
    impl FromF64 for f64 {
        fn from_f64(value: f64) -> Self {
            value
        }
    }
    impl FromF64 for f32 {
        #[allow(clippy::cast_possible_truncation)]
        fn from_f64(value: f64) -> Self {
            value as f32
        }
    }

    /// `p[0]` is the Integer parameter `n`; `y` holds no Integer.
    fn integer_parameter() -> IntegerColumns {
        IntegerColumns {
            y: IntegerSlots::new(Vec::new()),
            p: IntegerSlots::new(vec![Some("n".to_string())]),
        }
    }

    #[test]
    fn integer_slots_name_only_the_slots_they_hold() {
        let slots = IntegerSlots::new(vec![None, Some("k[2]".to_string())]);
        assert_eq!(slots.name(0), None);
        assert_eq!(slots.name(1), Some("k[2]"));
        assert_eq!(slots.name(2), None);
    }

    /// A binary64 module receives the host values as they are.
    #[test]
    fn a_binary64_entry_point_is_called_with_the_host_values() {
        let mut out = [0.0; 2];
        call_eval(
            "eval_derivative",
            eval_stub::<f64>,
            &integer_parameter(),
            &[0.1, 0.2],
            &[3.0],
            0.5,
            &mut out,
        )
        .expect("binary64 call");
        assert_eq!(out, [10.0 * 0.1 + 3.5, 10.0 * 0.2 + 3.5]);
        call_jvp(
            jvp_stub::<f64>,
            &integer_parameter(),
            &[0.25, 0.0],
            &[3.0],
            &[1.0, -1.0],
            0.0,
            &mut out,
        )
        .expect("binary64 jvp");
        assert_eq!(out, [2.25, -1.75]);
    }

    /// A binary32 module gets every input rounded once to binary32 and its
    /// outputs widened exactly; the host sees binary64 either way.
    #[test]
    fn a_binary32_entry_point_gets_rounded_inputs_and_widened_outputs() {
        let mut out = [0.0; 2];
        call_eval(
            "eval_derivative",
            eval_stub::<f32>,
            &integer_parameter(),
            &[1e-3, 0.2],
            &[3.0],
            0.5,
            &mut out,
        )
        .expect("binary32 call");
        let expected = |y: f64| f64::from(f32::from_f64(10.0 * f64::from(y as f32) + 3.0 + 0.5));
        assert_eq!(out, [expected(1e-3), expected(0.2)]);
        assert_ne!(
            out[0],
            10.0 * 1e-3 + 3.5,
            "the binary32 row really ran in f32"
        );
        // The seed is a direction, not stored values, so an Integer slot's rule
        // does not apply to it: 2^24 + 1 at index 0 is rounded, not refused.
        call_jvp(
            jvp_stub::<f32>,
            &integer_parameter(),
            &[0.0, 0.0],
            &[3.0],
            &[16_777_217.0, 1.0],
            0.0,
            &mut out,
        )
        .expect("a seed is never an Integer slot");
        assert_eq!(out, [2.0 * 16_777_216.0, 2.0]);
    }

    /// Every value a binary32 module receives is staged by one rule: a finite
    /// overflow and an Integer slot that is not exact are refused by name.
    #[test]
    fn binary32_staging_refuses_an_overflow_and_an_inexact_integer() {
        let integers = integer_parameter().p;
        let staged = stage_binary32("eval_derivative", &[16_777_216.0, 0.1], &integers)
            .expect("2^24 is exact in binary32");
        assert_eq!(staged, [16_777_216.0_f32, 0.1_f32]);
        let overflow = stage_binary32("eval_derivative", &[1.0, 1e39], &integers)
            .expect_err("1e39 overflows binary32");
        assert!(
            overflow
                .to_string()
                .contains("1e39 at index 1 overflows the Binary32 row arithmetic"),
            "{overflow}"
        );
        let inexact = stage_binary32("eval_derivative", &[16_777_217.0], &integers)
            .expect_err("2^24 + 1 is not a binary32 value");
        assert!(
            inexact
                .to_string()
                .contains("Integer variable n = 16777217 is not exact"),
            "{inexact}"
        );
        // A Real slot holding the same value rounds, as Real arithmetic does.
        let real = stage_binary32("eval_derivative", &[0.0, 16_777_217.0], &integers)
            .expect("index 1 is a Real slot");
        assert_eq!(real[1], 16_777_216.0);
        // Infinities and NaN pass through: only a finite overflow is refused.
        let special = stage_binary32(
            "eval_derivative",
            &[f64::NAN, f64::INFINITY],
            &IntegerSlots::default(),
        )
        .expect("non-finite values are not an overflow");
        assert!(special[0].is_nan() && special[1] == f32::INFINITY);
    }

    #[test]
    fn issued_functions_report_the_format_they_were_loaded_in() {
        let binary64 = IssuedFunctions::Binary64(RowFunctions {
            eval: eval_stub::<f64>,
            implicit: None,
            jvp: None,
        });
        let binary32 = IssuedFunctions::Binary32(RowFunctions {
            eval: eval_stub::<f32>,
            implicit: None,
            jvp: Some(jvp_stub::<f32>),
        });
        assert_eq!(binary64.format(), SolveRealFormat::Binary64);
        assert_eq!(binary32.format(), SolveRealFormat::Binary32);
    }

    /// The Integer slots of `y` and `p` come named from the problem's layout: a
    /// scalar by its name, an array element by name and index, an unnamed run
    /// by its slot, and Real runs not at all.
    #[test]
    fn integer_columns_name_the_integer_slots_the_layout_declares() {
        let label = "integer_columns.mo";
        let block = ScalarProgramBlock::with_source_span(
            // One derivative row per state; the rows themselves are not read.
            (0..3)
                .map(|index| {
                    vec![
                        LinearOp::LoadY { dst: 0, index },
                        LinearOp::StoreOutput { src: 0 },
                    ]
                })
                .collect(),
            Span::from_offsets(SourceId::from_source_name(label), 0, label.len())
                .require_provenance("integer column fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture program is computable");
        let bindings = [
            ("x".to_string(), scalar_slot_y(0)),
            ("k".to_string(), scalar_slot_y(1)),
            // Every state slot is named; the run is named from its base slot.
            ("k_2".to_string(), scalar_slot_y(2)),
            ("n".to_string(), scalar_slot_p(0)),
        ]
        .into_iter()
        .collect();
        let mut solve = SolveProblem::with_derivative_rhs(
            ComputeBlock::from_scalar_program_block(block),
            VarLayout::from_parts(bindings, 3, 3),
        )
        .expect("fixture problem is valid");
        let run = |base, scalar_count, value_kind| SolveVariableStorageRun {
            base,
            scalar_count,
            role: SolveVariableStorageRole::State,
            value_kind,
        };
        solve.solve_layout.variable_storage_runs = vec![
            run(scalar_slot_y(0), 1, SolveVariableValueKind::Real),
            run(scalar_slot_y(1), 2, SolveVariableValueKind::Integer),
            run(scalar_slot_p(0), 1, SolveVariableValueKind::Integer),
            run(scalar_slot_p(2), 1, SolveVariableValueKind::Integer),
        ];
        let columns = crate::compile::integer_columns(&solve);
        assert_eq!(columns.y.name(0), None);
        assert_eq!(columns.y.name(1), Some("k[1]"));
        assert_eq!(columns.y.name(2), Some("k[2]"));
        assert_eq!(columns.p.name(0), Some("n"));
        assert_eq!(columns.p.name(1), None);
        assert_eq!(columns.p.name(2), Some("at slot 2"));
    }
}
