# SPEC_0057: Target-Bound Floating-Point Arithmetic

## Status
PROPOSED

## Summary

An explicitly selected numerical routine can use a checked target arithmetic
operation whose bit pattern is defined by the target implementation.

## Motivation

- A numerical comparison can require a device approximation's exact bits.
- A global fast-math flag changes operations outside the selected routine.
- Division followed by subtraction can round differently when issued together.

## Specification

On acceptance, this extends the DAE-C30 and SPEC_0049 Native catalogs and
specializes the admission and arithmetic contracts of SPEC_0045 and SPEC_0048.

| Rule | Owner | Why |
|---|---|---|
| Bind an operation only through a pure, cataloged scalar Real return declaration with checked arity, scalar operands, and no linkage overrides. | DAE-C30 construction | A source declaration selects the operation explicitly. |
| Issue each operation as a distinct Native body whose values are Binary32. Construction and wire replay enforce the same interface. | Typed Solve IR | Device arithmetic is part of the executable semantics. |
| Admit a body only for an explicitly selected target implementation in the specialization profile. Check the complete typed call table and its nested regions before emission. Unsupported executors refuse the operation. An FMI target refuses the NVIDIA implementation, since an FMU's sources are built by the importer's C compiler. | Target preparation and execution admission | A host result cannot stand in for a device result. |
| Leave directional derivatives unavailable for these bodies until a sensitivity contract is declared. | Solve call construction | Approximate arithmetic alone supplies no derivative contract. |
| Publish the checked operation and selected implementation. Emit its fixed instruction sequence with the checked operands and preserve the surrounding arithmetic. | Solve target admission and cuda-ode lane projection | Unrelated operations keep their arithmetic. |
| Qualify bit equality against the same device architecture and toolchain for every admitted sequence. A target ISA error bound alone gives no cross-device bit guarantee. | Verification | An error bound permits multiple bit patterns. |

### NVIDIA Binary32 operations

| C entry point | Operands | Instruction sequence |
|---|---|---|
| `rumoca_ptx_rsqrt_approx_f32` | pivot | `rsqrt.approx.f32` |
| `rumoca_ptx_sqrt_approx_ftz_f32` | radicand | `sqrt.approx.ftz.f32` |
| `rumoca_ptx_div_approx_ftz_f32` | numerator, denominator | `div.approx.ftz.f32` |
| `rumoca_ptx_sub_div_approx_ftz_f32` | base, numerator, denominator | `div.approx.ftz.f32` and `sub.ftz.f32` in a single contraction-enabled PTX expression |

cuda-ode emits CUDA source for these operations, one thread per lane.
The reciprocal square root uses `rsqrtf` with `--ftz=false` on the pinned
CUDA toolchain to produce `rsqrt.approx.f32`.
A consolidated hardware replay has a separate proof obligation
for the floating-point environment of any surrounding arithmetic.

The operation identity comes from `crates/rumoca-core/src/native_body.rs`.

```rust
pub enum PtxArithmetic {
    ReciprocalSquareRoot,
    SquareRootFtz,
    DivideFtz,
    SubtractQuotientFtz,
}
```

`SolvePureCallTable::first_unadmitted_ptx_arithmetic` binds that vocabulary
to `SolveDeviceArithmetic::NvptxF32` and Binary32 calls during lane
admission.

## References

- [Modelica external function interface](https://specification.modelica.org/maint/3.7/functions.html#external-function-interface)
- [NVIDIA PTX floating-point instructions](https://docs.nvidia.com/cuda/parallel-thread-execution/index.html#floating-point-instructions)
