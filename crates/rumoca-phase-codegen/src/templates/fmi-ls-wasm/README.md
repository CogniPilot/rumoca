# `fmi-ls-wasm`

## Use case

`fmi-ls-wasm` emits a model directly from Solve IR and links it with the
shared Rust FMI 3 Co-Simulation runtime. The resulting FMU contains one
`wasm32-wasip2` component, `modelDescription.xml`, the layered-standard
manifest and the upstream license. The model needs no C compiler or
per-model Cargo build.

## Contract

This experimental target implements the non-normative WIT draft at
`modelica/fmi-ls-wasm` revision
`c1aac17d392bec989fe2d059db3cc57bb7a0fff5` (readiness 0).
The importer loads `binaries/wasm32-wasip2/<modelIdentifier>.wasm` and
uses the instantiation token from the model description.

During each integration trial the runtime supplies the state vector. The
emitted model evaluates the checked algebraic assignments, including outputs
that the derivatives do not use, then evaluates the derivative vector.
The importer can read states and derivatives at communication points and
reset the component before starting another experiment.

## Unsupported

The continuous profile requires exact assignments. It rejects implicit
algebraic projection, separate initialization equations, discrete updates,
clocks and state events. Unsupported models fail during preparation.
Published variables can be Real, Integer, Enumeration or Boolean.

## Verification

Run `cargo test -p rumoca-runtime-fmi-ls --lib` to exercise the Wasm
entry through initialization, communication steps, final reads and reset.
Run `cargo test -p rumoca --lib prepared_package_tests` to check the
generated metadata and feature refusals.

## Example

The direct target accepts stateless assignment schedules and continuous
states with explicit derivatives. For example, save this model in `Decay.mo`.

```modelica
model Decay
  Real x(start=1, fixed=true);
equation
  der(x) = -x;
end Decay;
```

Build the exporter with the repository toolchain, including Rust sources
and the `wasm32-wasip2` target. The first export builds the fixed guest
offline. Set `CARGO_TARGET_DIR` to reuse the guest across models.

```sh
cargo run -p rumoca --features native-fmi-ls-build -- compile Decay.mo \
  --model Decay --target fmi-ls-wasm --output generated
```
