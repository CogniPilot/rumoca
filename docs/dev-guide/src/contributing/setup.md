# Getting Started

## Clone and Build

Use Git and the Rust toolchain pinned in `rust-toolchain.toml`.
Check the [native prerequisites](https://github.com/CogniPilot/rumoca/blob/main/CONTRIBUTING.md#local-prerequisites)
for your platform. From a new checkout, compile one small example first.

```bash
git clone https://github.com/CogniPilot/rumoca
cd rumoca
cargo run --locked -p rumoca -- compile examples/models/SympyDecay.mo --model SympyDecay --emit dae-mo
```

Look for the equation equivalent to `der(x) = -k*x`. The compiler may
print it with all terms on one side. This model has no external library
dependencies. To build the rest of the workspace, run `cargo build --workspace`.

## Install the Developer CLI

The repository provides `cargo xtask` through a Cargo alias. Run
`cargo xtask --help` to see the available commands. For a standalone
launcher and local hooks, run the following once.

```bash
cargo xtask repo cli install     # `xtask` on PATH + shell completions
cargo xtask repo hooks install   # git hooks
```

After that, `xtask ...` works from anywhere in the workspace (the
`cargo xtask ...` form always works too).

## Fetch Modelica Dependencies

```bash
cargo xtask repo modelica-deps ensure
```

Downloads the pinned MSL and CMM versions into `target/`, which the
examples, tests, and committed VS Code settings expect.

## Choose a check

Use `cargo test -p rumoca-phase-parse` for a focused parser change.
For the broader sequence, `cargo xtask verify quick` includes full Modelica
Standard Library (MSL) parity and the pinned corpus. Set up the model
libraries before running it. [Testing and Quality Gates](./testing.md)
lists the stages and the extra tools required by `verify full`.

## Editor Setup

Open the repository root in VS Code with the **Rumoca Modelica** extension.
For compiler development, enable `rumoca.useSystemServer` and put your
locally built `rumoca-lsp` on `PATH` so the editor exercises your changes.
Launch the extension from source in `packages/vscode` when working on the
extension itself.

## Find Your Bearings

1. Read [Pipeline Overview](../compiler/pipeline-overview.md) if you have
   not yet.
2. Read [Where the Rules Live](./specs-process.md).
3. Follow the links in the chapter for your area to its governing spec.
