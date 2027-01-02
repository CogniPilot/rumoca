# eFMI Algorithm Code Export (GALEC)

For a discrete model sampled at a fixed interval, Rumoca can generate
[eFMI](https://efmi-standard.org/) Algorithm Code in GALEC (Guarded
Algorithmic Language for Embedded Control), C99, or both. The packaged
targets include schemas for checking the XML. Schema checks and reading
the generated GALEC back into Rumoca cover only part of conformance.
Full language conformance, including general startup initialization
and static bounds, remains open.

## The three targets

Start with a fixed-sample discrete model without continuous states or
`der()`. This is a necessary condition. The compiler also checks the
sample schedule, operations and initialization it can represent.
The `galec` templates consume checked Algorithm Code (`algorithm-code`).
The two C targets consume a checked block (`algorithm-block`). Both
representations derive from the model, and all three manifests declare
`reads = ["solve"]`.

| Target | Output | eFMI container? |
|---|---|---|
| `galec` | eFMI Algorithm Code eFMU: `AlgorithmCode/Model.alg` + `manifest.xml`, plus `__content.xml` and `schemas/` | Yes |
| `galec-production` | eFMI Production Code eFMU: adds `ProductionCode/` C99 + LogicalData manifest, co-emits the `AlgorithmCode/` representation | Yes |
| `embedded-c-galec` | GALEC-derived embedded C (`.h` + `.c`): block-state struct with `startup`/`recalibrate`/`dostep` | No — not an eFMI container |

The **eFMI container?** column describes the CLI packaging step. The GUI's
Generate Code (below) renders the inspectable `.alg`/`.h`/`.c` sources for any
target but does not itself build the container.

## Exporting from the CLI

Choose one command and replace `Model.mo` with your source file.
For a complete example use `examples/models/GalecCounter.mo` and
`--model GalecCounter` from the repository root. In the layout below,
replace `Model` with the model name.

```bash
rumoca compile Model.mo --target galec -o out/
rumoca compile Model.mo --target galec-production -o out/
rumoca compile Model.mo --target embedded-c-galec -o out/
```

The `galec` and `galec-production` targets write a directory and a `.efmu`
zip archive with the same contents.

```text
out/
  Model/                eFMU container, directory form
    __content.xml
    schemas/
    AlgorithmCode/      Model.alg + manifest.xml
    ProductionCode/     galec-production only: Model.c/.h + manifest.xml
  Model.efmu            eFMU container, zip form (same content)
```

The layout shows the main artifacts. The Production Code directory also
includes `rumoca_galec_kernels.c`, its header and `.clang-format`.
`embedded-c-galec` writes those supporting files beside `out/Model.h`
and `out/Model.c` without a manifest or container.

## Code generation in the GUI

The scenario config editor (the VS Code custom editor and its web build)
exposes a **Code Generation** task. Pick a GALEC target from the codegen
target dropdown (`galec`, `galec-production`, or `embedded-c-galec`), choose
an output location, and select **Generate Code**.

The GUI renders the **inspectable GALEC sources** in stages: first the `.alg`
Algorithm Code text, then generated C header/source from the current `.alg`
editor contents. This browser render is *identity-free* — it does not mint the
eFMU **container** (the `__content.xml` registry, per-representation
`manifest.xml`, and checksum web). For `galec`/`galec-production`, those
container artifacts are produced by the CLI packaging step
(`rumoca compile … --target galec-production`). Use the GUI to inspect and edit
the target-language code, and use the CLI when you need the full eFMU package.

## Try GALEC Production Code in the guide

The counter samples every 0.001 s. Starting from zero, each tick adds one
to `count` and sets `y = gain * count`. With the default gain of 2 the
first two updates give 2 and 4. Select **Generate .alg** to project the
Modelica source into GALEC Algorithm Code. The `.alg` artifact opens in the
same Monaco editor surface as the Modelica input, with GALEC syntax
highlighting and the GALEC language service diagnostics/hover/definition hooks
active. Then select **Generate C/H** in the `.alg` panel to generate C header
and source from the current GALEC editor text.

```modelica,codegen
// rumoca-live-scenario: ../repo-examples/codegen/rumoca-scenario.galec_counter_production.toml
```

Native run:

```bash
cargo run -p rumoca -- \
  compile examples/models/GalecCounter.mo \
  --model GalecCounter \
  --target galec-production \
  --output examples/codegen/gen/galec_counter_production
```

## See also

- [Targets and Templates](./targets.md) — how to read the installed build’s
  `rumoca targets` table.
- The draft export requirements and remaining conformance work are in
  [SPEC_0034](https://github.com/cognipilot/rumoca/blob/main/spec/SPEC_0034_GALEC_EFMI_EXPORT.md).
