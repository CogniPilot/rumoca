# Inspecting and Debugging Models

Start with the [quick start](../getting-started/quickstart.md) file
`Ball.mo`. Replace `Model.mo` in the inspection examples with that filename.
Use `rumoca compile --emit` to inspect equations and `rumoca sim --inspect`
to check numerical values without integrating a trajectory.

## Dump an Intermediate Representation

`--emit` prints the model as the compiler sees it after each stage:

| Stage | What you see |
|---|---|
| `ast-json` | The parser's syntax tree of the file you pass, before name resolution |
| `flat-mo` / `flat-json` | The flattened model: hierarchy and `connect`s expanded |
| `dae-mo` / `dae-json` | The DAE system: equations partitioned, ready for analysis |
| `solve-json` | The solver IR: sorted, torn, scheduled for execution |

```bash
rumoca compile Model.mo --emit flat-mo          # to stdout
rumoca compile Model.mo --emit dae-json -o m.json
```

`ast-json` is the one stage before name resolution. It dumps the file you
pass exactly as the parser read it: `--model` and `--source-root` are
accepted but ignored, so the dump covers the whole file and stays available
while a library the file references is missing or does not resolve. Every later stage needs the
model's whole class closure, so `flat-mo` and beyond still report unresolved
names. For the Modelica Standard Library use the [source root](../language/libraries.md)
containing the versioned package directory and `Complex.mo`. Include the
other packages your model references, such as `ModelicaServices`.

`--emit` belongs to `rumoca compile`; a scenario file has no equivalent key
and `rumoca sim --config` does not dump stages. To inspect the model a
scenario runs, translate its `[model]` entries and `source_roots` to CLI
arguments. In this template replace both paths with paths relative to
the working directory. For a self-contained file, omit `--source-root`.

```bash
rumoca compile models/Ball.mo --model Ball --source-root ../modelica_libraries --emit ast-json
```

To see how component connections expand, read `flat-mo`. For Ball,
`rumoca compile Ball.mo --emit dae-json` shows the system including
events. The `dae-mo` exporter currently reports `unsupported-feature:events`
on this model. Try it on [Coffee](../getting-started/first-model.md)
for a smooth example.

Use the JSON dumps for debugging and replay with the same compiler build.
Their schemas can change. `dae-json` carries a `schema_version` that changes as
the IR evolves, and its reader accepts only the current version; `flat-json`
has no version. For a model's inputs and outputs, read the `modelDescription.xml`
of an `fmi2` or `fmi3` export instead.

In `dae-json`, a variable's `role` is its runtime classification (`state`,
`algebraic`, `output`, `discrete_value`, ...), not the declared prefix: a
declared `output` that is a state has role `state`, and a discrete one has
role `discrete_value`. The declared prefix is `declared_causality` (`none`,
`input`, or `output`), kept for nested components too, while `causality` is
`input` or `output` only at the top level. FMI exports mark a nested
declaration's prefix with a per-variable annotation and keep its causality
`local`:

```xml
<!-- FMI 2, inside the ScalarVariable after its type element -->
<Annotations><Tool name="rumoca"><DeclaredCausality value="output"/></Tool></Annotations>
<!-- FMI 3, first child of the variable -->
<Annotations><Annotation type="rumoca.declaredCausality">output</Annotation></Annotations>
```

## Structural Analysis

```bash
rumoca compile Model.mo --inspect structure
```

For Ball, expect two equations, two unknowns and two scalar blocks.
Each block computes one derivative. In larger models, look for coupled
blocks in the block lower-triangular (BLT) order. A structural match
alone cannot establish numerical solvability.

## Numerical Evaluation at a Point

```bash
rumoca sim Model.mo --inspect eval
rumoca sim Model.mo --inspect eval --at "x=1.5,v=0@2.0"
```

The first command uses the initial state. The second asks what the
equations predict **if** the ball is stationary at 1.5 m at 2 s.
Expect `der(x) = 0` and `der(v) = -9.81`. These values describe a
hypothetical state. Run the simulation to find the actual state at 2 s.

The `--at` syntax is `<name=value,...@t>`: states by name, unset states keep
their initial values, time after `@` (default 0).

## Jacobian Analysis

```bash
rumoca sim Model.mo --inspect jacobian --at "x=1.0@0"
```

The state Jacobian gives the local change in state derivatives.
For Ball, its only nonzero entry is `d(der(x))/d(v) = 1`. The parameter
Jacobian gives `d(der(v))/d(g) = -1`. The zero column for height makes
sense because height does not affect either derivative during flight.
A zero pivot in this matrix alone does not diagnose a failed initialization.

## NaN Tracing

If a run stops with a non-finite value, keep the original diagnostic.
Use `--inspect eval --at` with a nearby state to check derivatives and
solver values for non-finite entries. A finite result at that point does
not rule out an invalid expression elsewhere on the trajectory.

## Performance

```bash
rumoca sim bench Model.mo            # compile / prepare / hot-loop timing
rumoca cache status                  # compilation cache usage
```

## Verbose Compilation

For this export, use a smooth model. Replace `Model.mo` with
`examples/models/SympyDecay.mo` from the repository root.

```bash
rumoca compile Model.mo --target c-ode -o out -v
```

`-v` prints friendly `[rumoca] Phase ...` progress lines, which localizes
slow or failing phases on large models.
