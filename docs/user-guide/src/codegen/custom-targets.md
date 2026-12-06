# Custom Targets

When the built-in targets do not fit, write your own. There are two levels:

## Raw Jinja Templates

For one-off generation, pass a `.jinja` file directly. `--phase` chooses
which IR the template receives (default `dae`):

```bash
rumoca compile Model.mo --target my_template.jinja --phase flat -o out.txt
```

The template gets the canonical stage projection as its context. The
repository example `examples/codegen/custom_checked_variables.jinja` shows
this workflow.

To learn the available fields, dump the matching IR as JSON first:

```bash
rumoca compile Model.mo --emit flat-json | head -50
```

## Target Directories (`target.toml`)

For anything reusable, create a directory containing a `target.toml`
manifest and the templates it references, then pass the directory:

```bash
rumoca compile Model.mo --target path/to/my_target -o out/
```

The manifest declares which IR stage the target consumes and which
templates render which output files. The target — not individual templates —
owns the IR choice, so a bundle stays consistent.

The repository ships a complete worked example:
`examples/codegen/checked_dae_report/target.toml` renders a readable report
from the canonical checked DAE projection.

For `ir = "solve"`, `solve_blocks.continuous.residual_scalar` is an optional
scalar view of the residual, using the same tensor lowering and pure-call
inlining as `derivative_rhs_scalar`. It is built only when requested and
retains the original residual's output indices, including derivative-row
holes. Test `is not none` before rendering it: unsupported scalar programs
yield `none`. The original `residual` and `implicit_rhs` remain available.

### One file per function (`each`)

An `ir = "dae"` target can render one `[[files]]` entry once per Modelica
function, with the function bound to `function` in both the output path and
the template:

```toml
[[files]]
path = "fn/{{ function.name | sanitize }}.txt"
template = "function.jinja"
each = "function"
```

The items are `dae.functions`, in their context order. A function shared by
several models then renders to the same file text for each of them.

An `each` path is a fixed directory (which may use `model_name`), then a part
naming the item (it may span directories, as in one module per qualified
name), then a fixed, non-empty suffix such as `.txt`. Before a built-in target
compiles, the files below that directory whose relative path matches are
removed, so no file of a function the model no longer has survives. Two items whose paths render alike are refused rather than
overwritten. `[package]` targets do not accept `each`.

### Fixed substeps for FMI Co-Simulation

An FMI target using the shared FMI 2 or FMI 3 C kernel can select
second-order Heun integration. For a 1 ms maximum substep, add
`fmi_fixed_step = 0.001` at the top level of its `target.toml`.

The value is a finite, positive maximum substep duration in seconds. The
runtime shortens substeps at communication points and event boundaries.
Choose and validate the duration against the model's stability and accuracy
requirements. Heun does not estimate local integration error. The built-in
manifests use adaptive Dormand–Prince by default. Model Exchange uses the
importer's solver.

## Physical Attributes and Connection Provenance

`variable.attributes.physical` carries declaration facts that a physical
analysis (energy, passivity, unit checks) needs and that the DAE equations
alone do not show:

- `flow`, `stream` — the connector prefixes (MLS §9.3);
- `quantity`, `display_unit` — the predefined-type attributes (MLS §4.9.1);
- `type_name` — the declared class, e.g. `Modelica.Units.SI.Force`; absent
  for a built-in type such as `Real`.

Equations that connections generate carry the origin
`{"generated": "connection_equation"}` (potential equalities) or
`{"generated": "flow_balance_equation"}` (flow sums) in their `provenance`.
Their span lies in the `connect(...)` that produced them (at its first
endpoint), including for members of a connector-level `connect(a, b)`, so the
equations of one `connect` share a span. Pair a flow balance with its
potentials through the members' `component_reference` (the same connector
instance) and `physical.flow`.

## Design Rule: Language Knowledge Lives in Targets

Rumoca's compiler phases are deliberately target-agnostic: no Rust code
special-cases C, CUDA, Python, or MLIR. Everything language-specific belongs
in `target.toml` metadata and templates. If a custom target needs
information the IR does not expose, that is a compiler feature request — not
something to hack around in a template.
