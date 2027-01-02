# Language Support Status

A model can parse successfully and still fail during translation,
initialization, simulation or export. Check the stage you intend to use.
The [library report](https://cognipilot.github.io/rumoca/library-report/)
records results for particular library versions and examples. A passing
example establishes evidence for that case and configuration.

## What Works Well

- **Core equation modeling** — models, blocks, packages, records,
  functions, `extends`, modifications, nested components, `connect` with
  potential/`flow` semantics.
- **Continuous dynamics** — DAE compilation with structural analysis:
  matching, sorting (BLT), algebraic-loop tearing, and dummy-derivative
  index reduction for many higher-index systems.
- **Events** — `when`/`elsewhen`, `pre`, `edge`, `reinit`, `sample`,
  if-expressions with event generation, `assert`, `terminate`.
- **Arrays** — integer dimensions, slices, common array functions and
  regular stencil equations. Representation and export support vary by target.
- **Initialization** — initial equations, start attributes and fixed initial
  conditions. See [States and Initial Values](./overview.md#states-and-initial-values).

## Known Limitations

- **Index types.** Modelica permits Boolean and enumeration axes. This
  revision can reject legal declarations such as `Real a[Boolean]` or
  `Real a[Alias]` with `ET004` when `Alias` is derived from an enumeration.
  The upper bound `end` has the axis type. For a Boolean axis it means
  `true`, while `size(a,1)` is the integer 2. Changing the extent alone
  changes what selectors are legal. See [MLS §10](https://specification.modelica.org/maint/3.7/arrays.html).
- **Static checks.** A reached access `a[end+1]` on an integer axis with a
  known extent can produce `ET009`. A selected `sqrt(-1.0)` can produce
  `ET012`. An unselected branch still needs a compatible type. Passing
  translation does not establish that every future input is in range.
- **Constrained systems.** Some high-index or singular formulations fail
  structural analysis. Inspect the unmatched equations and unknowns before
  changing solver settings.
- **Events and exports.** The [ball](../getting-started/quickstart.md)
  runs natively. Its `when` clause makes the `dae-mo` exporter refuse it
  with `unsupported-feature:events`. Use `--emit flat-mo` for readable
  equations or `--emit dae-json` to inspect the DAE.
- **Libraries.** Make the required [source roots](./libraries.md) available
  and record package versions. A successful lookup is only the first check.

## Checking a Specific Model

For a smooth model, replace `MyModel.mo` with your file.
For example, use [Coffee.mo](../getting-started/first-model.md).

```bash
rumoca compile MyModel.mo --emit dae-mo
```

A successful dump shows that the model reached DAE construction and
that this exporter could render it. Next try `rumoca compile Coffee.mo
--inspect structure` to inspect equation matching. Then run
`rumoca sim Coffee.mo --dt 300 -o coffee.csv`. The direct CLI reads
`experiment(StopTime=1800)` here, and `--t-end` overrides it. Check the
temperature against the [analytical solution](../getting-started/first-model.md#a-cooling-cup-of-coffee).
Record the version, command, inputs and first discrepancy when reporting a problem.

If you hit something the compiler should support, please file an issue with
the model at <https://github.com/CogniPilot/rumoca/issues>.
