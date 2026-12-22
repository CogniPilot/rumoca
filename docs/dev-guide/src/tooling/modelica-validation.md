# Run validation

Run checks from the Rumoca repository root.

## Repository checks

Use `cargo xtask verify quick` for the repository checks. The library release
job runs a narrower check of the Modelica packages against a built Rumoca CLI
and a pinned MSL checkout. Run the harness from a checkout with Node.js 22
or later to assemble the built-in library before the checks.

```sh
infra/modelica_models/check_with_rumoca.sh /path/to/rumoca /path/to/ModelicaStandardLibrary-4.1.0
```

See [Testing and Quality Gates](../contributing/testing.md) for the
full check inventory. For individual assertions in OpenModelica, run
`node modelica/packs/assemble-library.mjs /tmp/rumoca-library --builtin`, then load
`/tmp/rumoca-library/Rumoca/package.mo` and select the matching class under
`Rumoca.Tests`. Mission assumptions and interpretation live in the
Modelica help for `RumPakStd.Entities.FixedWing.Cubs2` and
`RumPakStd.Entities.Multirotor.Rdd2.Test`.

## Visual aiding

The visual-aiding replay tools compare geometry, camera corrections and
loose or tight aiding on the same sensor captures. Their fixed-map tests
qualify the stated camera and navigation cases. The comparison toolkit
describes its checkout requirements, campaign inputs and result
interpretation. [Visual-aiding toolkit](https://github.com/CogniPilot/rumoca/tree/main/infra/modelica_models/tools/estimator_comparison)
