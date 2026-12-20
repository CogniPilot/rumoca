# Run validation

Run checks from the Rumoca repository root.

## Repository checks

Use `cargo xtask verify quick` for the repository checks. The library release
job runs a narrower check of the Modelica packages against a built Rumoca CLI
and a pinned MSL checkout. The same harness accepts the local source tree.

```sh
infra/modelica_models/check_with_rumoca.sh /path/to/rumoca /path/to/ModelicaStandardLibrary-4.1.0
```

See [Testing and Quality Gates](../contributing/testing.md) for the
full check inventory. For individual Modelica assertions in OpenModelica,
load `modelica/Rumoca/package.mo` and select the matching class under
`Rumoca.Tests`. Mission assumptions and interpretation live in the
Modelica help for `Rumoca.Systems.FixedWing.Cubs2` and
`Rumoca.Systems.Multirotor.Rdd2.Test`.

## Visual aiding

The visual-aiding replay tools compare geometry, camera corrections and
loose or tight aiding on the same sensor captures. Their fixed-map tests
qualify the stated camera and navigation cases. The comparison toolkit
describes its checkout requirements, campaign inputs and result
interpretation. [Visual-aiding toolkit](https://github.com/CogniPilot/rumoca/tree/main/infra/modelica_models/tools/estimator_comparison)
