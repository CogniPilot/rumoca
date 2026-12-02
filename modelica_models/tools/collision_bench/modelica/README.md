# OpenModelica collision benchmark

Run this adapter in the [benchmark shell](../README.md#reproduce).

```sh
cargo xtask collision distance --engine openmodelica
```

Each Modelica wrapper takes world coordinates, uses identity orientation for the box and returns the generated contact point's signed gap in metres. The driver warms up with one pass over all cases, then times native calls with a monotonic clock. Timing includes the OpenModelica wrapper, its runtime arrays and the checksum. Input parsing, code generation, initialization and result formatting happen outside the timed loop.
